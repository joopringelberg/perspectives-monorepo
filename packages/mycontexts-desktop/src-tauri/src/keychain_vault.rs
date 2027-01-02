use core_foundation::base::{OSStatus, TCFType};
use security_framework::base::Error as KeychainError;
use security_framework::os::macos::keychain::SecKeychain;
use security_framework::os::macos::keychain_item::SecKeychainItem;
use security_framework::os::macos::passwords::SecKeychainItemPassword;
use security_framework_sys::{
    base::SecKeychainItemRef, keychain::SecKeychainFindGenericPassword,
    keychain_item::SecKeychainItemDelete,
};
use std::{fmt, ptr::null_mut};

const SERVICE: &str = "domains.perspectives.mycontexts.identity.v1";
const MAX_ACCOUNT_BYTES: usize = 1024;
const MAX_BUNDLE_BYTES: usize = 65536;

#[derive(Debug)]
pub enum VaultError {
    InvalidAccount,
    InvalidBundle,
    Keychain(KeychainError),
}

impl fmt::Display for VaultError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidAccount => f.write_str("Invalid identity account"),
            Self::InvalidBundle => f.write_str("Invalid identity bundle size"),
            Self::Keychain(error) => write!(f, "Keychain operation failed: {error}"),
        }
    }
}

impl std::error::Error for VaultError {}

pub struct KeychainVault {
    keychain: SecKeychain,
    service: String,
}

impl KeychainVault {
    pub fn new(keychain: SecKeychain) -> Self {
        Self::for_service(keychain, SERVICE)
    }

    /// Keeps the identities of different applications apart.
    pub fn for_service(keychain: SecKeychain, service: &str) -> Self {
        Self {
            keychain,
            service: service.into(),
        }
    }

    /// Whether the keychain has no identity for this account, as opposed to being unavailable.
    pub fn is_missing(error: &VaultError) -> bool {
        const ERR_SEC_ITEM_NOT_FOUND: i32 = -25300;
        matches!(error, VaultError::Keychain(error) if error.code() == ERR_SEC_ITEM_NOT_FOUND)
    }

    pub fn write_once(&self, account: &str, bundle: &[u8]) -> Result<(), VaultError> {
        validate_account(account)?;
        if bundle.is_empty() || bundle.len() > MAX_BUNDLE_BYTES {
            return Err(VaultError::InvalidBundle);
        }
        self.keychain
            .add_generic_password(&self.service, account, bundle)
            .map_err(VaultError::Keychain)
    }

    pub fn replace(&self, account: &str, value: &[u8]) -> Result<(), VaultError> {
        validate_account(account)?;
        self.keychain
            .set_generic_password(&self.service, account, value)
            .map_err(VaultError::Keychain)
    }

    /// It is not an error if there is nothing to remove. This does not read the value, for which another
    /// version of this application would need permission.
    pub fn remove(&self, account: &str) -> Result<(), VaultError> {
        validate_account(account)?;
        let mut item: SecKeychainItemRef = null_mut();
        let found = unsafe {
            SecKeychainFindGenericPassword(
                self.keychain.as_CFTypeRef(),
                self.service.len() as u32,
                self.service.as_ptr().cast(),
                account.len() as u32,
                account.as_ptr().cast(),
                null_mut(),
                null_mut(),
                &mut item,
            )
        };
        match check(found) {
            Err(error) if Self::is_missing(&error) => return Ok(()),
            result => result?,
        }
        let item = unsafe { SecKeychainItem::wrap_under_create_rule(item) };
        check(unsafe { SecKeychainItemDelete(item.as_concrete_TypeRef()) })
    }

    /// Keeps a value for the next start, when adopt puts it in the place of the one from the previous version
    /// of this application. That one cannot be read by this version without asking the user.
    pub fn hand_over(&self, account: &str, value: &[u8]) -> Result<(), VaultError> {
        let next = self.next();
        next.remove(account)?;
        next.write_once(account, value)
    }

    /// Can be interrupted at any moment: what was handed over goes last.
    pub fn adopt(&self, account: &str) -> Result<(), VaultError> {
        let next = self.next();
        let value = match next.read(account) {
            Ok(value) => value,
            Err(error) => {
                if !Self::is_missing(&error) {
                    eprintln!("Could not use the keys from the previous version: {error}");
                }
                return Ok(());
            }
        };
        self.remove(account)?;
        self.write_once(account, &value)?;
        next.remove(account)
    }

    fn next(&self) -> Self {
        Self::for_service(self.keychain.clone(), &format!("{}.next", self.service))
    }

    pub fn service(&self) -> &str {
        &self.service
    }

    pub fn read(&self, account: &str) -> Result<SecKeychainItemPassword, VaultError> {
        validate_account(account)?;
        self.keychain
            .find_generic_password(&self.service, account)
            .map(|(password, _)| password)
            .map_err(VaultError::Keychain)
    }
}

fn check(status: OSStatus) -> Result<(), VaultError> {
    match status {
        0 => Ok(()),
        _ => Err(VaultError::Keychain(KeychainError::from_code(status))),
    }
}

fn validate_account(account: &str) -> Result<(), VaultError> {
    if account.is_empty()
        || account.len() > MAX_ACCOUNT_BYTES
        || account.chars().any(char::is_control)
    {
        return Err(VaultError::InvalidAccount);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use security_framework::os::macos::keychain::CreateOptions;

    #[test]
    fn isolated_keychain_preserves_write_once_identity_and_reports_errors() {
        let _lock = crate::KEYCHAIN_TEST_LOCK.lock().unwrap();
        let _interaction = SecKeychain::disable_user_interaction().unwrap();
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("synthetic.keychain");
        let keychain = CreateOptions::new()
            .password("synthetic-test-password")
            .create(&path)
            .unwrap();
        let vault = KeychainVault::new(keychain);
        let original = b"synthetic identity bundle";

        assert!(KeychainVault::is_missing(
            &vault.read("missing").err().unwrap()
        ));
        assert!(matches!(
            vault.write_once("", original),
            Err(VaultError::InvalidAccount)
        ));
        assert!(matches!(
            vault.write_once("account", b""),
            Err(VaultError::InvalidBundle)
        ));
        assert!(matches!(
            vault.write_once("account", &vec![0; MAX_BUNDLE_BYTES + 1]),
            Err(VaultError::InvalidBundle)
        ));
        vault.write_once("account", original).unwrap();
        assert!(matches!(
            vault.write_once("account", b"replacement"),
            Err(VaultError::Keychain(_))
        ));
        assert_eq!(vault.read("account").unwrap().as_ref(), original);
        vault.replace("replaceable", b"first").unwrap();
        vault.replace("replaceable", b"second").unwrap();
        assert_eq!(vault.read("replaceable").unwrap().as_ref(), b"second");
        vault.remove("replaceable").unwrap();
        vault.remove("replaceable").unwrap();
        assert!(KeychainVault::is_missing(
            &vault.read("replaceable").err().unwrap()
        ));

        vault.adopt("account").unwrap();
        assert_eq!(vault.read("account").unwrap().as_ref(), original);
        for value in [b"handed over", b"once more .."] as [&[u8]; 2] {
            vault.hand_over("account", value).unwrap();
        }
        assert_eq!(vault.read("account").unwrap().as_ref(), original);
        // As if it was interrupted after removing the old one.
        vault.remove("account").unwrap();
        vault.adopt("account").unwrap();
        vault.adopt("account").unwrap();
        assert_eq!(vault.read("account").unwrap().as_ref(), b"once more ..");
        vault.replace("account", original).unwrap();

        let results = std::thread::scope(|scope| {
            let first = scope.spawn(|| vault.write_once("concurrent", b"first"));
            let second = scope.spawn(|| vault.write_once("concurrent", b"second"));
            [
                first.join().unwrap().is_ok(),
                second.join().unwrap().is_ok(),
            ]
        });
        assert_eq!(results.into_iter().filter(|success| *success).count(), 1);
        let stored = vault.read("concurrent").unwrap();
        assert!(stored.as_ref() == b"first" || stored.as_ref() == b"second");
        drop(stored);
        drop(vault);
        let mut keychain = SecKeychain::open(&path).unwrap();
        let reopened = KeychainVault::new(keychain.clone());
        assert_eq!(reopened.read("account").unwrap().as_ref(), original);
        assert!(std::process::Command::new("/usr/bin/security")
            .arg("lock-keychain")
            .arg(&path)
            .status()
            .unwrap()
            .success());
        assert!(matches!(
            reopened.read("account"),
            Err(VaultError::Keychain(_))
        ));
        keychain.unlock(Some("synthetic-test-password")).unwrap();
        assert_eq!(reopened.read("account").unwrap().as_ref(), original);
    }
}
