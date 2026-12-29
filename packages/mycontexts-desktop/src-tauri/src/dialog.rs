//! Questions to the user that must also be possible when no window can show them.

use crate::{desktop::test_setting, test_driver};
use core_foundation::{
    array::CFArray,
    base::TCFType,
    string::{CFString, CFStringRef},
};
use core_foundation_sys::{locale::CFLocaleCopyPreferredLanguages, user_notification::*};
use objc2::MainThreadMarker;
use objc2_app_kit::{NSModalResponseOK, NSOpenPanel};
use objc2_foundation::NSString;
use std::{
    path::PathBuf,
    ptr::null,
    sync::{mpsc, Mutex},
};
use tauri::AppHandle;

pub struct Question {
    pub title: &'static str,
    pub text: String,
    /// The first one is the default.
    pub buttons: [&'static str; 2],
}

/// The text in the language of the user: Dutch, or English for everyone else.
pub fn local(english: &'static str, dutch: &'static str) -> &'static str {
    let languages: CFArray<CFString> =
        unsafe { CFArray::wrap_under_create_rule(CFLocaleCopyPreferredLanguages()) };
    let is_dutch = languages
        .get(0)
        .is_some_and(|language| language.to_string().starts_with("nl"));
    if is_dutch {
        dutch
    } else {
        english
    }
}

/// Waits for the answer: whether the user chose the first button. Must not be used by the main thread.
pub fn ask(question: &Question) -> bool {
    // One question at a time.
    static ASKING: Mutex<()> = Mutex::new(());
    let _asking = ASKING.lock().unwrap();
    if test_setting("DRIVER").is_some() {
        return test_driver::ask(&question.text, &question.buttons) == 0;
    }
    let title = CFString::new(question.title);
    let text = CFString::new(&question.text);
    let buttons = question.buttons.map(CFString::new);
    let none: CFStringRef = null();
    let mut response = 0;
    let status = unsafe {
        CFUserNotificationDisplayAlert(
            0.0,
            kCFUserNotificationCautionAlertLevel,
            null(),
            null(),
            null(),
            title.as_concrete_TypeRef(),
            text.as_concrete_TypeRef(),
            buttons[0].as_concrete_TypeRef(),
            buttons[1].as_concrete_TypeRef(),
            none,
            &mut response,
        )
    };
    if status != 0 {
        eprintln!("Could not ask the user: {}", question.text);
    }
    status == 0 && response & 3 == kCFUserNotificationDefaultResponse
}

pub enum Wanted {
    Folder,
    File,
}

/// Lets the user choose a folder or file. None if the user cancels. Must not be used by the main thread.
pub fn choose(app: &AppHandle, wanted: Wanted, message: &'static str) -> Option<PathBuf> {
    if test_setting("DRIVER").is_some() {
        return test_driver::choose_path(message);
    }
    let (sender, receiver) = mpsc::channel();
    let shown = app.run_on_main_thread(move || {
        let thread = MainThreadMarker::new().expect("this runs on the main thread");
        let folder = matches!(wanted, Wanted::Folder);
        let panel = NSOpenPanel::openPanel(thread);
        panel.setCanChooseDirectories(folder);
        panel.setCanChooseFiles(!folder);
        panel.setCanCreateDirectories(folder);
        panel.setAllowsMultipleSelection(false);
        panel.setMessage(Some(&NSString::from_str(message)));
        let chosen = (panel.runModal() == NSModalResponseOK)
            .then(|| panel.URL()?.path())
            .flatten();
        let _ = sender.send(chosen.map(|path| PathBuf::from(path.to_string())));
    });
    if let Err(error) = shown {
        eprintln!("Could not show a dialog: {error}");
        return None;
    }
    receiver.recv().ok().flatten()
}
