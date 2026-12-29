//! Questions to the user that must also be possible when no window can show them.

use crate::{desktop::test_setting, test_driver};
use core_foundation::{
    array::CFArray,
    base::TCFType,
    string::{CFString, CFStringRef},
};
use core_foundation_sys::{locale::CFLocaleCopyPreferredLanguages, user_notification::*};
use std::{ptr::null, sync::Mutex};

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
