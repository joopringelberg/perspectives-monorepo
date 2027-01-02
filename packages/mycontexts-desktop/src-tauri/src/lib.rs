mod binary_probe;
mod binary_sidecar;
pub mod binary_transfer;
#[cfg(target_os = "macos")]
mod desktop;
#[cfg(target_os = "macos")]
mod dialog;
#[cfg(target_os = "macos")]
mod frames;
#[cfg(unix)]
pub mod installation_store;
#[cfg(target_os = "macos")]
pub mod keychain_ipc;
#[cfg(target_os = "macos")]
pub mod keychain_vault;
mod network_probe;
mod restricted_sidecar;
mod sidecar_probe;
#[cfg(target_os = "macos")]
mod single_copy;
#[cfg(target_os = "macos")]
mod test_driver;
#[cfg(target_os = "macos")]
mod updates;

#[cfg(all(test, target_os = "macos"))]
static KEYCHAIN_TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

use tauri::Manager;
#[cfg_attr(mobile, tauri::mobile_entry_point)]
pub fn run() {
    #[cfg(target_os = "macos")]
    if std::env::args().nth(1).as_deref() == Some(updates::TAKE_KEYS) {
        if let Err(error) = updates::take_keys() {
            eprintln!("Could not take over the keys: {error}");
            std::process::exit(1);
        }
        return;
    }
    let builder = tauri::Builder::default();
    #[cfg(target_os = "macos")]
    let builder = builder.invoke_handler(tauri::generate_handler![
        desktop::host_connect,
        desktop::host_send,
        test_driver::test_report,
        sidecar_probe::sidecar_probe_connect,
        sidecar_probe::sidecar_probe_request,
        binary_probe::binary_probe_echo,
        binary_sidecar::binary_sidecar_echo
    ]);
    #[cfg(not(target_os = "macos"))]
    let builder = builder.invoke_handler(tauri::generate_handler![
        sidecar_probe::sidecar_probe_connect,
        sidecar_probe::sidecar_probe_request,
        binary_probe::binary_probe_echo,
        binary_sidecar::binary_sidecar_echo
    ]);
    builder
    .on_window_event(|window, event| {
      #[cfg(target_os = "macos")]
      match event {
        tauri::WindowEvent::CloseRequested { api, .. } => {
          if desktop::closing(window.app_handle(), window.label()) {
            api.prevent_close();
          }
        }
        tauri::WindowEvent::Destroyed => desktop::window_closed(window.app_handle(), window.label()),
        _ => {}
      }
      if matches!(event, tauri::WindowEvent::Destroyed)
        && matches!(window.label(), "sidecar-a" | "sidecar-b")
      {
        if let Some(state) = window.try_state::<sidecar_probe::SidecarProbe>() {
          if let Err(error) = sidecar_probe::disconnect(&state, window.label()) {
            eprintln!("Could not disconnect sidecar window: {error}");
          }
        }
      }
    })
    .setup(|app| {
      // Other release builds show that the desktop version is not available.
      #[cfg(target_os = "macos")]
      if app.config().identifier == desktop::IDENTIFIER
        || (cfg!(debug_assertions) && app.config().identifier == desktop::DEVELOPMENT_IDENTIFIER)
      {
        desktop::setup(app.handle())?;
        test_driver::start(app.handle());
        return Ok(());
      }
      if app.config().identifier == "domains.perspectives.mycontexts.binary-sidecar-diagnostic" {
        app.manage(binary_sidecar::start()?);
      }
      if app.config().identifier == "domains.perspectives.mycontexts.sidecar-diagnostic" {
        app.manage(sidecar_probe::start(app.handle())?);
      }
      let network_probe = match app.config().identifier.as_str() {
        "domains.perspectives.mycontexts.network-sandbox-diagnostic" => {
          let probe = network_probe::start()?;
          network_probe::restrict_outbound(probe.allowed_port)?;
          let native = probe.native_connections();
          Some((probe, native))
        }
        "domains.perspectives.mycontexts.network-control-diagnostic" |
        "domains.perspectives.mycontexts.network-guest-diagnostic" => {
          let probe = network_probe::start()?;
          let native = probe.native_connections();
          Some((probe, native))
        }
        _ => None,
      };
      for window in &app.config().app.windows {
        if !window.create {
          let mut builder = tauri::WebviewWindowBuilder::from_config(app, window)?
            .initialization_script("Object.defineProperty(window, '__MYCONTEXTS_HOST__', { value: 'standalone' });");
          if let Some((probe, (native_allowed, native_denied))) = &network_probe {
            let external = if app.config().identifier == "domains.perspectives.mycontexts.network-guest-diagnostic" {
              ", externalUrl: 'https://1.1.1.1/'"
            } else {
              ""
            };
            builder = builder.initialization_script(&format!(
              "Object.defineProperty(window, '__NETWORK_PROBE__', {{ value: Object.freeze({{ allowedPort: {}, deniedPort: {}, native: {{ allowed: {}, denied: {} }}{} }}) }});",
              probe.allowed_port, probe.denied_port, native_allowed, native_denied, external
            ));
          }
          let profile = match (app.config().identifier.as_str(), window.label.as_str()) {
            ("domains.perspectives.mycontexts.storage-isolation-diagnostic", "profile-a") =>
              Some([104, 183, 16, 234, 247, 171, 64, 79, 133, 147, 168, 241, 167, 144, 230, 34]),
            ("domains.perspectives.mycontexts.storage-isolation-diagnostic", "profile-b") =>
              Some([138, 198, 11, 23, 125, 140, 76, 199, 191, 59, 128, 125, 88, 42, 152, 205]),
            ("domains.perspectives.mycontexts.storage-collision-diagnostic", "profile-a" | "profile-b") =>
              Some([220, 231, 79, 41, 51, 9, 69, 157, 133, 211, 237, 11, 243, 129, 202, 78]),
            ("domains.perspectives.mycontexts.storage-isolation-diagnostic" | "domains.perspectives.mycontexts.storage-collision-diagnostic", _) =>
              return Err(format!("Unexpected storage diagnostic window: {}", window.label).into()),
            _ => None,
          };
          if let Some(profile) = profile {
            builder = builder.profile_identifier(profile);
          }
          builder.build()?;
        }
      }
      Ok(())
    })
    .build(tauri::generate_context!())
    .expect("error while building tauri application")
    .run(|_app, _event| {
      #[cfg(target_os = "macos")]
      match _event {
        tauri::RunEvent::ExitRequested { api, .. } => {
          if desktop::quit(_app) {
            api.prevent_exit();
          }
        }
        tauri::RunEvent::Exit => desktop::exiting(_app),
        _ => {}
      }
    });
}
