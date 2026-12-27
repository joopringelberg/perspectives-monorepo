use tauri::{
    ipc::{InvokeBody, Request, Response},
    Manager, Runtime, WebviewWindow,
};

const DIAGNOSTIC_ID: &str = "domains.perspectives.mycontexts.binary-diagnostic";
const DIAGNOSTIC_WINDOW: &str = "binary-probe";

#[tauri::command]
pub fn binary_probe_echo<R: Runtime>(
    window: WebviewWindow<R>,
    request: Request<'_>,
) -> Result<Response, &'static str> {
    if window.app_handle().config().identifier != DIAGNOSTIC_ID
        || window.label() != DIAGNOSTIC_WINDOW
    {
        return Err("Binary diagnostic is unavailable to this window");
    }

    match request.body() {
        InvokeBody::Raw(bytes) if bytes.len() <= crate::binary_transfer::CHUNK_BYTES => {
            Ok(Response::new(bytes.clone()))
        }
        InvokeBody::Raw(_) => Err("Binary diagnostic chunk exceeds limit"),
        InvokeBody::Json(_) => Err("Binary diagnostic requires raw bytes"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tauri::{
        ipc::{CallbackFn, InvokeResponseBody},
        test::{get_ipc_response, mock_builder, mock_context, noop_assets, INVOKE_KEY},
        webview::InvokeRequest,
        WebviewWindowBuilder,
    };

    fn request(body: InvokeBody) -> InvokeRequest {
        InvokeRequest {
            cmd: "binary_probe_echo".into(),
            callback: CallbackFn(0),
            error: CallbackFn(1),
            url: "tauri://localhost".parse().unwrap(),
            body,
            headers: Default::default(),
            invoke_key: INVOKE_KEY.into(),
        }
    }

    #[test]
    fn raw_ipc_echo_is_bounded_and_restricted_to_the_diagnostic_window() {
        let mut context = mock_context(noop_assets());
        context.config_mut().identifier = DIAGNOSTIC_ID.into();
        let app = mock_builder()
            .invoke_handler(tauri::generate_handler![binary_probe_echo])
            .build(context)
            .unwrap();
        let allowed = WebviewWindowBuilder::new(&app, DIAGNOSTIC_WINDOW, Default::default())
            .build()
            .unwrap();
        let other = WebviewWindowBuilder::new(&app, "other", Default::default())
            .build()
            .unwrap();

        for bytes in [
            vec![],
            vec![0, 255, 128],
            vec![42; crate::binary_transfer::CHUNK_BYTES],
        ] {
            match get_ipc_response(&allowed, request(InvokeBody::Raw(bytes.clone()))).unwrap() {
                InvokeResponseBody::Raw(result) => assert_eq!(result, bytes),
                InvokeResponseBody::Json(_) => panic!("Expected a raw IPC response"),
            }
        }
        assert!(get_ipc_response(
            &allowed,
            request(InvokeBody::Raw(vec![
                0;
                crate::binary_transfer::CHUNK_BYTES + 1
            ]))
        )
        .is_err());
        assert!(
            get_ipc_response(&allowed, request(InvokeBody::Json(serde_json::json!({})))).is_err()
        );
        assert!(get_ipc_response(&other, request(InvokeBody::Raw(vec![1]))).is_err());
    }

    #[test]
    fn raw_ipc_echo_is_unavailable_in_the_main_application() {
        let app = mock_builder()
            .invoke_handler(tauri::generate_handler![binary_probe_echo])
            .build(mock_context(noop_assets()))
            .unwrap();
        let window = WebviewWindowBuilder::new(&app, DIAGNOSTIC_WINDOW, Default::default())
            .build()
            .unwrap();
        assert!(get_ipc_response(&window, request(InvokeBody::Raw(vec![1]))).is_err());
    }
}
