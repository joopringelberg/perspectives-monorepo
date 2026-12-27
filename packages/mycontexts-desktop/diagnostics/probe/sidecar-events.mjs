export function listenForSidecarMessages(event, label, port, reportError) {
  return event.listen("sidecar-probe", ({ payload }) => {
    if ((payload.client ?? payload.id) !== label) {
      reportError("response belongs to another window");
    } else if (payload.type === "error") {
      reportError(payload.error);
    } else {
      port.postMessage(payload.message);
    }
  }, { target: { kind: "WebviewWindow", label } });
}
