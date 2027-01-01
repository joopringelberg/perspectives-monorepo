// Going on with a backup after the computer was lost, in the desktop application. See recovery.md of
// perspectives-core for what happens.

import * as React from "react";
import { useCallback, useEffect, useLayoutEffect, useRef, useState } from "react";
import type { FC, ReactNode } from "react";
import { Alert, Button } from "react-bootstrap";
import { CHANGED, Failure, RestoreBackup, showMoment, t, useRequests, Working } from "./desktopBackup";
import { desktopHost, type BackupOperation, type BackupStatus, type RecoveredChange, type RecoveryStatus } from "./desktopHost";

const POLL_INTERVAL = 5_000;
const POLL_INTERVAL_FINISHED = 60_000;
// What the user has seen of the result.
const SEEN = "recoveryNoticeSeen";

function useRecoveryStatus(): RecoveryStatus | undefined {
  const [status, setStatus] = useState<RecoveryStatus>();
  const refresh = useCallback(async () => {
    try {
      setStatus(await desktopHost()?.backup("recoveryStatus") as RecoveryStatus | null ?? undefined);
    } catch (error) {
      console.error("Could not get the status of the recovery:", error);
    }
  }, []);
  const interval = status && !status.finished ? POLL_INTERVAL : POLL_INTERVAL_FINISHED;
  useEffect(() => {
    const listener = () => void refresh();
    void refresh();
    // The PDR may still be starting.
    const soon = setTimeout(listener, 3000);
    window.addEventListener(CHANGED, listener);
    return () => { clearTimeout(soon); window.removeEventListener(CHANGED, listener); };
  }, [refresh]);
  useEffect(() => {
    const timer = setInterval(() => void refresh(), interval);
    return () => clearInterval(timer);
  }, [refresh, interval]);
  return status;
}

// A button that first explains what it does.
const Confirmed: FC<{ operation: BackupOperation; label: string; children: ReactNode }> = ({ operation, label, children }) => {
  const [asking, setAsking] = useState(false);
  const { busy, failure, ask } = useRequests();
  if (!asking) return <Button size="sm" className="me-2" variant="secondary" onClick={() => setAsking(true)}>{label}</Button>;
  return <div className="mt-2">
    <p className="mb-2">{children}</p>
    <Button size="sm" className="me-2" disabled={busy} onClick={() => void ask(operation)}>{label}</Button>
    <Button size="sm" variant="secondary" disabled={busy} onClick={() => setAsking(false)}>{t("cancel")}</Button>
    <Failure>{failure}</Failure>
  </div>;
};

export const StartRecovery: FC = () =>
  <Confirmed operation="recover" label={t("recover")}>{t("recover_confirm")}</Confirmed>;

const names = (status: RecoveryStatus): string => status.peers.filter(peer => !peer.answered).map(peer => peer.name).join(", ");

const Competing: FC<{ status: RecoveryStatus }> = ({ status }) => <>
  {t("recover_competing", { moment: showMoment(status.decidedAt), other: status.competing.map(showMoment).join(", ") })}{" "}
  <Confirmed operation="recover" label={t("recover_here")}>{t("recover_here_confirm")}</Confirmed>
</>;

const Recovering: FC<{ status?: RecoveryStatus }> = ({ status }) => {
  if (!status) return <Working>{t("recovering")}</Working>;
  if (status.competing.length > 0) return <Competing status={status} />;
  const answered = status.peers.filter(peer => peer.answered).length;
  return <>
    <Working>{t("recovering")}</Working>
    {status.peers.length > 0 && <p className="mb-1">{t("recovering_progress", { answered, all: status.peers.length })}</p>}
    {answered < status.peers.length && <>
      <p className="mb-2">{t("recovering_waiting", { names: names(status) })}</p>
      <Confirmed operation="continueWithout" label={t("continue_without")}>{t("continue_without_confirm", { names: names(status) })}</Confirmed>
    </>}
  </>;
};

const Changes: FC<{ title: string; changes: RecoveredChange[] }> = ({ title, changes }) => changes.length === 0 ? null : <>
  <p className="mb-1">{title}</p>
  <ul>{changes.map(({ what, value }, index) => <li key={index}>{what}: <span className="text-break">{value}</span></li>)}</ul>
</>;

// Everything there is to tell about a recovery.
export const RecoveryReport: FC = () => {
  const status = useRecoveryStatus();
  if (!status) return null;
  const { superseded, finished, backupMade, contexts, lost, refused, stuck } = status;
  return <section className="mt-4">
    <h3 className="fs-5">{t("recovery_title")}</h3>
    {superseded && <p>{t("superseded", { moment: showMoment(status.decidedAt) })}</p>}
    {!superseded && !finished && <Recovering status={status} />}
    {finished && <>
      <p>{t("recovered", { moment: showMoment(status.decidedAt) })}</p>
      <p>{backupMade ? t("recovered_unshared", { moment: showMoment(backupMade) }) : t("recovered_unshared_unknown")}</p>
      {status.competing.length > 0 && <Alert variant="warning"><Competing status={status} /></Alert>}
      {names(status) && <p>{t("recovered_locked", { names: names(status) })}</p>}
      {contexts.length > 0 && <>
        <p className="mb-1">{t("recovered_contexts")}</p>
        <ul>{contexts.map(({ role, name }) => <li key={role}><a href={`?opencontext=${encodeURIComponent(role)}`} target="_blank" rel="noreferrer">{name}</a></li>)}</ul>
      </>}
      <Changes title={t("recovered_lost")} changes={lost} />
      <Changes title={t("recovered_stuck")} changes={stuck} />
      <Changes title={t("recovered_refused")} changes={refused} />
    </>}
  </section>;
};

// What the user has to know at the top of MyContexts.
export const RecoveryNotice: FC<{ access: BackupStatus["access"]; onShow: () => void; onResize: () => void }> = ({ access, onShow, onResize }) => {
  const status = useRecoveryStatus();
  const [seen, setSeen] = useState<unknown>();
  const notice = useRef<HTMLDivElement>(null);
  const height = useRef(0);
  useEffect(() => { void desktopHost()?.keyValues.get(SEEN).then(value => setSeen(value ?? ""), () => setSeen("")); }, []);
  useLayoutEffect(() => {
    const present = notice.current?.offsetHeight ?? 0;
    if (present === height.current) return;
    height.current = present;
    onResize();
  });
  if (access === "superseded") {
    return <Alert ref={notice} variant="warning" className="mb-0 py-2 rounded-0">
      <p className="mb-2">{t("superseded", { moment: showMoment(status?.decidedAt) })}</p>
      <Confirmed operation="recover" label={t("recover_here")}>{t("recover_here_confirm")}</Confirmed>
      <RestoreBackup />
    </Alert>;
  }
  if (access === "recovering") {
    return <Alert ref={notice} variant="info" className="mb-0 py-2 rounded-0"><Recovering status={status} /></Alert>;
  }
  if (!status?.finished || seen === undefined) return null;
  // Something new makes it appear again.
  const present = [status.decidedAt, names(status), status.lost.length, status.refused.length, status.stuck.length, status.competing.length].join("|");
  if (present === seen) return null;
  function hide() {
    setSeen(present);
    desktopHost()?.keyValues.set(SEEN, present).catch(error => console.error("Could not remember that this was seen:", error));
  }
  const messages = [
    status.competing.length > 0 && t("recovered_competing"),
    status.refused.length > 0 && t("recovered_old_computer"),
    names(status) && t("recovered_locked", { names: names(status) }),
  ].filter(Boolean);
  return <Alert ref={notice} variant="info" className="mb-0 py-2 rounded-0" dismissible closeLabel={t("later")} onClose={hide}>
    {messages.length > 0 ? messages.join(" ") : t("recovered", { moment: showMoment(status.decidedAt) })}{" "}
    <Button size="sm" onClick={onShow}>{t("show")}</Button>
  </Alert>;
};
