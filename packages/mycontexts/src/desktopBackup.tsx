// Backups of the installation in the desktop application, and moving it to another computer.
// Everything here is only shown there.

import * as React from "react";
import { useCallback, useEffect, useLayoutEffect, useRef, useState } from "react";
import type { FC, ReactNode } from "react";
import { Alert, Button, Container, Form, Modal, Spinner } from "react-bootstrap";
import { i18next } from "perspectives-react";
import { RecoveryNotice, RecoveryReport, StartRecovery } from "./desktopRecovery";
import { desktopHost, type BackupOperation, type BackupStatus } from "./desktopHost";

const POLL_INTERVAL = 60_000;
const POLL_INTERVAL_BUSY = 1_000;
// Tells everything that shows the status that the user has changed something.
export const CHANGED = "mycontexts-backup-changed";

export const t = (key: string, values: Record<string, unknown> = {}): string => i18next.t(`backup_${key}`, { ns: "mycontexts", ...values });
export const showMoment = (moment?: string | number): string =>
  moment ? new Date(moment).toLocaleString(i18next.language, { dateStyle: "long", timeStyle: "short" }) : "";

// The desktop application names the problems that a user can solve; others are shown as they are.
export function explain(problem: unknown): string {
  const text = problem instanceof Error ? problem.message : String(problem);
  const key = `backup_error_${text.replace(/^backup:/, "")}`;
  return i18next.exists(key, { ns: "mycontexts" }) ? i18next.t(key, { ns: "mycontexts" }) : t("error_other", { reason: text });
}

function useBackupStatus(): { status?: BackupStatus; refresh: () => Promise<void> } {
  const [status, setStatus] = useState<BackupStatus>();
  const refresh = useCallback(async () => {
    try {
      setStatus(await desktopHost()?.backup("status") as BackupStatus | undefined);
    } catch (error) {
      console.error("Could not get the status of the backup:", error);
    }
  }, []);
  const interval = status?.busy ? POLL_INTERVAL_BUSY : POLL_INTERVAL;
  useEffect(() => {
    const listener = () => void refresh();
    void refresh();
    window.addEventListener(CHANGED, listener);
    return () => window.removeEventListener(CHANGED, listener);
  }, [refresh]);
  useEffect(() => {
    const timer = setInterval(() => void refresh(), interval);
    return () => clearInterval(timer);
  }, [refresh, interval]);
  return { status, refresh };
}

// Performs one request at a time and shows why it failed.
export function useRequests() {
  const [busy, setBusy] = useState(false);
  const [failure, setFailure] = useState<string>();
  async function perform<T>(action: () => Promise<T>): Promise<T | undefined> {
    setBusy(true);
    setFailure(undefined);
    try {
      return await action();
    } catch (error) {
      setFailure(explain(error));
      return undefined;
    } finally {
      setBusy(false);
    }
  }
  const ask = (operation: BackupOperation, passphrase?: string) => perform(async () => {
    try {
      await desktopHost()?.backup(operation, passphrase);
      return true;
    } finally {
      window.dispatchEvent(new Event(CHANGED));
    }
  });
  return { busy, failure, perform, ask };
}

export const Failure: FC<{ children?: ReactNode }> = ({ children }) =>
  children ? <Alert variant="danger" className="mt-2">{children}</Alert> : null;

export const Working: FC<{ children: ReactNode }> = ({ children }) =>
  <p role="status"><Spinner size="sm" className="me-2" aria-hidden="true" />{children}</p>;

const ChoosePath: FC<{ operation: "chooseFolder" | "chooseBackup"; label: string; path?: string; onChosen: (path: string) => void }> =
  ({ operation, label, path, onChosen }) => {
    const { busy, failure, perform } = useRequests();
    async function choose() {
      const chosen = await perform(async () => desktopHost()?.backup(operation));
      if (typeof chosen === "string") onChosen(chosen);
    }
    return <div className="mb-3">
      <Button variant="secondary" disabled={busy} onClick={() => void choose()}>{label}</Button>
      {path && <div className="mt-1 text-break"><code>{path}</code></div>}
      <Failure>{failure}</Failure>
    </div>;
  };

// Chooses the folder and the passphrase. What has been set up before can stay as it is.
const BackupSetup: FC<{ status: BackupStatus; onDone: () => void }> = ({ status, onDone }) => {
  const [folder, setFolder] = useState(status.folder);
  const [passphrase, setPassphrase] = useState("");
  const [again, setAgain] = useState("");
  const { busy, failure, ask } = useRequests();
  const needsPassphrase = !status.hasPassphrase;
  const differs = passphrase !== again;
  const ready = folder !== undefined && !differs && (passphrase !== "" || !needsPassphrase);

  async function save(event: React.FormEvent) {
    event.preventDefault();
    if (await ask("configure", passphrase || undefined)) onDone();
  }
  return <Form onSubmit={event => void save(event)}>
    <p>{t("folder_explanation")}</p>
    <ChoosePath operation="chooseFolder" label={t("choose_folder")} path={folder} onChosen={setFolder} />
    <p>{t("passphrase_explanation")}</p>
    {!needsPassphrase && <p>{t("passphrase_unchanged")}</p>}
    <Form.Group controlId="backupPassphrase" className="mb-2">
      <Form.Label>{t("passphrase")}</Form.Label>
      <Form.Control type="password" autoComplete="new-password" value={passphrase} onChange={event => setPassphrase(event.target.value)} />
    </Form.Group>
    <Form.Group controlId="backupPassphraseAgain" className="mb-3">
      <Form.Label>{t("passphrase_again")}</Form.Label>
      <Form.Control type="password" autoComplete="new-password" value={again} isInvalid={again !== "" && differs}
        onChange={event => setAgain(event.target.value)} />
      <Form.Control.Feedback type="invalid">{t("passphrase_differs")}</Form.Control.Feedback>
    </Form.Group>
    <Button type="submit" disabled={busy || !ready}>{t("start")}</Button>
    <Failure>{failure}</Failure>
  </Form>;
};

const MoveInstallation: FC = () => {
  const [asking, setAsking] = useState(false);
  const { busy, failure, ask } = useRequests();
  return <section className="mt-4">
    <h3 className="fs-5">{t("move_title")}</h3>
    <p>{t("move_explanation")}</p>
    {!asking && <Button variant="secondary" onClick={() => setAsking(true)}>{t("move_button")}</Button>}
    {asking && <Alert variant="warning">
      <p>{t("move_confirm")}</p>
      {busy ? <Working>{t("move_busy")}</Working> : <>
        <Button className="me-2" onClick={() => void ask("move")}>{t("move_confirm_button")}</Button>
        <Button variant="secondary" onClick={() => setAsking(false)}>{t("cancel")}</Button>
      </>}
    </Alert>}
    <Failure>{failure}</Failure>
  </section>;
};

export const BackupSettings: FC = () => {
  const { status, refresh } = useBackupStatus();
  const [changing, setChanging] = useState(false);
  const { busy, ask } = useRequests();
  if (!status) return null;
  if (status.access === "readonly") return <Container className="pt-3"><p>{t("readonly", { moment: showMoment(status.since) })}</p></Container>;
  if (status.access !== "writable") return <Container className="pt-3"><RecoveryReport /></Container>;

  const isSetUp = status.folder !== undefined && status.hasPassphrase;
  async function makeNow() {
    const made = ask("now");
    await refresh();
    await made;
  }
  return <Container className="pt-3">
    {status.last
      ? <p>{t("last", { moment: showMoment(status.last.made) })}<br /><span className="text-break">{status.last.name}</span></p>
      : <p>{t("none")}</p>}
    {status.problem && <Alert variant="warning">
      {t("problem", { moment: showMoment(status.problem.when) })} {explain(status.problem.code)}
    </Alert>}
    {isSetUp && !changing
      ? <>
        <p>{t("automatic")}<br /><code className="text-break">{status.folder}</code></p>
        {status.busy || busy ? <Working>{t("busy")}</Working> : <>
          <Button className="me-2 mb-2" onClick={() => void makeNow()}>{t("now")}</Button>
          <Button className="mb-2" variant="secondary" onClick={() => setChanging(true)}>{t("change")}</Button>
        </>}
        <MoveInstallation />
      </>
      : <BackupSetup status={status} onDone={() => setChanging(false)} />}
    <RecoveryReport />
  </Container>;
};

// Opens a backup on this computer. If that succeeds, MyContexts starts again with what was in it.
export const RestoreBackup: FC<{ className?: string }> = ({ className }) => {
  const [show, setShow] = useState(false);
  const [path, setPath] = useState<string>();
  const [passphrase, setPassphrase] = useState("");
  const { busy, failure, ask } = useRequests();
  return <>
    <Button variant="secondary" className={className} onClick={() => setShow(true)}>{t("restore_button")}</Button>
    <Modal show={show} onHide={() => { if (!busy) setShow(false); }} aria-labelledby="restore-title" centered>
      <Modal.Header closeButton closeLabel={i18next.t("genericClose", { ns: "mycontexts" })}>
        <Modal.Title id="restore-title">{t("restore_title")}</Modal.Title>
      </Modal.Header>
      <Form onSubmit={event => { event.preventDefault(); void ask("restore", passphrase); }}>
        <Modal.Body>
          <p>{t("restore_explanation")}</p>
          <ChoosePath operation="chooseBackup" label={t("choose_backup")} path={path} onChosen={setPath} />
          <Form.Group controlId="restorePassphrase">
            <Form.Label>{t("passphrase")}</Form.Label>
            <Form.Control type="password" autoComplete="off" value={passphrase} onChange={event => setPassphrase(event.target.value)} />
          </Form.Group>
          <Failure>{failure}</Failure>
          {busy && <Working>{t("restore_busy")}</Working>}
        </Modal.Body>
        <Modal.Footer>
          <Button type="submit" disabled={busy || !path || !passphrase}>{t("restore_start")}</Button>
        </Modal.Footer>
      </Form>
    </Modal>
  </>;
};

// Shown instead of MyContexts when this installation has moved, or when that did not succeed completely.
export const MovedInstallation: FC<{ status: BackupStatus }> = ({ status }) => {
  const { busy, failure, ask } = useRequests();
  const [folder, setFolder] = useState<string>();
  const { access, last, problem } = status;
  const hasFinal = access === "retired" && last?.final;
  async function tryAgain() {
    // Without a new folder the one of last time is used.
    if (folder && !await ask("configure")) return;
    await ask("move");
  }
  return <Container className="mt-4">
    <h1 className="fs-3">{t(hasFinal ? "moved_title" : "moving_title")}</h1>
    {hasFinal
      ? <>
        <p>{t("moved_explanation")}</p>
        <p className="text-break"><code>{status.folder}/{last.name}</code></p>
        <p>{t("moved_once")}</p>
      </>
      : <Alert variant="warning">{t(access === "retired" ? "moved_without_file" : "moving_failed")} {problem && explain(problem.code)}</Alert>}
    {busy ? <Working>{t("move_busy")}</Working> : <>
      <ChoosePath operation="chooseFolder" label={t("choose_other_folder")} path={folder} onChosen={setFolder} />
      <Button className="me-2 mb-2" onClick={() => void tryAgain()}>{t(hasFinal ? "moved_again" : "try_again")}</Button>
      {access === "retiring"
        ? <Button className="mb-2" variant="secondary" onClick={() => void ask("cancelMove")}>{t("move_cancel")}</Button>
        : hasFinal && <RestoreBackup className="mb-2" />}
    </>}
    <Failure>{failure}</Failure>
  </Container>;
};

// Tells at the top of MyContexts what the user has to know about backups.
export const BackupNotice: FC<{ onSetUp: () => void; onResize: () => void }> = ({ onSetUp, onResize }) => {
  const { status } = useBackupStatus();
  const [hidden, setHidden] = useState<string>();
  const [asking, setAsking] = useState(false);
  const { busy, failure, ask } = useRequests();
  const notice = useRef<HTMLDivElement>(null);
  const height = useRef(0);
  useLayoutEffect(() => {
    const present = notice.current?.offsetHeight ?? 0;
    if (present === height.current) return;
    height.current = present;
    onResize();
  });
  if (!status) return null;
  if (status.access === "readonly") {
    return <Alert ref={notice} variant="info" className="mb-0 py-2 rounded-0">
      {t("readonly", { moment: showMoment(status.since) })}{" "}
      {asking
        ? <>{t("close_confirm")}{" "}
          <Button size="sm" className="me-2" disabled={busy} onClick={() => void ask("discard")}>{t("close_confirm_button")}</Button>
          <Button size="sm" variant="secondary" disabled={busy} onClick={() => setAsking(false)}>{t("cancel")}</Button></>
        : <><Button size="sm" className="me-2" variant="secondary" onClick={() => setAsking(true)}>{t("close")}</Button><StartRecovery /></>}
      <Failure>{failure}</Failure>
    </Alert>;
  }
  const { warning, last, problem, access } = status;
  return <div ref={notice}>
    <RecoveryNotice access={access} onShow={onSetUp} onResize={onResize} />
    {warning && warning !== hidden && <Alert variant="warning" className="mb-0 py-2 rounded-0" dismissible closeLabel={t("later")} onClose={() => setHidden(warning)}>
      {t(`warning_${warning}`, { moment: showMoment(last?.made) })} {warning !== "notSetUp" && problem && explain(problem.code)}{" "}
      <Button size="sm" onClick={onSetUp}>{t(warning === "notSetUp" ? "set_up" : "show")}</Button>
    </Alert>}
  </div>;
};
