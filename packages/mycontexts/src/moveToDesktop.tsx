// Moving the installation in the browser to the desktop application. Everything here is only shown in the browser.

import * as React from "react";
import { useCallback, useEffect, useRef, useState } from "react";
import type { FC } from "react";
import { Alert, Button, Container, Form, Modal } from "react-bootstrap";
import { i18next } from "perspectives-react";
import { areKeysOfAccount, moveConditions, moveToDesktop, type MoveConditions, type MovedToDesktop, type MoveFile } from "./browserMove";
import { KeyPairFileUploader, type KeyPair } from "./configurationComponents";
import { explain, Failure, Working } from "./desktopBackup";
import { isLongEnough } from "./moveFile";

const t = (key: string): string => i18next.t(key, { ns: "mycontexts" });

const MissingKeys: FC<{ keyFile: string }> = ({ keyFile }) => <Alert variant="warning">
  <p><strong>{t("move_noKeys")}</strong></p>
  <p>{t("move_noKeys_file")}<br /><code className="text-break">{keyFile}</code></p>
  <p className="mb-0">{t("move_noKeys_lost")}</p>
</Alert>;

// Asks for the passphrase, and for the key pair if it is not in the browser. onReady receives what has been checked.
const MoveForm: FC<{ conditions: MoveConditions; label: string; onReady: (pair: KeyPair, passphrase: string) => void }> = ({ conditions, label, onReady }) => {
  const [chosen, setChosen] = useState<KeyPair | null>(null);
  const [passphrase, setPassphrase] = useState("");
  const [again, setAgain] = useState("");
  const [checking, setChecking] = useState(false);
  const [failure, setFailure] = useState<string>();
  if ("obstacle" in conditions) return <Alert variant="info">{t(`move_${conditions.obstacle}`)}</Alert>;
  const pair = conditions.keyPair ?? chosen;
  const differs = passphrase !== again;

  async function check(event: React.FormEvent) {
    event.preventDefault();
    if (!pair) return;
    setFailure(undefined);
    if (!isLongEnough(passphrase)) return setFailure(explain("shortPassphrase"));
    setChecking(true);
    const fits = await areKeysOfAccount(pair).finally(() => setChecking(false));
    if (fits) onReady(pair, passphrase);
    else setFailure(explain("otherKeys"));
  }
  return <Form onSubmit={event => void check(event)}>
    {!conditions.keyPair && <>
      <MissingKeys keyFile={conditions.keyFile} />
      <div className="mb-3"><KeyPairFileUploader setKeyPairFile={setChosen} label={t("move_choose_keys")} /></div>
    </>}
    <p>{t("move_passphrase_explanation")}</p>
    <Form.Group controlId="movePassphrase" className="mb-2">
      <Form.Label>{t("backup_passphrase")}</Form.Label>
      <Form.Control type="password" autoComplete="new-password" value={passphrase} onChange={event => setPassphrase(event.target.value)} />
    </Form.Group>
    <Form.Group controlId="movePassphraseAgain" className="mb-3">
      <Form.Label>{t("backup_passphrase_again")}</Form.Label>
      <Form.Control type="password" autoComplete="new-password" value={again} isInvalid={again !== "" && differs} onChange={event => setAgain(event.target.value)} />
      <Form.Control.Feedback type="invalid">{t("backup_passphrase_differs")}</Form.Control.Feedback>
    </Form.Group>
    {checking ? <Working>{t("move_checking")}</Working> : <Button type="submit" disabled={!pair || !passphrase || differs}>{label}</Button>}
    <Failure>{failure}</Failure>
  </Form>;
};

// Gives the file to the browser to save, and again when the user asks for it.
const SaveFile: FC<{ result: MoveFile }> = ({ result: { file, name } }) => {
  const link = useRef<HTMLAnchorElement>(null);
  const [address, setAddress] = useState<string>();
  useEffect(() => {
    const url = URL.createObjectURL(file);
    setAddress(url);
    return () => URL.revokeObjectURL(url);
  }, [file]);
  useEffect(() => { if (address) link.current?.click(); }, [address]);
  return <>
    <p>{t("moved_explanation")}<br /><code className="text-break">{name}</code></p>
    <p>{t("moved_saved")}</p>
    {address && <a ref={link} className="btn btn-primary" href={address} download={name}>{t("moved_save")}</a>}
  </>;
};

// Nothing else can be done while this is shown.
const Moving: FC<{ pair: KeyPair; passphrase: string; onRefused: (failure: string) => void }> = ({ pair, passphrase, onRefused }) => {
  const [result, setResult] = useState<MoveFile>();
  const [failure, setFailure] = useState<string>();
  const begun = useRef(false);
  useEffect(() => {
    if (begun.current) return;
    begun.current = true;
    let started = false;
    moveToDesktop(pair, passphrase, () => { started = true; }).then(setResult, error => {
      console.error("The move to the desktop application failed:", error);
      if (started) setFailure(explain(error));
      else onRefused(explain(error));
    });
  }, [pair, passphrase, onRefused]);
  return <Modal show backdrop="static" keyboard={false} centered aria-labelledby="move-title">
    <Modal.Header><Modal.Title id="move-title">{t(result ? "moved_title" : "move_title")}</Modal.Title></Modal.Header>
    <Modal.Body>
      {result && <SaveFile result={result} />}
      {failure && <>
        <Alert variant="warning">{t("move_failed")} {failure}</Alert>
        <Button onClick={() => window.location.reload()}>{t("move_go_on")}</Button>
      </>}
      {!result && !failure && <Working>{t("move_busy")}</Working>}
    </Modal.Body>
  </Modal>;
};

function useConditions(): MoveConditions | undefined {
  const [conditions, setConditions] = useState<MoveConditions>();
  useEffect(() => {
    moveConditions().then(setConditions, error => console.error("Could not see whether this installation can move:", error));
  }, []);
  return conditions;
}

export const MoveToDesktop: FC = () => {
  const conditions = useConditions();
  const [checked, setChecked] = useState<{ pair: KeyPair; passphrase: string }>();
  const [moving, setMoving] = useState(false);
  const [failure, setFailure] = useState<string>();
  const onRefused = useCallback((reason: string) => {
    setMoving(false);
    setFailure(reason);
  }, []);
  if (!conditions) return null;
  return <Container className="pt-3">
    <h3 className="fs-5">{t("move_title")}</h3>
    <p>{t("move_explanation")}</p>
    {!("obstacle" in conditions) && <p>{t("move_steps")}</p>}
    {checked
      ? <Alert variant="warning">
        <p>{t("move_confirm")}</p>
        <Button className="me-2" onClick={() => setMoving(true)}>{t("backup_move_confirm_button")}</Button>
        <Button variant="secondary" onClick={() => setChecked(undefined)}>{t("backup_cancel")}</Button>
      </Alert>
      : <MoveForm conditions={conditions} label={t("move_button")} onReady={(pair, passphrase) => setChecked({ pair, passphrase })} />}
    <Failure>{failure}</Failure>
    {checked && moving && <Moving {...checked} onRefused={onRefused} />}
  </Container>;
};

// Shown instead of MyContexts once the installation has moved.
export const MovedInBrowser: FC<{ moved: MovedToDesktop }> = ({ moved }) => {
  const conditions = useConditions();
  const [asking, setAsking] = useState(false);
  const [busy, setBusy] = useState(false);
  const [result, setResult] = useState<MoveFile>();
  const [failure, setFailure] = useState<string>();
  async function makeAgain(pair: KeyPair, passphrase: string) {
    setBusy(true);
    setFailure(undefined);
    try {
      setResult(await moveToDesktop(pair, passphrase, () => {}));
    } catch (error) {
      console.error("The file could not be made again:", error);
      setFailure(explain(error));
    } finally {
      setBusy(false);
    }
  }
  return <Container className="mt-4">
    <h1 className="fs-3">{t("moved_title")}</h1>
    {result
      ? <SaveFile result={result} />
      : <>
        <p>{t("moved_explanation")}<br /><code className="text-break">{moved.name}</code></p>
        <p>{t("moved_saved")}</p>
        <p>{t("moved_lost")}</p>
        {!asking && <Button variant="secondary" onClick={() => setAsking(true)}>{t("moved_again")}</Button>}
        {asking && conditions && (busy
          ? <Working>{t("move_busy")}</Working>
          : <MoveForm conditions={conditions} label={t("moved_again")} onReady={(pair, passphrase) => void makeAgain(pair, passphrase)} />)}
      </>}
    <Failure>{failure}</Failure>
  </Container>;
};

// Shown in the other windows during the move.
export const MovingElsewhere: FC = () => <Container className="mt-4"><Working>{t("move_elsewhere")}</Working></Container>;
