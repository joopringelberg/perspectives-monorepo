import * as React from "react";
import type { FC } from "react";
import { Container } from "react-bootstrap";
import { i18next } from "perspectives-react";
import { loadLanguageResources } from "./i18next";

// Shown instead of MyContexts when the desktop application cannot open the installation.
// The preferred language is part of that installation, so the language of the system is used.
export async function prepareDesktopStartError(): Promise<void> {
  const language = navigator.language.startsWith("nl") ? "nl" : "en";
  await i18next.init({ lng: language, fallbackLng: false, ns: ["mycontexts", "preact"] });
  await loadLanguageResources(language);
}

export const DesktopStartError: FC<{ reason: string }> = ({ reason }) =>
  <Container role="alert" className="mt-4">
    <h2>{i18next.t("desktopStartError_title", { ns: "mycontexts" })}</h2>
    {reason === "newerVersion"
      ? <p>{i18next.t("desktopStartError_newerVersion", { ns: "mycontexts" })}</p>
      : <>
        {reason === "keysMissing" && <p>{i18next.t("desktopStartError_keysMissing", { ns: "mycontexts" })}</p>}
        <p>{i18next.t("desktopStartError_message", { ns: "mycontexts" })}</p>
        <p><code>{reason}</code></p>
      </>}
  </Container>;
