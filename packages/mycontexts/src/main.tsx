// import React, { StrictMode } from 'react';
import React from 'react';
import ReactDOM from 'react-dom';
import * as ReactDOMClient from 'react-dom/client';
// This fetches a font. Here a failure is harmless; as a style of App, which is loaded later, it would
// keep App from loading when there is no network.
import 'bootswatch/dist/spacelab/bootstrap.min.css';
import { desktopHost, type BackupStatus } from './desktopHost';

// Add the axe-core integration in development mode only
if (import.meta.env.DEV && import.meta.env.VITE_DISABLE_AXE !== 'true') {
  import('@axe-core/react').then(axeModule => {
    const { default: axe } = axeModule;
    axe(React, ReactDOM, 1000, {
      rules: [
        // You can configure specific rules here
        { id: 'color-contrast', enabled: true },
      ]
    });
  });
}

const { createRoot } = ReactDOMClient;

const root = createRoot(document.getElementById('root')!);

async function start(): Promise<void> {
  try {
    await desktopHost()?.ready();
  } catch (error) {
    const { DesktopStartError, prepareDesktopStartError } = await import('./desktopStartError');
    await prepareDesktopStartError();
    root.render(<DesktopStartError reason={error instanceof Error ? error.message : String(error)} />);
    return;
  }
  const status = await desktopHost()?.backup("status") as BackupStatus | undefined;
  if (status?.access === "retiring" || status?.access === "retired") {
    const [{ prepareDesktopStartError }, { MovedInstallation }] = await Promise.all([import('./desktopStartError'), import('./desktopBackup')]);
    await prepareDesktopStartError();
    root.render(<MovedInstallation status={status} />);
    return;
  }
  // App reads settings as soon as it is loaded.
  const { default: App } = await import('./App.tsx');
  root.render(
    // <StrictMode>
      <App />
    // </StrictMode>,
  );
}

void start();
