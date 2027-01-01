// Create a new file: src/Settings.tsx (or update your existing Settings component)
import * as React from 'react';
import { Tab, Tabs } from 'react-bootstrap';
import NotificationsSettings from './notificationsSettings';
import {i18next} from 'perspectives-react';
import { ModelSettings } from './modelSettings';
import { BackupSettings } from './desktopBackup';
import { desktopHost, isDesktop } from './desktopHost';
import { MoveToDesktop } from './moveToDesktop';

const Settings: React.FC<{ tab?: 'notifications' | 'backup' }> = ({ tab = 'notifications' }) => {
  return (
    <Tabs defaultActiveKey={tab}>
      <Tab eventKey="notifications" title={i18next.t('settings_notifications', { ns: 'mycontexts' })}>
        <NotificationsSettings />
      </Tab>
      <Tab eventKey="model" title={i18next.t('settings_model', { ns: 'mycontexts' })}>
        <ModelSettings/>
      </Tab>
      {desktopHost() && <Tab eventKey="backup" title={i18next.t('settings_backup', { ns: 'mycontexts' })} mountOnEnter unmountOnExit>
        <BackupSettings/>
      </Tab>}
      {!isDesktop() && <Tab eventKey="move" title={i18next.t('settings_move', { ns: 'mycontexts' })} mountOnEnter unmountOnExit>
        <MoveToDesktop/>
      </Tab>}
    </Tabs>
  )
};

export default Settings;