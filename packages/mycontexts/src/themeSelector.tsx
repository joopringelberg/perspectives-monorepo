import React, { useState } from 'react';
import { Alert, Form, Modal } from 'react-bootstrap';
import { i18next } from 'perspectives-react';
import { getCurrentTheme, selectTheme, type Theme } from './themeManagement';

interface ThemeSelectorProps {
  onClose: () => void;
  onThemeChanged: () => void;
}

export default function ThemeSelector({ onClose, onThemeChanged }: ThemeSelectorProps) {
  const [theme, setTheme] = useState(getCurrentTheme);
  const [saving, setSaving] = useState(false);
  const [error, setError] = useState<string>();

  async function changeTheme(choice: Theme) {
    setSaving(true);
    setError(undefined);
    try {
      await selectTheme(choice);
      setTheme(choice);
      onThemeChanged();
    } catch (error) {
      console.error('Could not change appearance theme', error);
      setError(String(error));
    } finally {
      setSaving(false);
    }
  }

  return (
    <Modal show onHide={onClose} aria-labelledby="theme-selector-title" centered>
      <Modal.Header closeButton closeLabel={i18next.t('genericClose', { ns: 'mycontexts' })}>
        <Modal.Title id="theme-selector-title">{i18next.t('theme_title', { ns: 'mycontexts' })}</Modal.Title>
      </Modal.Header>
      <Modal.Body>
        <Form>
          <fieldset disabled={saving} aria-busy={saving}>
            <legend className="fs-6">{i18next.t('theme_choice', { ns: 'mycontexts' })}</legend>
            {(['classic', 'business'] as const).map(choice => (
              <Form.Check
                key={choice}
                id={`theme-${choice}`}
                type="radio"
                name="appearance-theme"
                label={choice === 'classic' ? 'Classic' : 'Business'}
                checked={theme === choice}
                onChange={() => void changeTheme(choice)}
              />
            ))}
          </fieldset>
        </Form>
        {error ? <Alert variant="danger" className="mt-2">
          {i18next.t('theme_error', { ns: 'mycontexts' })} {error}
        </Alert> : null}
      </Modal.Body>
    </Modal>
  );
}
