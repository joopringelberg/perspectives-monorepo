import { get, set } from './keyValueStore';
import businessStyles from './styles/wwwgen-theme.css?inline';

export type Theme = 'classic' | 'business';

const storageKey = 'appearanceTheme';
let currentTheme: Theme = 'business';
let businessStyle: HTMLStyleElement | undefined;

function applyTheme(theme: Theme): void {
  if (!businessStyle) {
    businessStyle = document.createElement('style');
    businessStyle.id = 'business-theme';
    businessStyle.textContent = businessStyles;
    document.head.appendChild(businessStyle);
  }
  businessStyle.media = theme === 'business' ? 'all' : 'not all';
  currentTheme = theme;
}

export function getCurrentTheme(): Theme {
  return currentTheme;
}

export async function initializeThemes(): Promise<void> {
  const storedTheme: unknown = await get(storageKey);
  if (storedTheme !== undefined && storedTheme !== 'classic' && storedTheme !== 'business') {
    throw new Error(`Unknown appearance theme: ${String(storedTheme)}`);
  }
  applyTheme(storedTheme ?? 'business');
}

export async function selectTheme(theme: Theme): Promise<void> {
  await set(storageKey, theme);
  applyTheme(theme);
}
