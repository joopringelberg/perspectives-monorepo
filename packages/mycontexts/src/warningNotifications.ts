import type { Warning } from 'perspectives-proxy';

const provenanceWarningCodes = [
  'PropertyProvenanceUnverifiable',
  'PropertyProvenanceBindingUnverifiable',
  'PropertyProvenanceInstallationContext',
  'PropertyProvenanceIndexedContext',
  'CalculatedRoleAuthorityUnverifiable',
];

export function summarizeProvenanceWarnings(warnings: readonly Warning[], summary: string): Warning[] {
  const notifications: Warning[] = [];
  let provenanceReported = false;
  for (const warning of warnings) {
    // The warning channel carries rendered messages, with the warning code as a prefix.
    const provenance = !warning.externalRoleId &&
      provenanceWarningCodes.some(code => warning.message.startsWith(`(${code})`));
    if (!provenance) {
      notifications.push(warning);
    } else if (!provenanceReported) {
      notifications.push({ message: summary, error: '' });
      provenanceReported = true;
    }
  }
  return notifications;
}
