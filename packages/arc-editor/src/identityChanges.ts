import type { LspDiagnostic, LspRange } from "./lspClient.ts";

export type IdentityChange = {
  kind: string;
  previous: string;
  current: string;
  identity: string;
  result: "unchanged" | "renamed" | "added" | "removed" | "ambiguous";
};

export type IdentityReport = {
  id: string;
  revision: string;
  source: string;
  baselineAvailable: boolean;
  changes: IdentityChange[];
};

const results = new Set(["unchanged", "renamed", "added", "removed", "ambiguous"]);

export function parseIdentityReport(text: string): IdentityReport {
  const value: unknown = JSON.parse(text);
  if (!value || typeof value !== "object") throw new Error("Invalid identity report");
  const report = value as Record<string, unknown>;
  if (typeof report.id !== "string" || !report.id || typeof report.revision !== "string" || !report.revision || typeof report.source !== "string" ||
      typeof report.baselineAvailable !== "boolean" || !Array.isArray(report.changes)) {
    throw new Error("Invalid identity report");
  }
  for (const entry of report.changes) {
    if (!entry || typeof entry !== "object" ||
        typeof entry.kind !== "string" || typeof entry.previous !== "string" ||
        typeof entry.current !== "string" || typeof entry.identity !== "string" ||
        typeof entry.result !== "string" || !results.has(entry.result)) {
      throw new Error("Invalid identity report entry");
    }
  }
  return value as IdentityReport;
}

export function isNewReport(report: IdentityReport | null, previousId: string | null, source: string): report is IdentityReport {
  return report !== null && report.id !== previousId && report.source === source;
}

export function parseSavePreflight(value: unknown): string[] {
  if (!value || typeof value !== "object" || !("errors" in value) ||
      !Array.isArray(value.errors) || !value.errors.every(error => typeof error === "string")) {
    throw new Error("Invalid save validation response");
  }
  return value.errors;
}

// Positioned compiler errors, if the server provided them.
export function preflightDiagnostics(value: unknown): LspDiagnostic[] {
  return value && typeof value === "object" && "diagnostics" in value && Array.isArray(value.diagnostics)
    ? value.diagnostics as LspDiagnostic[]
    : [];
}

export async function preflightSourceSave(
  request: () => Promise<unknown>,
  isCurrent: () => boolean,
  onDiagnostics: (diagnostics: LspDiagnostic[]) => void = () => {},
): Promise<void> {
  const response = await request();
  const errors = parseSavePreflight(response);
  onDiagnostics(preflightDiagnostics(response));
  if (errors.length) throw new Error(errors.join("\n"));
  if (!isCurrent()) throw new Error("The source or manifest changed during validation; retry the save.");
}

// The annotations in a source are confirmed once that exact source was compiled and stored.
export function annotationsConfirmed(report: IdentityReport | undefined, text: string): boolean {
  return report !== undefined && report.source === text;
}

// Each identity annotation together with the spaces that separate it from the declared name.
export function annotationRemovals(lines: string[], ranges: LspRange[]): LspRange[] {
  return ranges.map(range => {
    const line = lines[range.start.line] ?? "";
    let character = range.start.character;
    while (character > 0 && line[character - 1] === " ") character--;
    return { start: { line: range.start.line, character }, end: range.end };
  });
}
