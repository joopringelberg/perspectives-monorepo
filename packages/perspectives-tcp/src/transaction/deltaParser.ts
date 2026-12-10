// BEGIN LICENSE
// Perspectives Distributed Runtime
// SPDX-FileCopyrightText: 2024 Joop Ringelberg (joopringelberg@gmail.com)
// SPDX-License-Identifier: GPL-3.0-or-later
// END LICENSE

import {
  Delta,
  DeltaKind,
  TaggedDelta,
  ContextDelta,
  RoleBindingDelta,
  RolePropertyDelta,
  UniverseContextDelta,
  UniverseRoleDelta,
} from '../types';
import { logger } from '../logger';

// ---------------------------------------------------------------------------
// Type guards
// ---------------------------------------------------------------------------

type AnyRecord = Record<string, unknown>;

const deltaKinds: DeltaKind[] = [
  'RolePropertyDelta',
  'RoleBindingDelta',
  'ContextDelta',
  'UniverseRoleDelta',
  'UniverseContextDelta',
];

function isRecord(value: unknown): value is AnyRecord {
  return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function nonEmptyString(value: unknown): value is string {
  return typeof value === 'string' && value.length > 0;
}

function requiredNullableString(value: unknown): boolean {
  return value === null || typeof value === 'string';
}

function stringArray(value: unknown): value is string[] {
  return Array.isArray(value) && value.every((item) => typeof item === 'string');
}

function validSignedDeltaShape(value: unknown): boolean {
  return (
    isRecord(value) &&
    nonEmptyString(value['author']) &&
    typeof value['encryptedDelta'] === 'string' &&
    requiredNullableString(value['signature'])
  );
}

function validActor(actor: unknown): boolean {
  if (typeof actor !== 'string') return false;
  try {
    const parts: unknown = JSON.parse(actor);
    return (
      Array.isArray(parts) &&
      parts.length === 2 &&
      parts.every((part) => typeof part === 'string' && part.length > 0)
    );
  } catch {
    return false;
  }
}

function causalActorIdentity(actor: string): string | null {
  try {
    const parts: unknown = JSON.parse(actor);
    return Array.isArray(parts) && typeof parts[0] === 'string' ? parts[0] : null;
  } catch {
    return null;
  }
}

function validClock(value: unknown): value is Array<{ actor: string; counter: number }> {
  if (!Array.isArray(value)) return false;
  const actors = new Set<string>();
  return value.every((dot: unknown) => {
    if (
      !isRecord(dot) ||
      !validActor(dot['actor']) ||
      !Number.isInteger(dot['counter']) ||
      (dot['counter'] as number) < 1 ||
      actors.has(dot['actor'] as string)
    ) {
      return false;
    }
    actors.add(dot['actor'] as string);
    return true;
  });
}

function deltaShapeError(obj: AnyRecord): string | null {
  switch (obj['deltaFamily']) {
    case 'UniverseContextDelta':
      return nonEmptyString(obj['id']) &&
        nonEmptyString(obj['contextType']) &&
        obj['deltaType'] === 'ConstructEmptyContext'
        ? null
        : 'invalid UniverseContextDelta fields or operation';
    case 'UniverseRoleDelta':
      if (
        !nonEmptyString(obj['id']) ||
        !nonEmptyString(obj['contextType']) ||
        !nonEmptyString(obj['roleType']) ||
        !nonEmptyString(obj['roleInstance']) ||
        !requiredNullableString(obj['authorizedRole']) ||
        ![
          'ConstructEmptyRole',
          'ConstructExternalRole',
          'RemoveRoleInstance',
          'RemoveUnboundExternalRoleInstance',
          'RemoveExternalRoleInstance',
          'RetractRoleInstance',
        ].includes(obj['deltaType'] as string)
      ) {
        return 'invalid UniverseRoleDelta fields or operation';
      }
      if (
        [
          'ConstructExternalRole',
          'RemoveUnboundExternalRoleInstance',
          'RemoveExternalRoleInstance',
          'RetractRoleInstance',
        ].includes(obj['deltaType'] as string) &&
        !nonEmptyString(obj['authorizedRole'])
      ) {
        return 'UniverseRoleDelta operation requires authorizedRole';
      }
      return null;
    case 'ContextDelta':
      if (
        !nonEmptyString(obj['contextInstance']) ||
        !nonEmptyString(obj['contextType']) ||
        !nonEmptyString(obj['roleType']) ||
        !nonEmptyString(obj['roleInstance']) ||
        !requiredNullableString(obj['destinationContext']) ||
        !requiredNullableString(obj['destinationContextType'])
      ) {
        return 'invalid ContextDelta fields';
      }
      if (
        ![
          'AddRoleInstancesToContext',
          'AddExternalRole',
          'MoveRoleInstancesToAnotherContext',
        ].includes(obj['deltaType'] as string)
      ) {
        return 'unsupported ContextDelta operation';
      }
      if (
        obj['deltaType'] === 'MoveRoleInstancesToAnotherContext' &&
        (!nonEmptyString(obj['destinationContext']) ||
          !nonEmptyString(obj['destinationContextType']))
      ) {
        return 'MoveRoleInstancesToAnotherContext requires a destination context';
      }
      return null;
    case 'RoleBindingDelta':
      if (
        !nonEmptyString(obj['filled']) ||
        !nonEmptyString(obj['filledType']) ||
        !requiredNullableString(obj['filler']) ||
        !requiredNullableString(obj['fillerType']) ||
        !requiredNullableString(obj['oldFiller']) ||
        !requiredNullableString(obj['oldFillerType'])
      ) {
        return 'invalid RoleBindingDelta fields';
      }
      if (
        !['SetFirstBinding', 'RemoveBinding', 'ReplaceBinding'].includes(
          obj['deltaType'] as string,
        )
      ) {
        return 'unsupported RoleBindingDelta operation';
      }
      if (
        obj['deltaType'] !== 'RemoveBinding' &&
        (!nonEmptyString(obj['filler']) || !nonEmptyString(obj['fillerType']))
      ) {
        return 'binding operation requires a filler and filler type';
      }
      if (
        obj['deltaType'] === 'ReplaceBinding' &&
        (!nonEmptyString(obj['oldFiller']) ||
          !nonEmptyString(obj['oldFillerType']))
      ) {
        return 'ReplaceBinding requires the previous filler and filler type';
      }
      return null;
    case 'RolePropertyDelta':
      if (
        !nonEmptyString(obj['id']) ||
        !nonEmptyString(obj['roleType']) ||
        !nonEmptyString(obj['property']) ||
        !stringArray(obj['values'])
      ) {
        return 'invalid RolePropertyDelta fields';
      }
      if (
        ![
          'AddProperty',
          'RemoveProperty',
          'DeleteProperty',
          'SetProperty',
          'UploadFile',
        ].includes(obj['deltaType'] as string)
      ) {
        return 'unsupported RolePropertyDelta operation';
      }
      if (obj['provenance'] !== null && obj['provenance'] !== undefined) {
        const provenance = obj['provenance'];
        if (
          !isRecord(provenance) ||
          !nonEmptyString(provenance['subjectInstance']) ||
          !nonEmptyString(provenance['subjectInstanceType']) ||
          !nonEmptyString(provenance['evaluationContext']) ||
          !nonEmptyString(provenance['evaluationContextType']) ||
          !nonEmptyString(provenance['objectInstance']) ||
          !nonEmptyString(provenance['objectInstanceType'])
        ) {
          return 'invalid property provenance shape';
        }
      }
      if (obj['historyCheckpoint'] !== undefined) {
        const checkpoint = obj['historyCheckpoint'];
        if (
          !isRecord(checkpoint) ||
          !stringArray(checkpoint['beforeValues']) ||
          !validSignedDeltaShape(checkpoint['winner']) ||
          !(
            checkpoint['causalContext'] === null ||
            validClock(checkpoint['causalContext'])
          )
        ) {
          return 'invalid property checkpoint shape';
        }
      }
      return null;
    default:
      return `unknown delta family "${String(obj['deltaFamily'])}"`;
  }
}

function modernDeltaError(
  obj: AnyRecord,
  expectedUniverseEpoch: string,
  expectedCausalEpoch: string,
  declaredAuthor: string,
): string | null {
  const format = obj['deltaFormatVersion'];
  const family = obj['deltaFamily'];
  const readerVersion = obj['minReaderVersion'];
  const isCheckpoint = format === 3 && isRecord(obj['historyCheckpoint']);

  if (!Number.isInteger(format) || (format !== 3 && (format as number) < 5)) {
    return `unsupported delta format "${String(format)}"`;
  }
  if (!deltaKinds.includes(family as DeltaKind)) {
    return `unknown delta family "${String(family)}"`;
  }
  if (format === 3 && (!isCheckpoint || family !== 'RolePropertyDelta' || obj['deltaType'] !== 'SetProperty')) {
    return 'format 3 is only supported for property checkpoints';
  }
  if (format !== 3 && obj['historyCheckpoint'] !== undefined) {
    return 'property checkpoint marker requires format 3';
  }
  if (readerVersion !== undefined && !Number.isInteger(readerVersion)) {
    return 'invalid minReaderVersion';
  }
  if (format !== 3 && readerVersion === undefined) {
    return 'missing or invalid minReaderVersion';
  }
  const requiredReader = Number.isInteger(readerVersion)
    ? (readerVersion as number)
    : (format as number);
  if (requiredReader < 1 || requiredReader > 5) {
    return `unsupported minimum reader version "${String(readerVersion)}"`;
  }
  if (typeof obj['universeEpoch'] !== 'string' || obj['universeEpoch'] !== expectedUniverseEpoch) {
    return 'delta belongs to another or unspecified universe epoch';
  }
  if (
    typeof obj['subject'] !== 'string' ||
    (obj['subjectKind'] !== 'ENR' && obj['subjectKind'] !== 'CR') ||
    typeof obj['resourceKey'] !== 'string' ||
    !Number.isInteger(obj['resourceVersion']) ||
    (obj['resourceVersion'] as number) < 0
  ) {
    return 'missing or invalid versioned delta metadata';
  }
  const shapeError = deltaShapeError(obj);
  if (shapeError) return shapeError;
  if (family !== 'UniverseContextDelta') {
    const causal = obj['causal'];
    if (
      !isRecord(causal) ||
      causal['epoch'] !== expectedCausalEpoch ||
      !isRecord(causal['dot']) ||
      !validActor(causal['dot']['actor']) ||
      !Number.isInteger(causal['dot']['counter']) ||
      !validClock(causal['context'])
    ) {
      return 'missing or invalid causal metadata';
    }
    const dot = causal['dot'];
    const context = causal['context'];
    if (
      (dot['counter'] as number) < 1 ||
      context.some(
        (known) =>
          known.actor === dot['actor'] &&
          known.counter >= (dot['counter'] as number),
      )
    ) {
      return 'invalid causal counter';
    }
    const authorIdentity = declaredAuthor.slice(declaredAuthor.indexOf('#') + 1);
    if (!isCheckpoint && causalActorIdentity(dot['actor'] as string) !== authorIdentity) {
      return 'causal actor does not match the declared delta author';
    }
    if (isCheckpoint && isRecord(obj['historyCheckpoint'])) {
      const causalContext = obj['historyCheckpoint']['causalContext'];
      if (causalContext !== null && causalContext !== undefined && !validClock(causalContext)) {
        return 'invalid property checkpoint causal context';
      }
    }
  }
  return null;
}

function stripTypeRevision(reference: string): string {
  const separator = reference.lastIndexOf('@');
  return separator < 0 ? reference : reference.slice(0, separator);
}

function normalizeTypeReferences(delta: Delta): void {
  delta.subject = stripTypeRevision(delta.subject);
  if ('roleType' in delta) delta.roleType = stripTypeRevision(delta.roleType);
  if ('contextType' in delta) delta.contextType = stripTypeRevision(delta.contextType);
  if ('property' in delta) delta.property = stripTypeRevision(delta.property);
  if ('filledType' in delta) delta.filledType = stripTypeRevision(delta.filledType);
  if ('fillerType' in delta && delta.fillerType) {
    delta.fillerType = stripTypeRevision(delta.fillerType);
  }
  if ('oldFillerType' in delta && delta.oldFillerType) {
    delta.oldFillerType = stripTypeRevision(delta.oldFillerType);
  }
  if ('destinationContextType' in delta && delta.destinationContextType) {
    delta.destinationContextType = stripTypeRevision(delta.destinationContextType);
  }
  if ('authorizedRole' in delta && delta.authorizedRole) {
    delta.authorizedRole = stripTypeRevision(delta.authorizedRole);
  }
  if ('provenance' in delta && delta.provenance) {
    delta.provenance.subjectInstanceType = stripTypeRevision(delta.provenance.subjectInstanceType);
    delta.provenance.evaluationContextType = stripTypeRevision(delta.provenance.evaluationContextType);
    delta.provenance.objectInstanceType = stripTypeRevision(delta.provenance.objectInstanceType);
  }
}

/**
 * Check whether a parsed JSON object looks like a RolePropertyDelta.
 * Discriminating field: `property` (unique to RolePropertyDelta).
 */
function isRolePropertyDelta(obj: AnyRecord): obj is AnyRecord & RolePropertyDelta {
  return typeof obj['property'] === 'string' && Array.isArray(obj['values']);
}

/**
 * Check whether a parsed JSON object looks like a RoleBindingDelta.
 * Discriminating field: `filled` (unique to RoleBindingDelta).
 */
function isRoleBindingDelta(obj: AnyRecord): obj is AnyRecord & RoleBindingDelta {
  return typeof obj['filled'] === 'string' && typeof obj['filledType'] === 'string';
}

/**
 * Check whether a parsed JSON object looks like a ContextDelta.
 * Discriminating field: `contextInstance` (unique to ContextDelta).
 */
function isContextDelta(obj: AnyRecord): obj is AnyRecord & ContextDelta {
  return typeof obj['contextInstance'] === 'string';
}

/**
 * Check whether a parsed JSON object looks like a UniverseRoleDelta.
 * Discriminating field: `roleInstance` present but `contextInstance` absent.
 */
function isUniverseRoleDelta(obj: AnyRecord): obj is AnyRecord & UniverseRoleDelta {
  return typeof obj['roleInstance'] === 'string' && typeof obj['contextInstance'] === 'undefined';
}

/**
 * Check whether a parsed JSON object looks like a UniverseContextDelta.
 * This is the catch-all: id + contextType, no roleInstance.
 */
function isUniverseContextDelta(obj: AnyRecord): obj is AnyRecord & UniverseContextDelta {
  return typeof obj['id'] === 'string' && typeof obj['contextType'] === 'string';
}

// ---------------------------------------------------------------------------
// Parser
// ---------------------------------------------------------------------------

/**
 * Parse the `encryptedDelta` JSON string from a SignedDelta into a typed Delta.
 *
 * Despite the name `encryptedDelta`, the field contains the plain JSON
 * representation of one of the five Perspectives delta types (the ECDSA
 * signature is stored separately in `SignedDelta.signature`).
 *
 * The disambiguation order mirrors the PDR's `executeDelta` function in
 * Perspectives.Sync.HandleTransaction:
 *   1. RolePropertyDelta  (has `property`)
 *   2. RoleBindingDelta   (has `filled`)
 *   3. ContextDelta       (has `contextInstance`)
 *   4. UniverseRoleDelta  (has `roleInstance`)
 *   5. UniverseContextDelta (catch-all)
 *
 * Returns null when the string is malformed, from another universe, requires
 * a newer reader, or does not match its declared delta family.
 */
export function parseDelta(
  encryptedDelta: string,
  expectedUniverseEpoch: string,
  expectedCausalEpoch: string,
  declaredAuthor: string,
): TaggedDelta | null {
  let obj: Record<string, unknown>;

  try {
    obj = JSON.parse(encryptedDelta) as Record<string, unknown>;
  } catch (err) {
    logger.debug(`parseDelta: failed to JSON-parse delta (length=${encryptedDelta.length}, error=${(err as Error).message})`);
    return null;
  }

  if (!isRecord(obj)) {
    logger.debug(`parseDelta: parsed value is not an object`);
    return null;
  }
  const protocolError = modernDeltaError(
    obj,
    expectedUniverseEpoch,
    expectedCausalEpoch,
    declaredAuthor,
  );
  if (protocolError) {
    logger.warn(`parseDelta: ${protocolError}`);
    return null;
  }

  let kind: DeltaKind;
  let delta: Delta;

  if (isRolePropertyDelta(obj)) {
    kind = 'RolePropertyDelta';
    delta = obj;
    logger.debug(`parseDelta: classified as RolePropertyDelta (property="${obj['property']}", roleType="${obj['roleType']}", values=${JSON.stringify(obj['values'])})`);
  } else if (isRoleBindingDelta(obj)) {
    kind = 'RoleBindingDelta';
    delta = obj;
    logger.debug(`parseDelta: classified as RoleBindingDelta (filled="${obj['filled']}", filledType="${obj['filledType']}")`);
  } else if (isContextDelta(obj)) {
    kind = 'ContextDelta';
    delta = obj;
    logger.debug(`parseDelta: classified as ContextDelta (contextInstance="${obj['contextInstance']}", roleType="${obj['roleType']}")`);
  } else if (isUniverseRoleDelta(obj)) {
    kind = 'UniverseRoleDelta';
    delta = obj;
    logger.debug(`parseDelta: classified as UniverseRoleDelta (roleInstance="${obj['roleInstance']}", roleType="${obj['roleType']}")`);
  } else if (isUniverseContextDelta(obj)) {
    kind = 'UniverseContextDelta';
    delta = obj;
    logger.debug(`parseDelta: classified as UniverseContextDelta (id="${obj['id']}", contextType="${obj['contextType']}")`);
  } else {
    logger.debug(
      `parseDelta: delta did not match any known type – keys present: ${Object.keys(obj).join(', ')}`,
    );
    return null;
  }

  if (obj['deltaFamily'] !== kind) {
    logger.warn(
      `parseDelta: declared family "${String(obj['deltaFamily'])}" does not match parsed family "${kind}"`,
    );
    return null;
  }
  normalizeTypeReferences(delta);

  return { kind, delta };
}
