export function markerResult(profile, existing) {
  if (existing === undefined) return "written";
  if (existing === profile) return "found";
  throw new Error(`Unexpected marker ${JSON.stringify(existing)}; possible profile collision. Not overwritten.`);
}
