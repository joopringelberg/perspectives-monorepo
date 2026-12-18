import { Perspective, PropertyType, Roleinstancewithprops } from "perspectives-proxy";
import { rankBetween, validateRank } from "perspectives-core/src/core/computedValues/fractionalIndex.js";

export function rankedInstances(perspective: Perspective, property: PropertyType): Roleinstancewithprops[]
{
  return Object.values(perspective.roleInstances).sort((a, b) => {
    const left = a.propertyValues[property]?.values[0];
    const right = b.propertyValues[property]?.values[0];
    if (left === undefined && right !== undefined) return 1;
    if (right === undefined && left !== undefined) return -1;
    if (left !== undefined && right !== undefined && left !== right) return left < right ? -1 : 1;
    return a.roleId < b.roleId ? -1 : a.roleId > b.roleId ? 1 : 0;
  });
}

export function rankForMove(instances: Roleinstancewithprops[], roleId: string, target: number, property: PropertyType): string
{
  if (!instances.some(role => role.roleId === roleId)) throw new Error("The moved row no longer exists.");
  const remaining = instances.filter(role => role.roleId !== roleId);
  if (!Number.isInteger(target) || target < 0 || target > remaining.length) throw new Error("Invalid insertion position.");
  const boundary = (role: Roleinstancewithprops | undefined): string | null => {
    if (role === undefined) return null;
    const values = role.propertyValues[property]?.values;
    if (values?.length !== 1) throw new Error("Wait until all neighbouring rows have an index.");
    validateRank(values[0]);
    return values[0];
  };
  return rankBetween(boundary(remaining[target - 1]), boundary(remaining[target]));
}
