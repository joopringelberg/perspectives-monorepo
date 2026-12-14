import assert from "node:assert/strict";
import { test } from "node:test";

globalThis.self ??= globalThis;
const { fromAff } = await import("../output/Control.Promise/index.js");
const { domain } = await import("../output/Perspectives.Parsing.Arc/index.js");
const { runIndentParserWithIdentityAnnotations } = await import("../output/Perspectives.Parsing.Arc.IndentParser/index.js");
const { runPhaseTwo_$prime: runPhaseTwo } = await import("../output/Perspectives.Parsing.Arc.PhaseTwoDefs/index.js");
const { traverseDomain } = await import("../output/Perspectives.Parsing.Arc.PhaseTwo/index.js");
const { defaultDomeinFileRecord } = await import("../output/Perspectives.DomeinFile/index.js");
const { annotatedDeclarations } = await import("../output/Perspectives.TypePersistence.LoadArc/index.js");
const { PreviouslyNamed, NewIdentity } = await import("../output/Perspectives.Parsing.Arc.AST/index.js");
const { Nil } = await import("../output/Data.List.Types/index.js");
const E = await import("../output/Data.Either/index.js");

const run = aff => fromAff(aff)();
const M = "model://example.org#Annotated";

const source = `domain model://example.org#Annotated@1.0
  case Ruimte <previously: Kamer>
    user Groepswerker <previously: Regisseur> (relational)
      property Naam <<new>> (String)
      view Kaart <previously: Card> (Naam)
    user Begeleiders <previously: Volgers> = filter Groepswerker with exists Naam
    thing Notitie <<new>>
`;

const parse = async text => {
  const result = await run(runIndentParserWithIdentityAnnotations(text)(domain));
  return { parsed: result.value0, annotations: result.value1 };
};

test("identity annotations are parsed after declared names, including calculated roles", async () => {
  const { parsed, annotations } = await parse(source);
  assert.ok(E.isRight(parsed), E.isLeft(parsed) ? String(parsed.value0.value0) : "");
  assert.deepEqual(
    annotations.map(a => [a.name, a.annotation instanceof PreviouslyNamed ? a.annotation.value0 : "<<new>>", a.start.line]),
    [["Ruimte", "Kamer", 2], ["Groepswerker", "Regisseur", 3], ["Naam", "<<new>>", 4], ["Kaart", "Card", 5], ["Begeleiders", "Volgers", 6], ["Notitie", "<<new>>", 7]],
  );
  const groepswerker = annotations[1];
  assert.equal(source.split("\n")[2].slice(groepswerker.start.column - 1, groepswerker.end.column - 1), "<previously: Regisseur>");
  assert.ok(annotations[5].annotation instanceof NewIdentity);

  const context = { ...parsed.value0, id: M };
  const phaseTwo = await run(runPhaseTwo(traverseDomain(context))(defaultDomeinFileRecord)({})({})(Nil.value));
  const dfr = phaseTwo.value0.value0;
  assert.ok(dfr.calculatedRoles[`${M}$Ruimte$Begeleiders`], "the annotated calculated role remains calculated");
  const attached = annotatedDeclarations(dfr)(annotations);
  assert.ok(E.isRight(attached), E.isLeft(attached) ? JSON.stringify(attached.value0) : "");
  assert.deepEqual(attached.value0.map(a => [a.category, a.fqn]), [
    ["context", `${M}$Ruimte`],
    ["role", `${M}$Ruimte$Groepswerker`],
    ["property", `${M}$Ruimte$Groepswerker$Naam`],
    ["view", `${M}$Ruimte$Groepswerker$Kaart`],
    ["role", `${M}$Ruimte$Begeleiders`],
    ["role", `${M}$Ruimte$Notitie`],
  ]);
});

test("a malformed identity annotation is a parse error", async () => {
  const { parsed } = await parse(`domain model://example.org#Annotated@1.0
  case Ruimte
    user Groepswerker <previosly: Regisseur>
`);
  assert.ok(E.isLeft(parsed));
  assert.match(parsed.value0.value0, /identity annotation|previously/);
});
