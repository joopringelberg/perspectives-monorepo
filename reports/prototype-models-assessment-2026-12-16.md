# Prototype models: structural mapping and styling assessment

## Summary

The prototypes and MyContexts share the same high-level Who–What–Where mental model and, on desktop, the same three-pane arrangement. The initial MyContexts proportions are already 25:50:25 (1:2:1), matching the prototypes. They are not, however, structurally interchangeable: MyContexts owns the application shell and gives each lane specific runtime behavior, while an ARC screen definition describes model-driven content rendered inside that shell (or a classic tab/row/column layout).

The style guide's compact, neutral, green-tinted visual language can mostly be expressed through Bootstrap theme variables and targeted CSS. Exact layout behavior, content hierarchy, and interactions are not just styling.

## Evidence and scope

The prototype folders are under `packages/perspectives-core/src/model/modellen van Cor/`. Two standalone HTML prototypes are present:

| Model | HTML prototype | ARC screen shape |
|---|---|---|
| Equans | `Equans/Equans.prototype.html` | No `screen` declaration in `Equans/Equans.arc`. |
| Kunstroute | Not present in the committed folder | ARC declares Who–What–Where screens, e.g. `Kunstroute/Kunstroute.arc` lines 56–63. The folder also contains a serialized YAML model. |
| Stadskamer | `Stadskamer/Stadskamer.prototype.html` | `Stadskamer.arc` and `StadskamerMetScreens.arc` use classic tab/row/table/form screens, not Who–What–Where declarations. |

Consequently, the visual comparison is based on Equans and Stadskamer; Kunstroute can only be assessed from its ARC screen declarations.

## Structural alignment

### What already aligns

Both standalone prototypes have a header, breadcrumb navigation, and three desktop sections labelled Wie/Who, Wat/What, and Waar/Where. Equans uses a 1:2:1 CSS grid; Stadskamer uses the same relative grid proportions. Both switch to one visible section at a time behind Who/What/Where tabs on narrow screens.

MyContexts' WWW desktop shell also starts at 25:50:25 and provides three side-by-side columns. Its mobile layout switches to Who/What/Where tabs. The desktop columns are resizable, however, and the MyContexts mobile breakpoint is 768px; the prototypes use a 700px breakpoint and their own tab behavior. See `packages/mycontexts/src/www.tsx` and `packages/mycontexts/src/styles/www.css`.

### What the names mean at runtime

In MyContexts the three lanes are not generic containers:

* **Who** presents user roles and people in the context, with chat and role-specific table/form content.
* **What** presents the current context's model-defined content. Its layout may be the standard model-driven table/form arrangement or a free-form screen.
* **Where** includes context navigation features such as wider, pinned, and recent contexts, a navigation graph, and any model-defined context-role content.

The prototypes can place similar concepts in corresponding panes, but their pane contents are custom-built. For example, a prototype's context-tree pane is not automatically equivalent to the MyContexts Where pane's graph, recent/pinned navigation, and live context navigation.

### What ARC-generated screens would look like

The ARC reference describes two distinct screen shapes (`packages/perspectives-reference/screens.adoc`):

1. A **Who–What–Where screen** declares the three named sections. This is the closest mapping to the prototypes. Kunstroute uses this shape: its root screen has a form and event table in What, and event navigation in Where, while Who is empty. The ARC declaration supplies content and role-specific widgets; MyContexts supplies the surrounding WWW shell and runtime behavior.
2. A **classic/free-form screen** declares tabs, rows, and columns. Stadskamer's ARC screens use this shape: generally a single named tab containing vertically stacked rows of tables and forms. That produces a tabbed/grid-like content layout, not the prototype's full three-pane application layout.

For either screen shape, ARC does not describe the prototypes' entire standalone page. It describes the screen content that the Perspectives runtime interprets. Tables and forms are generated from live perspectives, permissions, role instances, and screen configuration; they are not fixed HTML lists. In MyContexts, free-form content is rendered by `FreeFormScreen` and its React-Bootstrap tab/row/column elements, while the WWW shell remains responsible for the three lanes.

This makes the model/prototype pairs uneven: Equans demonstrates a three-pane GUI despite having no ARC screen declaration; Stadskamer's ARC declares classic screens despite its prototype showing a WWW-like shell; Kunstroute's ARC is the most direct structural match, but its HTML prototype is absent from the checked-in files.

## Style features that can be reproduced

The style guide assets (`style guide/WWWGen-StyleGuide.html`, `WWWGen.css`, and `WWWGen.tokens.json`) define a compact style system. Its stated direction is calm and information-dense: muted greens, neutral backgrounds, consistent controls, and minimal decorative spacing. Most of the following are feasible as CSS/theme work:

| Feature | Example from the guide/prototypes | Likely styling lever |
|---|---|---|
| Palette and semantic colors | Guide: title `#293A2F`, primary `#58715E`, accent `#718775`, pale green `#CFD8CE`, off-white page `#F5F6F4`, white surfaces, muted text, and distinct success/warning/error colors. Equans also uses green; Stadskamer uses blue, so the prototypes do not share one exact palette. | Bootstrap color/custom-property overrides, with component-specific CSS for semantic states. |
| Compact typography | Guide tokens: 13px body, 12px form, 11px small text, 16px title; prototype values are similarly compact. | Bootstrap typography variables or targeted font-size/line-height rules. |
| Dense spacing and restrained surfaces | 8px gap/padding, 6px row gap, 4px table-cell padding, 5px radius, thin borders, white cards on a pale page. | CSS variables and rules for Bootstrap containers, cards, tables, accordions, and form controls. |
| Controls and states | Primary/secondary/destructive buttons, subdued hover, visible focus, disabled controls, compact desktop fields. | Bootstrap button/form variables and targeted `:hover`, `:focus-visible`, and disabled-state rules. |
| WWW pane presentation | Subtle panel headings, bordered surfaces, selected/active role treatments, and restrained dividers. | Rules targeting the existing WWW column, accordion, table, and navigation classes. |
| Small-screen treatment | The guide and prototypes enlarge interaction targets to 44px on mobile. | Responsive CSS can tune existing controls; matching the prototype's exact breakpoint or tab behavior would also involve layout behavior, not just theme colors. |

The style guide itself describes some component details and exact values as proposals. It also explicitly says the green sequence is for context types, not for coloring the three WWW columns. The Stadskamer prototype's blue accent is further evidence that the palette should be treated as a selectable visual direction rather than a universal mapping.

MyContexts currently imports the Bootswatch **Spacelab** theme in `packages/mycontexts/src/App.tsx`; its WWW stylesheet already uses Bootstrap variables such as `--bs-primary` and has dedicated rules for column dividers and content surfaces. This gives a practical base for reproducing the palette and component feel. The `themeManagement.ts` file is present, but no application call to initialize it was found, so it should not be assumed that runtime theme switching is currently active.

CSS/theming can change visual treatment, but cannot by itself turn MyContexts' model-driven Who/What/Where behavior into the prototypes' custom DOM, replace the runtime navigation graph with a bespoke tree, or guarantee an exact responsive interaction. Those would be structural/component changes, outside a stylesheet-only treatment.

## Conclusion

The prototypes are useful visual references for a dense, three-pane WWW experience. Their desktop proportions and mobile section tabs are already close to MyContexts' standard. An ARC Who–What–Where screen can map naturally to those lanes, but its content remains permission-aware and runtime-generated; a classic ARC screen instead yields its declared tab/row/column arrangement and does not create the prototype's whole WWW shell. The style guide's palette, typography, spacing, borders, and control states are feasible to reproduce through a custom Bootstrap theme and targeted CSS, while the prototypes' exact layouts and interactions should be regarded as separate structural behavior.
