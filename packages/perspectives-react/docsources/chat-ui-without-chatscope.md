# Replacing the chat UI kit

Investigation: 10 December 2026.

## Implementation status

The recommended local presentation is implemented in [`chatview.tsx`](../src/chatview.tsx), [`chatcomponent.tsx`](../src/chatcomponent.tsx) and [`chat.css`](../src/styles/chat.css). Chatscope packages and styles have been removed. The composer preserves the existing HTML-string payload contract; the separate, plain-text migration described below has not been made. Calendar-day separators now use the original timestamp and each chat has its own file-input ref.

Attachments are enabled when storage is available, independently of the microphone. Recording supports holding Space or Enter as well as the mouse button; releasing the key, losing focus, or leaving the button with the mouse stops recording.

Remaining limitations: microphone permission and stream lifecycle remain as before; touch recording is not supported; unsupported file types still have no message display; and text payloads can visibly contain HTML entities or tags. Message direction may remain incorrect if messages arrive before the current user's role. The component still requires a height-constrained parent. Production bundle savings and complete in-app media/mobile behavior have not been measured in this worktree.

Validation: React package tests, TypeScript checks and Rollup build pass, as do the MyContexts TypeScript check and Vite production build after building the runtime and worker prerequisites. A standalone browser preview exercised sending and scroll-follow behavior; it did not exercise a live PDR or media storage.

The discussion below records the original investigation and proposed migration; statements about the former Chatscope implementation describe the baseline, not the current code.

## Recommendation

Replace Chatscope's React components and stylesheet with a small, locally styled chat view. Keep the existing PDR, storage, avatar and recording code in `ChatComponent`; replace the presentation and its interaction behavior incrementally. Use existing React Bootstrap for the collapsible storage notice and existing icon dependencies rather than adding another chat framework.

For icons, the lowest-risk first step is the existing Font Awesome SVG stack: it already supplies the microphone and Chatscope uses it for the other controls. Import only the particular icons needed. Alternatively, the already-declared `@primer/octicons-react` provides `PaperAirplaneIcon` and `PaperclipIcon`, but version 19.15.2 does not provide a microphone icon; the microphone would still need Font Awesome or another explicitly supplied icon. MyContexts already loads Bootstrap Icons, including send, paperclip and microphone icons, but `perspectives-react` is a reusable library and cannot assume every host loads that font.

This removes a general-purpose chat dependency without adding a replacement UI framework. It does **not** make the chat free of dependencies: React Bootstrap, icons, DiceBear, storage and other application code remain. Actual transfer savings must be measured in the production app before deciding whether the work is worthwhile.

## Current contract

The implementation is in [`chatcomponent.tsx`](../src/chatcomponent.tsx). It is exported publicly and instantiated by both screen interpreters and MyContexts' [`Who`](../../mycontexts/src/who.tsx); its props and PDR message format must stay compatible. `Who` can render several chats at once, each in a half-viewport-height accordion body. Other consumers are not guaranteed to provide the same height or Bootstrap Icons font.

| Area | Behavior to account for |
| --- | --- |
| Container and header | Responsive column layout; a row/group of participant avatars, using retrieved images or DiceBear initials. |
| Messages | PDR property subscription; chronological order as received; sender-based incoming/outgoing alignment and `single`/`first`/`normal`/`last` grouping; participant avatars; text with time header; image and native audio controls. Messages of other MIME types currently have no rendered message branch. |
| Scrolling | The list needs a constrained height. Chatscope defaults to scrolling to the bottom on mount and staying at the bottom on updates only if already there; it also adjusts for resizing and preserves position in other cases. Images loading and accordion/viewport resizing need special attention. |
| Composer | Editable, expanding input with placeholder and send button; Enter sends, Shift+Enter inserts a newline; send disabled when empty, editor clears after send. The callback receives the editor's **innerHTML**, not its plain text. |
| Tools | Separate attachment button opens a hidden file input; mouse-down/up starts/stops audio recording. Both are currently disabled when `mediaRecorder` is unavailable, including the attachment button. The storage warning/limit panels are initially open and user-collapsible. |
| Persistence | Text messages are JSON `{payload, sender, sentTime}` in the message property; attachments also write a shared-file descriptor to the media property. Async retrieval resolves file descriptors to object URLs and adds MIME type for display; cached object URLs are revoked on unmount. |
| Locale | Message time is formatted with `toLocaleTimeString`; storage notices and recording tooltip use `i18next`. The composer placeholder is currently hard-coded English. |

`MessageInput`'s [2.1.1 implementation](https://unpkg.com/@chatscope/chat-ui-kit-react@2.1.1/dist/es/MessageInput/MessageInput.js) passes `innerHTML` as its first `onSend` argument. [`MessageTextContent`](https://unpkg.com/@chatscope/chat-ui-kit-react@2.1.1/dist/es/Message/MessageTextContent.js) renders the stored string as a React text child, **not** as HTML. Thus strings containing tags/entities, including markup created by multiline input or paste, can be stored and displayed literally. Do not silently interpret historical payloads as HTML, decode them, or send different text on existing peers under the guise of a visual refactor.

Only the components in the render tree matter: the import also lists unused voice/video/info/typing controls and `SendButton`, which is commented out in the toolbox. Chatscope's `MessageInput` internally renders its own send button. No call UI or typing service needs implementing.

## Footprint: what is known

* The lockfile resolves `@chatscope/chat-ui-kit-react` **2.1.1** and `@chatscope/chat-ui-kit-styles` **1.4.0**. The React package lists the styles package, Font Awesome, `classnames` and `prop-types` among its dependencies; several are also used independently here.
* The library Rollup configuration bundles Chatscope's JavaScript but marks the specific Chatscope CSS import external; the consuming app's build must resolve that CSS import. It separately externalizes React, React Bootstrap and Octicons. See [`rollup.config.js`](../rollup.config.js).
* The published default minified stylesheet is **42,776 bytes**; compressing those exact bytes with `gzip -n -9` yielded **6,224 bytes**. This is the entire stylesheet, not necessarily the final delivered asset. [Published file metadata](https://unpkg.com/@chatscope/chat-ui-kit-styles@1.4.0/dist/default/?meta).
* [Bundlephobia's package-wide estimate for 2.1.1](https://bundlephobia.com/api/size?package=%40chatscope%2Fchat-ui-kit-react%402.1.1) is **180,297 bytes minified / 40,952 bytes gzip** JavaScript. This is an all-exports synthetic bundle, not this application's attributable cost. It excludes the separate stylesheet and cannot simply be added to, or subtracted from, the app bundle. Tree shaking, shared dependencies, externalization and compression all change the result.
* At investigation time there were no installed workspace dependencies or built app artifacts from which to establish a current production baseline. The checked-in `bundle-analysis.html` is not evidence of the current build. No before/after savings or visual equivalence have been measured.

Measure compressed **production assets**, not installed package size, after implementation. Compare identical clean dependency installations, build settings and inputs: build the library and MyContexts at the baseline and candidate revisions; record emitted JS and CSS asset sizes, gzip/Brotli sizes, and the total assets actually requested on the same chat route with cold cache. Record shared versus chat-only chunks, loaded fonts, tool versions and any build differences. Compare both total app cost and incremental chat-route cost; inspect the network and bundle graph to confirm where the CSS and icons ended up. Avoid counting source maps or double-counting shared assets. Set a reduction target only after this baseline exists.

## Alternatives

| Approach | What it provides | Cost / limitation |
| --- | --- | --- |
| **Local markup + CSS, existing icons** (recommended) | Only the message layout and states actually used. Existing Font Awesome SVGs provide consistent send/attachment/mic icons. React Bootstrap can provide the storage accordion. | We own composer, scrolling, responsive styling and accessibility. `@fortawesome` is not automatically removable if the microphone continues to use it. |
| Local markup + Octicons | Existing externalized React icon dependency; paper airplane and paperclip exist and individual imports are supported. | No microphone in the pinned icon set; visual style differs and an extra source is needed for it. Verify the host's emitted bundle rather than assuming zero incremental cost. |
| Local markup + Bootstrap Icons | MyContexts already loads the font and has the appropriate icons; no new dependency **for that app**. | The library would acquire a host-font assumption, or need a declared dependency and delivery strategy. A full icon font is not equivalent to shipping three SVGs; other consumers may not have it. |
| Local markup + [Lucide React](https://lucide.dev/guide/react) | Individually importable, tree-shakable SVG icons, including appropriate chat controls. | New dependency and another visual language; icons do not supply chat styling or behavior. Its [package-wide estimate](https://bundlephobia.com/api/size?package=lucide-react) is not a per-icon cost and cannot establish a saving. Test a pinned version and actual build if considering it. |
| Keep Chatscope styles, replace only React | Can retain much of the existing appearance temporarily. | Still ships the full Chatscope CSS, couples local markup to its `cs-*` structure, and does not achieve removal of Chatscope. Not the target design. |
| Another full chat kit | Ready-made bubbles/composer. | No identified smaller drop-in that demonstrably preserves these PDR-specific behaviors; a framework swap may trade one large dependency for another. Do not adopt without a measured prototype and a feature/compatibility review. |

Octicons, Bootstrap Icons and Chatscope publish MIT-licensed packages. The [Font Awesome free-solid icon package](https://unpkg.com/@fortawesome/free-solid-svg-icons@6.7.2/package.json) declares `CC-BY-4.0 AND MIT`; check attribution, notices and licenses when changing dependencies. Do not copy upstream source or stylesheet into the project as an implementation shortcut.

## Proposed design

### Presentation

Keep the public component and data/storage methods. Within it, use small local view elements as warranted rather than recreating the whole Chatscope API:

1. A flex-column chat root and header, with participant `<img>` avatars and text alternatives. Render incoming and outgoing message rows with direction and grouping classes; use local CSS for bubble color, grouped corners, spacing, avatar placement, wrapping and timestamps. Apply `max-width: 100%` to media; retain native `<audio controls>` and image alt text.
2. A flexing `overflow-y: auto` message list with `min-height: 0` throughout the relevant flex chain. Require/document a constrained parent height, check both MyContexts' accordion and the model-defined screen layouts, and avoid horizontal overflow on narrow screens.
3. An editor and send control, followed by the attachment/recording toolbox. Use native buttons with localized accessible names, visible focus, and disabled states. Replace the global `__fileupload__` ID with an instance-local ref so multiple chats do not target the same input.
4. An initially expanded, collapsible React Bootstrap `Accordion` or native `details`/`summary` for each conditional storage notice. Keep the same conditions, translated content and independent toggle behavior; ensure the notice does not steal the message list's usable height.
5. Scope new rules under a unique chat root, not global `cs-*` selectors. Import the stylesheet through the library's existing PostCSS pipeline and verify both library and host builds deliver it. Check theme, contrast and focus visibility with MyContexts' Bootswatch themes and in another host that supplies the library's required Bootstrap styling.

The former local button and microphone components relied on `cs-button` classes; they were only used by chat and have been removed along with the Chatscope stylesheet.

### Behavior and compatibility

* **Composer parity first:** retain an editor that preserves the current `innerHTML` send contract, nonempty-button behavior, Enter/Shift+Enter, clear and focus behavior. Test paste, entities, multiline, emoji, IME composition and mobile input against 2.1.1. A controlled textarea sending plain text is simpler and preferable in a future product change, but is not wire/visual parity: decide how legacy strings display, how old peers display new multiline messages, and whether a versioned payload/migration is needed before adopting it. Never render stored markup with `dangerouslySetInnerHTML` as a compatibility fix.
* **Scrolling:** remember whether the user was near the bottom before an update; scroll to bottom initially and after new content only when following the bottom. Preserve the viewport while reading history, including when images load, the composer grows, or the container resizes. Handle an initially empty list followed by the asynchronous PDR response; disconnect observers/listeners on unmount. Compare against Chatscope on supported browsers, including mobile Safari.
* **PDR and media:** leave subscription lifetimes, role authority, JSON schema, shared-storage writes, file retrieval and object-URL cleanup unchanged. Preserve image and audio handling and storage warning/limit states; do not silently add support for arbitrary files in this refactor.
* **Recording and file input:** preserve current disabled conditions for parity, even though attachment availability is coupled to the microphone. The current mouse-only recording interaction, absence of clear keyboard/touch recording behavior, and microphone permission lifecycle merit a separately agreed accessibility/UX fix; a replacement must not claim those work without implementing and testing them.
* **Accessibility:** label the composer, send, attach and record controls independently of tooltips, provide meaningful avatar/image alternatives, keyboard-operable notice toggles and a sensible message list reading order. If announcing new messages, do so without repeatedly announcing the entire history or moving focus. Localize new labels using the existing `preact` resources.

Known pre-existing issues should be recorded rather than hidden by the redesign: `augmentMessages` converts timestamps to time-only strings before `buildMessageList` attempts to parse them for date separators, and compares day-of-month only; separators may therefore not work correctly. Also, the fixed file-input ID collides across instances. Fixing instance-local targeting is tightly coupled to replacing the attachment control; any change to date grouping, recording UX, or attachment gating should be explicitly scoped and tested rather than presented as visual parity.

## Migration and acceptance

1. Capture current screenshots and interaction fixtures for a single chat and two simultaneous chats, including incoming/outgoing consecutive messages, participants, images, audio and storage notices. Record the current production bundle baseline above. Inspect actual old payloads such as `hello`, `&lt;`, `<div>`, line breaks and emoji, without collecting private user messages.
2. Introduce the local layout and CSS while retaining the existing data pipeline and public props. Implement equivalent composer and scroll behavior; replace Chatscope controls and the `cs-*` microphone styling. Use the existing icon stack first.
3. Remove both Chatscope packages only after searching the workspace for remaining imports, including [`src/chat.js`](../src/chat.js), [`src/types/css.d.ts`](../src/types/css.d.ts), both Rollup external lists, and the package manifest/template. Check the template's actual role before changing it. Regenerate the pnpm lockfile with the workspace package manager. Remove Font Awesome or other shared dependencies only if a workspace-wide usage and dependency audit proves they are no longer required.
4. Add focused tests for the changed presentation and behavior: payload passed to `handleSend` for markup/multiline and empty input; Enter, Shift+Enter and IME; incoming/outgoing grouping, text/image/audio; sticky versus scrolled-up updates and async media resize; independently targeted file inputs; and initially open, keyboard-toggleable warning/limit notices. Mock PDR/storage at the boundary, asserting unchanged write shapes and cleanup. The current [`test`](../test/) suite uses `node --test` and has no chat-specific tests; determine whether its existing setup can exercise DOM interactions or add the minimum appropriate test harness explicitly.
5. Run the package's targeted tests, TypeScript/Rollup build and the consuming MyContexts build. Manually check keyboard, screen reader, mobile/touch, themes, multiple instances and scrolling in the real app. Compare screenshots and perform the before/after asset measurement. The replacement is acceptable only if the agreed parity cases pass, both builds deliver their CSS/icons, existing message data remains readable, and the measured footprint justifies the maintenance cost.

## Sources

* [Chatscope React package 2.1.1 metadata](https://unpkg.com/@chatscope/chat-ui-kit-react@2.1.1/package.json), [message implementation](https://unpkg.com/@chatscope/chat-ui-kit-react@2.1.1/dist/es/Message/Message.js), [message list implementation and defaults](https://unpkg.com/@chatscope/chat-ui-kit-react@2.1.1/dist/es/MessageList/MessageList.js), and [expansion panel](https://unpkg.com/@chatscope/chat-ui-kit-react@2.1.1/dist/es/ExpansionPanel/ExpansionPanel.js).
* [Octicons 19.15.2 package metadata](https://unpkg.com/@primer/octicons-react@19.15.2/package.json) and [icon declarations](https://unpkg.com/@primer/octicons-react@19.15.2/dist/icons.d.ts); [Bootstrap Icons](https://icons.getbootstrap.com/) and [package metadata](https://unpkg.com/bootstrap-icons@1.13.1/package.json); [React Bootstrap accordion](https://react-bootstrap.github.io/docs/components/accordion/).
