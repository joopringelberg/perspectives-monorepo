// BEGIN LICENSE
// Perspectives Distributed Runtime
// Copyright (C) 2019 Joop Ringelberg (joopringelberg@perspect.it), Cor Baars
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or
// (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program.  If not, see <https://www.gnu.org/licenses/>.
//
// Full text of this license can be found in the LICENSE file in the projects root.
// END LICENSE

////////////////////////////////////////
//// MARKDOWNWIDGET
////////////////////////////////////////
// This module provides a markdown widget that can be used in a Perspectives application.
// It uses markdown-it to render markdown text.

///// TODO: HANDLE THE OPTIONAL 'OPEN' PROP.


import React, { Component } from "react";
import {ContextInstanceT, PDRproxy, RoleType} from "perspectives-proxy";

import markdownit from 'markdown-it'
const md = markdownit();

import {default as markdownPerspectives} from "./perspectives-markdown.js";
// https://www.npmjs.com/package/markdown-it-link-attributes
import mila from "markdown-it-link-attributes";
import { UserMessagingPromise } from "./userMessaging.js";
import i18next from "i18next";

md.use(markdownPerspectives);
// All hyperlinks will open in a new tab or window.
md.use(mila, {
  attrs: {
    target: "_blank"
  },
});

// Follows a link that perspectives-markdown.ts has made. Other links are left to the browser.
export function followPerspectivesLink(event: React.MouseEvent, contextid?: ContextInstanceT, myroletype?: RoleType) {
  const link = (event.target as Element).closest<HTMLElement>("a[data-perspectives-context], a[data-perspectives-action]");
  if (!link) return;
  event.preventDefault();
  event.stopPropagation();
  const { perspectivesContext, perspectivesAction } = link.dataset;
  if (perspectivesContext !== undefined) {
    // NOTICE dependency on MyContexts App.js! Instead, put handlers in the screen component.
    (document.getElementById(__MyContextsContainer__) as HTMLElement).dispatchEvent(new CustomEvent('OpenContext', { detail: perspectivesContext, bubbles: true }));
  }
  else if (perspectivesAction !== undefined && contextid && myroletype) {
    PDRproxy.then(function(pproxy) {
      pproxy.contextAction(contextid, myroletype, perspectivesAction).catch(e =>
        UserMessagingPromise .then(um =>
          um.addMessageForEndUser({
            title: i18next.t("action_title", { ns: 'preact' }),
            message: i18next.t("action_message", { ns: 'preact', action: link.textContent }),
            error: e.toString()
          })
        )
      );
    });
  }
}

interface MarkDownWidgetProps {
  markdown: string;
  contextid: ContextInstanceT;
  myroletype: RoleType;
  open?: boolean;
}

export class MarkDownWidget extends Component<MarkDownWidgetProps>
{
  constructor(props: MarkDownWidgetProps)
  {
    super(props);
  }
  render()
  {
    const { markdown, contextid, myroletype } = this.props;
    return <div onClick={event => followPerspectivesLink(event, contextid, myroletype)} dangerouslySetInnerHTML={{ __html: md.render( markdown ) }} />
  }

}

interface UnboundMarkDownWidgetProps {
  markdown: string;
  open?: boolean;
}

// Use this component to create html from markdown that is provided as a property of the component itself, in the page.
// It may use the link instruction, but cannot use the action instruction.
export class UnboundMarkDownWidget extends Component<UnboundMarkDownWidgetProps>
{
  constructor(props: MarkDownWidgetProps)
  {
    super(props);
  }
  render()
  {
    return <div onClick={event => followPerspectivesLink(event)} dangerouslySetInnerHTML={{ __html: md.render( this.props.markdown ) }} />
  }
}
