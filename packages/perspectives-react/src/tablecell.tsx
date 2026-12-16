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

import React, { createRef } from "react"; // 2
import PerspectivesComponent from "./perspectivesComponent";
import {deconstructLocalName, isInPublicScheme} from "./urifunctions.js";
import SmartFieldControl from "./smartfieldcontrol.js";
import RoleInstance from "./roleinstance.js";

import "././styles/components.css";
import { Dropdown } from "react-bootstrap";
import { PropertyType, RoleInstanceT, RoleType, Perspective, PropertyValues, SerialisedProperty, mapRange, InputType, PDRproxy, FilterValueEntry, FieldDisplayConstraint } from "perspectives-proxy";
import { WithOutBehavioursProps } from "./adorningComponentWrapper";
import ModelDependencies from "./modelDependencies";
import {UserMessagingPromise} from "./userMessaging.js";
import i18next from "i18next";
import { formatPropertyValue } from "./utilities";

////////////////////////////////////////////////////////////////////////////////
// NAVIGATING IN A GRID AND A CELL
////////////////////////////////////////////////////////////////////////////////
// https://www.w3.org/TR/wai-aria-practices-1.1/#keyboard-interaction-for-data-grids
// https://www.w3.org/TR/wai-aria-practices-1.1/#gridNav_inside

////////////////////////////////////////////////////////////////////////////////
// TABINDEX VALUES
////////////////////////////////////////////////////////////////////////////////
// A negative value means that the element should be focusable,
// but should not be reachable via sequential keyboard navigation;
// Presumably this means clicking on it or setting it from Javascript.
/**
 * A constant representing the focusable state. Element is focusable, but not reachable via sequential keyboard navigation.
 * 
 * @constant {number} focusable
 * @default -1
 */
const focusable = -1;

// 0 means that the element should be focusable and reachable via sequential keyboard navigation,
// but its relative order is defined by the platform convention;
/**
 * Element is focusable and reachable via sequential keyboard navigation, but its relative order is defined by the platform convention.
 * @constant {number} receiveFocusByKeyboard
 * @default 0
 */
const receiveFocusByKeyboard = 0;

// Popper config used for both filler dropdowns in TableCell.
// `strategy: 'fixed'` makes the menu overlay ancestor overflow/clipping (e.g. accordion-item).
// The custom `sameWidth` modifier sizes the menu to exactly match the toggle (column) width
// so the menu does not expand to fill the whole viewport. A follow-up update after mount
// keeps the menu anchored after focus/open slightly changes the page scroll position.
const MAX_VISIBLE = 20;

const columnWidthPopperConfig = {
  strategy: 'fixed' as const,
  modifiers: [
    {
      name: 'sameWidth',
      enabled: true,
      phase: 'beforeWrite' as const,
      requires: ['computeStyles'],
      fn({ state }: { state: any })
      {
        state.styles.popper.width = `${state.rects.reference.width}px`;
      },
      effect({ state }: { state: any })
      {
        state.elements.popper.style.width = `${(state.elements.reference as HTMLElement).offsetWidth}px`;
      },
    },
    {
      name: 'updateAfterOpen',
      enabled: true,
      phase: 'afterWrite' as const,
      fn() {},
      effect({ instance }: { instance: { update: () => Promise<unknown> | void } })
      {
        if (typeof window === 'undefined')
        {
          return;
        }

        const frame = window.requestAnimationFrame(() =>
        {
          void instance.update();
        });

        return () => window.cancelAnimationFrame(frame);
      },
    },
  ],
};

////////////////////////////////////////////////////////////////////////////////
// TABLECELL
////////////////////////////////////////////////////////////////////////////////
interface TableCellProps
{
  propertyname: PropertyType;
  myroletype: RoleType;
  isselected: boolean;
  iscard: boolean;
  roleinstance: RoleInstanceT;
  roleRepresentation:  React.ComponentType<WithOutBehavioursProps>;
  serialisedProperty: SerialisedProperty;
  propertyValues?: PropertyValues;
  perspective: Perspective;
  readableName: string;
  cancelled: boolean;
  typeAheadFillFromCandidates?: FilterValueEntry[];
  fieldConstraint?: FieldDisplayConstraint;
  editOnMount?: boolean;
  onEditRequestHandled?: () => void;
}

interface TableCellState
{
  editable: boolean;
  taQuery: string;
  taOpen: boolean;
}

export default class TableCell extends PerspectivesComponent<TableCellProps, TableCellState>
{
  inputRef: React.RefObject<HTMLElement | null>;
  private inputType: InputType;
  constructor (props : TableCellProps)
  {
    super(props);
    // Being editable is not determined by props, but entirely by interaction with the cell
    // through the keyboard.
    this.state = { editable: false, taQuery: '', taOpen: false };
    this.handleClick = this.handleClick.bind(this);
    this.handleKeyDown = this.handleKeyDown.bind(this);
    this.handleFillerSelect = this.handleFillerSelect.bind(this);
    // A reference to the Form.Control that handles input.
    // It is used to dispatch the custom SetRow and SetColumn events.
    // It also receives focus.
    this.inputRef = createRef();
  this.inputType = mapRange( this.props.serialisedProperty.range )
  }

  componentDidMount()
  {
    if (this.props.isselected && this.props.editOnMount)
    {
      if (this.canEdit())
      {
        this.setState({ editable: true }, this.props.onEditRequestHandled);
        return;
      }
      this.props.onEditRequestHandled?.();
    }
    // Only claim focus on initial mount if nothing else currently has focus (avoid stealing from another table/input).
    if (this.props.isselected &&
        typeof document !== 'undefined' &&
        (document.activeElement === document.body || document.activeElement == null))
    {
      this.setFocus();
    }
  }

  // State is determined by being editable.
  // Being selected is determined by the props.
  // When selected, the cell should have focus.
  // When the value changes, we stop editing.
  // When we start editing, we should re-establish the focus.
  componentDidUpdate(prevProps : TableCellProps, prevState : TableCellState)
  {
    const component = this;

    if (component.props.isselected && component.props.editOnMount && !prevProps.editOnMount)
    {
      if (component.canEdit())
      {
        component.setState({ editable: true }, component.props.onEditRequestHandled);
      }
      else
      {
        component.props.onEditRequestHandled?.();
      }
    }
    // Always move focus to the newly selected cell when selection status changes to true, so arrow navigation continues to work.
    if (component.props.isselected && !prevProps.isselected)
    {
      component.setFocus();
    }

    if (prevProps.isselected && !component.props.isselected && component.state.editable)
    {
      component.setState({editable: false});
    }

    // Editing a card can replace its display control with a new input or dropdown.
    if (!prevState.editable && component.state.editable)
    {
      component.setFocus();
    }


  }

  setFocus()
  {
    const component = this;
    const focusInnerControl = (root: HTMLElement | null) => {
      if (!root) return false;
      // If the ref points to an adornment wrapper div, try to locate an actual form control inside.
      let target: HTMLElement | null = root;
      if (root instanceof HTMLDivElement) {
        const inner = root.querySelector('input,textarea,select,.form-control,[contenteditable="true"]') as HTMLElement | null;
        if (inner) target = inner;
      }
      if (target && document.activeElement !== target) {
        // console.log("TableCell.setFocus: focusing element for column " + component.props.propertyname + " roleinstance " + component.props.roleinstance + (target !== root ? " (inner control)" : " (wrapper)"));
        try { target.focus(); } catch (_) { /* ignore */ }
        return true;
      }
      return false;
    };

    if (!focusInnerControl(component.inputRef.current as HTMLElement | null)) {
      // Ref not ready yet: retry shortly.
      setTimeout(() => focusInnerControl(component.inputRef.current as HTMLElement | null), 50);
    }
  }


  // Set the column in the RoleTable_.
  // React will then re-render, giving TableCell the value true for the isselected prop.
  handleClick ()
  {
    this.inputRef.current?.dispatchEvent( new CustomEvent('SetColumn', { detail: this.props.propertyname, bubbles: true }) );
    // For non-card cells, a click on the selected cell starts editing.
    // For cards we keep single-click behaviour for selection only, so that
    // double-click behaviours (like opening a context) keep working.
    // Checkboxes do not need an explicit edit mode: a single click directly
    // toggles the value via SmartFieldControl, so we skip the editable transition.
    if (this.props.isselected
        && !this.state.editable
        && !this.props.iscard
        && !this.propertyOnlyConsultable()
        && this.inputType !== 'checkbox')
    {
      this.setState({editable: true});
    }
  }

  handleKeyDown(event : React.KeyboardEvent)
  {
    const component = this;
    if (component.props.isselected)
    {
      if (component.state.editable)
      {
        switch( event.key )
        {
          // Stop editing, allow event to bubble.
          // Content has been restored in the SmartFieldControl.
          // We stop editing with value change from the PDR!
          case "Enter":
          case "Escape":
            component.setState({editable: false}, () => component.setFocus());
            break;
        }
      }
      else if (!event.shiftKey && component.canEdit())
      {
        switch(event.key){
          case "Enter":
            component.setState({editable:true});
            event.preventDefault();
            event.stopPropagation();
            break;
          }
      }
    }
  }

  canEdit()
  {
    return !this.propertyOnlyConsultable() || (this.props.iscard &&
      (this.fillFromDropdownAllowed() || this.typeAheadFillFromAllowed() || this.fillFromTypeAheadAllowed()));
  }

  propertyOnlyConsultable()
  {
    if (this.props.propertyValues)
    {
      const propertyVerbs = this.props.propertyValues.propertyVerbs;
      return propertyVerbs.indexOf("Consult") > -1 && propertyVerbs.length == 1 && !this.props.serialisedProperty.isCalculated;
    }
    else
    {
      return !this.props.serialisedProperty.isCalculated;
    }
  }

  values() : string[]
  {
    if (this.props.propertyname == ModelDependencies.roleWithIdProp)
    {
      if (this.props.readableName)
        {
          return [this.props.readableName];
        }
    }
    if (this.props.propertyValues)
    {
      return this.props.propertyValues.values;
    }
    else
    {
      return [];
    }
  }

  handleFillerSelect(selected : RoleInstanceT | string)
  {
    const component = this;

    if (!selected)
    {
      return;
    }

    // Extra safety: only allow filling when the perspective supports the Fill verb.
    if (!component.props.perspective.verbs.includes("Fill"))
    {
      return;
    }

    // (binder, binding, myroletype)
    PDRproxy.then(
      function (pproxy)
      {
        pproxy
          .bind_(
            component.props.roleinstance,
            selected as any,
            component.props.perspective.userRoleType)
          .then( uniqueFiller => {
            if (!uniqueFiller)
            {
              UserMessagingPromise.then( um =>
                um.addMessageForEndUser(
                  { title: i18next.t("fillRole_title", { ns: 'preact' })
                  , message: i18next.t("fillRole_filler_has_been_used", {ns: 'preact'})
                  , error: i18next.t("fillRole_error", {ns: 'preact'})
                  }));
            }
          })
          .catch(e => UserMessagingPromise.then( um =>
            {
              um.addMessageForEndUser(
                { title: i18next.t("fillRole_title", { ns: 'preact' })
                , message: i18next.t("fillRole_message", {ns: 'preact' })
                , error: e.toString()
              });
            }));
      });

    // Leave edit mode after a selection.
    component.setState({editable: false});
  }

  fillFromDropdownAllowed() : boolean
  {
    return !this.typeAheadFillFromAllowed()
      && !!(this.props.perspective.possibleFillers
      && this.props.perspective.possibleFillers.length > 0
      && this.props.perspective.possibleFillers.length <= MAX_VISIBLE
      && this.props.perspective.verbs.includes("Fill"));
  }

  fillFromTypeAheadAllowed() : boolean
  {
    return !this.typeAheadFillFromAllowed()
      && !!(this.props.perspective.possibleFillers
      && this.props.perspective.possibleFillers.length > MAX_VISIBLE
      && this.props.perspective.verbs.includes("Fill"));
  }

  typeAheadFillFromAllowed() : boolean
  {
    return !!(this.props.typeAheadFillFromCandidates !== undefined
      && this.props.perspective.verbs.includes("Fill"));
  }

  render ()
  {
    const component = this;
    const title = component.values().length > 0 ? formatPropertyValue(component.values(), component.inputType) : undefined;
    const ariaLabel = title ? title : component.props.perspective.displayName; 
    const isPublic = isInPublicScheme(component.props.roleinstance);
    const isCalculated = component.props.perspective.isCalculated;
    const isCancelled = component.props.cancelled ?? false;

    if (component.props.iscard)
    {
      if (component.props.isselected)
      {
        if (component.state.editable)
        {
          // Typeahead fill: show a text input with candidate filtering (typeaheadfillfrom).
          if (component.typeAheadFillFromAllowed())
          {
            const candidates = component.props.typeAheadFillFromCandidates!;
            const query = component.state.taQuery;
            const lowerQuery = query.toLowerCase();
            const filtered = query
              ? candidates.filter(c => c.filterValue.toLowerCase().includes(lowerQuery)).slice(0, MAX_VISIBLE)
              : candidates.slice(0, MAX_VISIBLE);

            return (
              <td
                role="gridcell"
                style={{ padding: '0.25rem' }}
              >
                <Dropdown
                  className="w-100"
                  placement="bottom-start"
                  show={component.state.taOpen}
                  onToggle={(isOpen: boolean) => {
                    if (!isOpen)
                    {
                      component.setState({ taOpen: false, taQuery: '', editable: false });
                    }
                  }}
                >
                  <Dropdown.Toggle
                    as="div"
                    id={`tablecell-typeahead-${String(component.props.roleinstance)}`}
                    className="w-100"
                  >
                    <input
                      autoFocus
                      ref={component.inputRef as React.RefObject<any>}
                      type="text"
                      className="form-control form-control-sm"
                      value={query}
                      placeholder={i18next.t('typeAheadFiller_placeholder', { ns: 'preact' })}
                      aria-label={ariaLabel}
                      onClick={e => e.stopPropagation()}
                      onFocus={() => component.setState({ taOpen: true })}
                      onChange={e => component.setState({ taQuery: e.target.value, taOpen: true })}
                    />
                  </Dropdown.Toggle>
                  <Dropdown.Menu popperConfig={columnWidthPopperConfig}>
                    {filtered.map(({ filterValue, roleId }) =>
                      <Dropdown.Item
                        key={String(roleId)}
                        onClick={() => component.handleFillerSelect(roleId)}
                      >
                        {filterValue}
                      </Dropdown.Item>
                    )}
                  </Dropdown.Menu>
                </Dropdown>
              </td>
            );
          }
          // If we have many possibleFillers, use typeahead for filtering.
          if (component.fillFromTypeAheadAllowed())
          {
            const fillers = component.props.perspective.possibleFillers;
            const query = component.state.taQuery;
            const lowerQuery = query.toLowerCase();
            const filtered = query
              ? fillers.filter(f => f.readableName.toLowerCase().includes(lowerQuery)).slice(0, MAX_VISIBLE)
              : fillers.slice(0, MAX_VISIBLE);

            return (
              <td
                role="gridcell"
                style={{ padding: '0.25rem' }}
              >
                <Dropdown
                  className="w-100"
                  placement="bottom-start"
                  show={component.state.taOpen}
                  onToggle={(isOpen: boolean) => {
                    if (!isOpen)
                    {
                      component.setState({ taOpen: false, taQuery: '', editable: false });
                    }
                  }}
                >
                  <Dropdown.Toggle
                    as="div"
                    id={`tablecell-fillers-typeahead-${String(component.props.roleinstance)}`}
                    className="w-100"
                  >
                    <input
                      autoFocus
                      ref={component.inputRef as React.RefObject<any>}
                      type="text"
                      className="form-control form-control-sm"
                      value={query}
                      placeholder={i18next.t('typeAheadFiller_placeholder', { ns: 'preact' })}
                      aria-label={ariaLabel}
                      onClick={e => e.stopPropagation()}
                      onFocus={() => component.setState({ taOpen: true })}
                      onChange={e => component.setState({ taQuery: e.target.value, taOpen: true })}
                    />
                  </Dropdown.Toggle>
                  <Dropdown.Menu popperConfig={columnWidthPopperConfig}>
                    {filtered.map(({ readableName, instance }) =>
                      <Dropdown.Item
                        key={String(instance)}
                        onClick={() => component.handleFillerSelect(instance)}
                      >
                        {readableName}
                      </Dropdown.Item>
                    )}
                  </Dropdown.Menu>
                </Dropdown>
              </td>
            );
          }
          // If we have possibleFillers in the Perspective, instead show a dropdown to select from. 
          // This is because cards often represent RoleInstances, and for RoleInstances we want to be able 
          // to set the RoleInstance by selecting one that fits in the same RoleType.
          if (component.fillFromDropdownAllowed())
          {
            const fillers = component.props.perspective.possibleFillers;

            return (
              <td 
                role="gridcell"
                style={{ padding: '0.25rem' }}
              >
                <Dropdown
                  className="w-100"
                  placement="bottom-start"
                  show={component.state.editable}
                  onToggle={(isOpen: boolean) => {
                    // When the dropdown closes (ESC, outside click, toggle), leave edit mode.
                    if (!isOpen)
                    {
                      component.setState({ editable: false });
                    }
                  }}
                >
                  <Dropdown.Toggle
                    id={`tablecell-filler-${String(component.props.roleinstance)}`}
                    ref={component.inputRef as React.RefObject<any>}
                    aria-label={ariaLabel}
                    as="div"
                    role="button"
                    tabIndex={0}
                    className="dropdown-item w-100 text-start"
                  >
                    {i18next.t("tablecell_select_filler", { ns: 'preact', defaultValue: 'Select a filler' })}
                  </Dropdown.Toggle>
                  <Dropdown.Menu popperConfig={columnWidthPopperConfig}>
                    {fillers.map(({readableName, instance}) =>
                      <Dropdown.Item
                        key={String(instance)}
                        onClick={() => component.handleFillerSelect(instance)}
                      >
                        {readableName}
                      </Dropdown.Item>)
                    }
                  </Dropdown.Menu>
                </Dropdown>
              </td>
            );
          }
          else 
          {
            return (
              <td 
                onKeyDown={component.handleKeyDown}
                onClick={ component.handleClick }
              >
                <SmartFieldControl
                  inputRef={component.inputRef as React.RefObject<HTMLElement>}
                  aria-label={ariaLabel}
                  serialisedProperty={component.props.serialisedProperty}
                  propertyValues={component.props.propertyValues}
                  roleId={component.props.roleinstance}
                  myroletype={component.props.myroletype}
                  disabled={false}
                  isselected={component.props.isselected}
                  contextinstance={component.props.perspective.contextInstance}
                  referenceValues={component.props.perspective.possiblePropertyValues?.[component.props.serialisedProperty.id]}
                  minLines={component.props.fieldConstraint?.minLines}
                  maxLines={component.props.fieldConstraint?.maxLines}
                />
              </td>);
            }
        }
        else
        {
          return (
            <td className="table-cell-viewing" onKeyDown={component.handleKeyDown} role="gridcell" aria-selected={true}>
              <RoleInstance
                roleinstance={component.props.roleinstance}
                contextinstance={component.props.perspective.contextInstance}
                contexttype={component.props.perspective.contextType}
                roletype={component.props.perspective.roleType}
                rolekind={component.props.perspective.roleKind}
                myroletype={component.props.myroletype}
                allowedtoremovecontext={component.props.perspective.verbs.includes("RemoveContext") || component.props.perspective.verbs.includes("DeleteContext")}
              >
                {[
                  <component.props.roleRepresentation
                    externalRef={component.inputRef as React.RefObject<HTMLElement>}
                    key={component.props.roleinstance}
                    // The title is the value of the cell. It is picked up automatically.
                    {... (title !== undefined ? { title } : {})}
                    aria-label={ariaLabel}
                    minLines={component.props.fieldConstraint?.minLines}
                    maxLines={component.props.fieldConstraint?.maxLines}
                    // Other properties to pass on.
                    tabIndex={receiveFocusByKeyboard}
                    className={`shadow ${component.props.isselected ? 'card-selected' : ''} ${isPublic ? 'public-role' : ''} ${isCalculated ? 'calculated-role' : ''} ${isCancelled ? 'cancelled-peer' : ''}`}
                    onClick={component.handleClick}
                    type={component.inputType == 'date' ? 'text' : component.inputType || 'text'}
                  />
                ]}
              </RoleInstance>
            </td>);
        }
      }
      else
      {
        return (
      <td className="table-cell-viewing" role="gridcell" aria-selected={component.props.isselected}>
              <component.props.roleRepresentation
                externalRef={component.inputRef as React.RefObject<HTMLElement>}
                key={component.props.roleinstance}
                tabIndex={focusable}
                {... (title !== undefined ? { title } : {})}
                className={`shadow ${component.props.isselected ? 'card-selected' : ''}` + ` ${isPublic ? 'public-role' : ''} ${isCalculated ? 'calculated-role' : ''} ${isCancelled ? 'cancelled-peer' : ''}`}
                onClick={component.handleClick}
                aria-label={ariaLabel}
                minLines={component.props.fieldConstraint?.minLines}
                maxLines={component.props.fieldConstraint?.maxLines}
                type={component.inputType == 'date' ? 'text' : component.inputType || 'text'}
              />
          </td>);
      }
    }
    else
    {
      return (
        <td
          className={component.state.editable ? undefined : "table-cell-viewing"}
          onClick={component.handleClick}
         onKeyDown={component.handleKeyDown}
        >
          <SmartFieldControl
            inputRef={component.inputRef  as React.RefObject<HTMLElement>}
            aria-label={title}
            serialisedProperty={component.props.serialisedProperty}
            propertyValues={component.props.propertyValues}
            roleId={component.props.roleinstance}
            myroletype={component.props.myroletype}
            disabled={component.inputType === 'checkbox' ? component.propertyOnlyConsultable() : !component.state.editable}
            isselected={component.props.isselected}
            contextinstance={component.props.perspective.contextInstance}
            referenceValues={component.props.perspective.possiblePropertyValues?.[component.props.serialisedProperty.id]}
            minLines={component.props.fieldConstraint?.minLines}
            maxLines={component.props.fieldConstraint?.maxLines}
          />
        </td>);
    }
  }
}
