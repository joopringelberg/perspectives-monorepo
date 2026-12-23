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

import React, { Component, forwardRef, JSX } from "react";
import {Dropdown, NavDropdown} from 'react-bootstrap';
import i18next from "i18next";
import { ContextType, FillMode, FillerType, PDRproxy, Perspective, RoleInstanceT, RoleOnClipboard, RoleType } from "perspectives-proxy";
import { UserMessagingPromise } from "./userMessaging";
import { PSContextType } from "./reactcontexts";
import { externalRole } from "./urifunctions";
import _ from "lodash";
import { addRoleToClipboard } from "./cardbehaviour";

type TableItemContextMenuMode = "all" | "addOnly" | "rowOnly";

interface TableItemContextMenuProps {
  perspective: Perspective;
  roleinstance: RoleInstanceT;
  roleOnClipboard?: RoleOnClipboard;
  systemExternalRole: RoleInstanceT;
  // When false, the accordion item containing this menu is collapsed.
  // We still render the trigger (empty menu) but skip computing menu content & async work.
  isOpen?: boolean;
  // Controls which group of menu items is rendered:
  // - "all" (default): both add/new items and row-specific items.
  // - "addOnly": only the items that create new roles/contexts.
  // - "rowOnly": only items that operate on the current row/role.
  mode?: TableItemContextMenuMode;
  // When true, render only the menu items without an outer NavDropdown.
  // This is used for floating context menus that supply their own container.
  renderAsInlineMenu?: boolean;
  // Optional callback used by inline/floating menus to dispatch the
  // ShowDetails event from a DOM node that is guaranteed to be
  // inside the MSComponent tree. When absent, we fall back to the
  // legacy behaviour of dispatching from this component's own ref.
  onOpenDetails?: (roleInstance: RoleInstanceT, roleType: RoleType) => void;
  // Optional callback used by inline/floating menus to dispatch the
  // OpenContext event when navigating to the context of a calculated role.
  // When absent, we fall back to dispatching from this component's own ref.
  onOpenContextOfRole?: (roleInstance: RoleInstanceT) => void;
  onCreated?: (roleInstance: RoleInstanceT) => void;
  onOpenAccordion?: React.MouseEventHandler<HTMLElement>;
}

interface TableItemContextMenuState {
  actions: string[];
  providedTypeCompatible?: boolean;
  requiredTypeCompatible?: boolean;
  providedTypeName?: string;
  requiredTypeName?: string;
  fillerTypes?: FillerType[];
  bindingError?: string;
}

export default class TableItemContextMenu extends Component<TableItemContextMenuProps, TableItemContextMenuState>
{

  ref: React.RefObject<HTMLTableRowElement| null>;
  actionsMap: { [key: string]: string };
  constructor( props : TableItemContextMenuProps )
  {
    super(props);
    this.state = {actions: []};
    this.ref = React.createRef();
    this.actionsMap = {}
  }

  static defaultProps = { isOpen: true, mode: "all" as TableItemContextMenuMode };

  componentDidMount(): void {
    const component = this;
    // Skip expensive compatibility check if menu closed.
    if (component.props.isOpen && !component.props.perspective.isCalculated)
    {
      PDRproxy.then( pproxy => {
        component.refreshClipboardCompatibility();
        pproxy.getBindingType( component.props.perspective.roleType,
          (fillerTypes) => component.setState({fillerTypes}),
          true );
      });
    }
  }

  componentDidUpdate(prevProps: Readonly<TableItemContextMenuProps>, prevState: Readonly<TableItemContextMenuState>, snapshot?: any): void {
    const component = this;
    // Only (re)compute when open and needed (opened now, or clipboard / roleinstance changed)
    const openedNow = component.props.isOpen && !prevProps.isOpen;
    const dependenciesChanged = component.props.roleOnClipboard && (!_.isEqual(component.props.roleOnClipboard, prevProps.roleOnClipboard) || component.props.roleinstance !== prevProps.roleinstance);
    if (component.props.isOpen && !component.props.perspective.isCalculated && (openedNow || dependenciesChanged))
    {
      component.refreshClipboardCompatibility();
    }
    // Fetch filler types once when the menu opens (role type doesn't change during session).
    if (openedNow && !component.props.perspective.isCalculated)
    {
      PDRproxy.then( pproxy =>
        pproxy.getBindingType( component.props.perspective.roleType,
          (fillerTypes) => component.setState({fillerTypes}),
          true )
      );
    }
  }

  refreshClipboardCompatibility()
  {
    const clipboardRole = this.props.roleOnClipboard?.roleData.rolinstance;
    if (!clipboardRole)
    {
      this.setState(
        {
          providedTypeCompatible: false,
          requiredTypeCompatible: false,
          providedTypeName: undefined,
          requiredTypeName: undefined,
          bindingError: undefined
        }
      );
      return;
    }
    PDRproxy.then( async pproxy =>
      {
        const [providedTypeCompatible, providedTypeName, requiredType] = await Promise.all(
          [
            pproxy.checkBindingP(this.props.perspective.roleType, clipboardRole),
            pproxy.getRoleNameP(clipboardRole),
            pproxy.getMostGeneralAllowedBindingType(this.props.perspective.roleType, clipboardRole)
          ]
        );
        this.setState(
          {
            providedTypeCompatible,
            requiredTypeCompatible: requiredType !== undefined &&
              (!providedTypeCompatible || requiredType.roleInstance !== clipboardRole),
            providedTypeName,
            requiredTypeName: requiredType?.readableName,
            bindingError: undefined
          }
        );
      })
      .catch(error =>
        this.setState(
          {
            providedTypeCompatible: false,
            requiredTypeCompatible: false,
            providedTypeName: undefined,
            requiredTypeName: undefined,
            bindingError: String(error)
          }
        ));
  }

  computeActionItems(): JSX.Element[] 
  {
    if (!this.props.isOpen) return [];
        // Computes the actions available based on context- and subject state, combined with those
      // available based on object state.
      const component = this;
      const props = this.props;
      const perspective = this.props.perspective;
      let objectStateActions = {};
      // It happens that the perspective is not always yet updated when we compute actions.
      // It also happens that the selectedroleinstance is not updated while the perspectives are?
      if (props.roleinstance && perspective.roleInstances[ props.roleinstance])
      {
        objectStateActions = perspective.roleInstances[ props.roleinstance ].actions;
      }
      this.actionsMap = Object.assign( {}, perspective.actions, objectStateActions );

      const actions = Object.keys(component.actionsMap).map(
                            function(actionName)
                            {
                              return    <Dropdown.Item
                                          key={actionName}
                                          eventKey={actionName}
                                          onClick={ () => component.runAction( actionName )}
                                        >{
                                          component.actionsMap[actionName]
                                        }</Dropdown.Item>;
                            }
                          )
      if (actions.length > 0)
      {
        actions.push(<Dropdown.Divider key="BeforeActions"/>)
        return actions
      }
      else
      {
        return [];
      }
  }

  runAction( actionName : string)
  {
    const component = this;
    PDRproxy.then(
      function (pproxy)
      {
          pproxy.action(
            component.props.roleinstance
            , component.props.perspective.contextInstance
            , component.props.perspective.id
            , actionName
            , component.props.perspective.userRoleType) // authoringRole
          .catch(e => UserMessagingPromise.then( um => 
            um.addMessageForEndUser(
              { title: i18next.t("action_title", { ns: 'preact' }) 
              , message: i18next.t("action_message", {ns: 'preact', action: component.actionsMap[actionName]})
              , error: e.toString()
              })));  
      });
  }


  // Yields one or two items:
  // - RemoveContext when the roleinstance is a contextrole and when the user is allowed to remove it.
  // - RemoveRole otherwise
  computeRemovalItems() : JSX.Element[] 
  {
  if (!this.props.isOpen) return [];
    const component = this;
    const allVerbs = component.props.perspective.verbs.concat(component.props.perspective.roleInstances[component.props.roleinstance]?.objectStateBasedRoleVerbs || []);
    const allowedtoremovecontext = () => allVerbs.includes("RemoveContext") || allVerbs.includes("DeleteContext");
    const allowedToRemoveRole = () => allVerbs.includes("Remove") || allVerbs.includes("Delete");
    const removalItems = [];
    if (allowedToRemoveRole())
    {
      removalItems.push( <Dropdown.Item
                            key="RemoveRole"
                            eventKey="RemoveRole"
                            onClick={ () => component.removeWithoutContext()}
                            className="text-danger"
                          >{
                            i18next.t("tableContextMenu_removerole", { ns: 'preact' }) 
                          }</Dropdown.Item>);
    }
    if (allowedtoremovecontext())
    {
      removalItems.push( <Dropdown.Item
                            key="RemoveContext"
                            eventKey="RemoveContext"
                            onClick={ () => component.removeWithContext()}
                            className="text-danger"
                          >{
                            i18next.t("tableContextMenu_removecontext", { ns: 'preact' })
                          }</Dropdown.Item>);
    }
    return removalItems;
  }

  removeWithContext() : Promise<void>
  {
    const component = this;
    return PDRproxy.then(
      function (pproxy)
      {
        pproxy
          .removeContext(
            component.props.roleinstance,
            component.props.perspective.roleType,
            component.props.perspective.userRoleType)
          .catch(e => UserMessagingPromise.then( um => 
            {
              um.addMessageForEndUser(
                { title: i18next.t("removeContext_title", { ns: 'preact' }) 
                , message: i18next.t("removeContext_message", {ns: 'preact' })
                , error: e.toString()
              });
            }));
      });
  }

  // This function is only called when there is a rolinstance value on the props.
  removeWithoutContext()
  {
    const component = this;
    return PDRproxy.then(
        function (pproxy)
        {
          pproxy
            .removeRoles(
              component.props.perspective.roleType,
              [component.props.roleinstance],
              component.props.perspective.userRoleType)
            .catch(e => UserMessagingPromise.then( um => 
              {
                um.addMessageForEndUser(
                  { title: i18next.t("removeRole_title", { ns: 'preact' }) 
                  , message: i18next.t("removeRole_message", {ns: 'preact' })
                  , error: e.toString()
                });
              }))
        });

  }

  computeFillItem(): JSX.Element[] 
  {
  if (!this.props.isOpen) return [];
    const roleInstanceWithProps = this.props.perspective.roleInstances[this.props.roleinstance];
    if (this.mayFill() && roleInstanceWithProps && !roleInstanceWithProps.filler)
    {
      const items: JSX.Element[] = [];
      if (this.state.providedTypeCompatible)
      {
        items.push(<Dropdown.Item
          key="Fill"
          eventKey="Fill"
          onClick={ () => this.fillRole("provided")} 
        >{
          i18next.t(
            "tableContextMenu_fillWithProvidedType",
            { ns: 'preact'
            , roleName: this.props.roleOnClipboard?.roleData.cardTitle
            , typeName: this.state.providedTypeName
            }) 
        }</Dropdown.Item>);
      }
      if (this.state.requiredTypeCompatible)
      {
        items.push(<Dropdown.Item
          key="FillRequiredType"
          eventKey="FillRequiredType"
          onClick={ () => this.fillRole("required")} 
        >{
          i18next.t(
            "tableContextMenu_fillWithUnderlyingFiller",
            { ns: 'preact'
            , roleName: this.props.roleOnClipboard?.roleData.cardTitle
            , typeName: this.state.requiredTypeName
            }) 
        }</Dropdown.Item>);
      }
      if (items.length > 0)
      {
        return items;
      }
      if (this.state.bindingError)
      {
        return [<Dropdown.Item key="BindingError" disabled>{this.state.bindingError}</Dropdown.Item>];
      }
      if (this.state.fillerTypes && this.state.fillerTypes.length > 0)
      {
        return this.state.fillerTypes.map(({readableName}, index) =>
          <Dropdown.Item
            key={`PossibleFiller_${index}`}
            eventKey={`PossibleFiller_${index}`}
            disabled
          >{
            i18next.t("tableContextMenu_fillWith", { ns: 'preact', roleName: readableName })
          }</Dropdown.Item>
        );
      }
    }
    return [];
  }
  
  computeReplaceFillerItem(): JSX.Element[] 
  {
  if (!this.props.isOpen) return [];
    const roleInstanceWithProps = this.props.perspective.roleInstances[this.props.roleinstance];
    if (this.mayFill() && roleInstanceWithProps && roleInstanceWithProps.filler)
    {
      const items: JSX.Element[] = [];
      if (this.state.providedTypeCompatible)
      {
        items.push(<Dropdown.Item
          key="ReplaceFiller"
          eventKey="ReplaceFiller"
          onClick={ () => this.fillRole("provided")} 
        >{
          i18next.t(
            "tableContextMenu_fillWithProvidedType",
            { ns: 'preact'
            , roleName: this.props.roleOnClipboard?.roleData.cardTitle
            , typeName: this.state.providedTypeName
            }) 
        }</Dropdown.Item>);
      }
      if (this.state.requiredTypeCompatible)
      {
        items.push(<Dropdown.Item
          key="ReplaceFillerRequiredType"
          eventKey="ReplaceFillerRequiredType"
          onClick={ () => this.fillRole("required")} 
        >{
          i18next.t(
            "tableContextMenu_fillWithUnderlyingFiller",
            { ns: 'preact'
            , roleName: this.props.roleOnClipboard?.roleData.cardTitle
            , typeName: this.state.requiredTypeName
            }) 
        }</Dropdown.Item>);
      }
      return items;
    }
    return [];
  }
  
  // Notice that fillRole can only be called from the menu and the fill option is only 
  // available when the roleOnClipboard is compatible with the roleType of the perspective.
  fillRole(fillMode: FillMode)
  {
    const component = this;
    PDRproxy.then(
      function (pproxy)
      {
        // (binder, binding, myroletype)
        pproxy.bind_(
          component.props.roleinstance,
          component.props.roleOnClipboard!.roleData.rolinstance,
          component.props.perspective.userRoleType,
          fillMode)
          .then( uniqueFiller => {
            if (!uniqueFiller)
            {
              UserMessagingPromise.then( um => 
                um.addMessageForEndUser(
                  { title: i18next.t("fillRole_title", { ns: 'preact' }) 
                  , message: i18next.t("fillRole_filler_has_been_used", {ns: 'preact'})
                  , error: i18next.t("fillRole_error", {ns: 'preact'})
                  }));
            }}
          );
      });
  }

  // Mirrors the PDR, which authorises filling with either Fill or CreateAndFill.
  mayFill()
  {
    const perspective = this.props.perspective;
    const allVerbs = perspective.verbs.concat(perspective.roleInstances[this.props.roleinstance]?.objectStateBasedRoleVerbs || []);
    return !perspective.isCalculated && (allVerbs.includes("Fill") || allVerbs.includes("CreateAndFill"));
  }

  mayCreateInstance()
  {
    const perspective = this.props.perspective;
    return !perspective.isCalculated && perspective.verbs.includes("Create");
  }

  mayCreateContext()
  {
    const perspective = this.props.perspective;
    return !perspective.isCalculated && perspective.roleKind == "ContextRole" && perspective.verbs.includes("CreateAndFill");
  }

  computeAddItems() : JSX.Element[] 
  {
  if (!this.props.isOpen) return [];
    const component = this;
    const contexts = component.props.perspective.contextTypesToCreate;
    const contextItems = 
      Object.keys(contexts).map( function(contextName)
            {
              return <Dropdown.Item
                      key={contextName}
                      eventKey={contextName}
                      onClick={ () => component.createRole( contextName as ContextType)}
                    >{
                      contexts[contextName]
                    }</Dropdown.Item>;
            })
    const justTheRole = <Dropdown.Item
                          key="JustTheRole"
                          eventKey="JustTheRole"
                          onClick={ () => component.createRole( "JustTheRole")}
                        >{
                          component.props.perspective.displayName
                          // i18next.t("contextDropdown_title", { ns: 'preact' }) 
                        }</Dropdown.Item>
    if ( this.mayCreateContext() )
    {
      // contextItems.unshift( justTheRole );
      contextItems.unshift(<Dropdown.Header key="NewItemsHeader">{ i18next.t( "tableContextMenu_new", {ns: 'preact'})}</Dropdown.Header>);
      contextItems.push(<Dropdown.Divider key="EndOfNewItems"/>);
      return contextItems;
    }
    else if ( this.mayCreateInstance() )
    {
      return  [ <Dropdown.Header key="NewItemsHeader">{ i18next.t( "tableContextMenu_new", {ns: 'preact'})}</Dropdown.Header>
              , justTheRole
              , <Dropdown.Divider key="EndOfNewItems" />];
    }
    else
    return [];
  }

  createRole ( contextToCreate? : ContextType | "JustTheRole")
  {
    const component = this;
    const roleType = component.props.perspective.roleType;
    PDRproxy.then( function (pproxy)
    {
      // If a ContextRole Kind, create a new context, too.
      if (  component.props.perspective.roleKind == "ContextRole" &&
            contextToCreate != "JustTheRole" &&
            contextToCreate &&
            roleType)
      {
        pproxy.createContext (
            {
              //id will be set in the core.
              prototype : undefined,
              ctype: contextToCreate,
              rollen: {},
              externeProperties: {}
            },
            roleType,                                                   // qualified role name
            component.props.perspective.contextIdToAddRoleInstanceTo,   // the context instance to add to.
            component.props.perspective.userRoleType)
          .then(contextAndExternalRole => {
            if (contextAndExternalRole[1]) component.props.onCreated?.(contextAndExternalRole[1]);
          })
          .catch(e => UserMessagingPromise.then( um => 
            um.addMessageForEndUser(
              { title: i18next.t("createContext_title", { ns: 'preact' }) 
              , message: i18next.t("createContext_message", {ns: 'preact', type: (component.context as PSContextType).contexttype})
              , error: e.toString()
              })));
        ;
      }
      else if (roleType)
      {
        pproxy
          .createRole (
            component.props.perspective.contextIdToAddRoleInstanceTo,
            roleType,
            component.props.perspective.userRoleType)
          .then(roleInstance => component.props.onCreated?.(roleInstance))
          .catch(e => UserMessagingPromise.then( um => 
            um.addMessageForEndUser(
              { title: i18next.t("createRole_title", { ns: 'preact' }) 
              , message: i18next.t("createRole_message", {ns: 'preact', roletype: roleType})
              , error: e.toString()
              })))
    }
    });
  }

  // If the role has a filler, we can open the context of the filler.
  // This item should not be shown when the role is a Contextrole or an ExternalRole.
  // Neither should it be shown when the role is a calculated role.
  computeOpenContextOfFillerItem() : JSX.Element[] 
  {
  if (!this.props.isOpen) return [];
    const component = this;
    if (this.props.perspective.roleKind == "ContextRole" || this.props.perspective.roleKind == "ExternalRole" || this.props.perspective.isCalculated)
    {
      return [];
    }
    else if (this.props.perspective.roleInstances[this.props.roleinstance]?.filler)
    {
      return [<Dropdown.Item
                key="OpenContextOfFiller"
                eventKey="OpenContextOfFiller"
                onClick={ () => component.openContextOfFiller( component.props.perspective.roleInstances[component.props.roleinstance].filler!)}
              >{
                i18next.t("tableContextMenu_opencontextoffiller", { ns: 'preact' })
              }</Dropdown.Item>];
    }
    else
    {
      return [];
    }
  }

  openContextOfFiller( roleInstance : RoleInstanceT )
  {
    const component = this;
    PDRproxy.then(
      function (pproxy)
      {
        pproxy.getRolContext( roleInstance).then( context => component.ref.current?.dispatchEvent( new CustomEvent( 'OpenContext', { detail: externalRole( context ) , bubbles: true } )))
      });
  }

  // For a Calculated role instance, opens the context in which the role is enumerated.
  computeOpenContextOfRoleItem() : JSX.Element[]
  {
  if (!this.props.isOpen) return [];
    const component = this;
    if (!this.props.perspective.isCalculated)
    {
      return [];
    }
    return [<Dropdown.Item
              key="OpenContextOfRole"
              eventKey="OpenContextOfRole"
              onClick={ () => component.openContextOfRole( component.props.roleinstance )}
            >{
              i18next.t("tableContextMenu_opencontextofrole", { ns: 'preact' })
            }</Dropdown.Item>];
  }

  openContextOfRole( roleInstance : RoleInstanceT )
  {
    const component = this;
    PDRproxy.then(
      function (pproxy)
      {
        pproxy.getRolContext( roleInstance ).then( context => {
          if (component.props.onOpenContextOfRole) {
            component.props.onOpenContextOfRole( externalRole( context ) );
          } else {
            component.ref.current?.dispatchEvent( new CustomEvent( 'OpenContext', { detail: externalRole( context ) , bubbles: true } ) );
          }
        });
      });
  }
  
  computeTakeOnThisRoleItem() : JSX.Element[] 
  {
  if (!this.props.isOpen) return [];
    const roleInstanceWithProps = this.props.perspective.roleInstances[this.props.roleinstance]; 
    if (roleInstanceWithProps?.isMe)
    {
      return [<Dropdown.Item
                key="TakeOnThisRole"
                eventKey="TakeOnThisRole"
                onClick={ () => this.takeOnThisRole()}
              >{
                i18next.t("tableContextMenu_takeonthisrole", { ns: 'preact' }) 
              }</Dropdown.Item>];
    }
    else 
    {
      return [];
    }
  }

  takeOnThisRole()
  {
    const component = this;
    PDRproxy.then(
      function (pproxy)
      {
        pproxy.setPreferredUserRoleType(
          externalRole( component.props.perspective.contextInstance ),
          component.props.perspective.roleType);
      });
  }

  computeOpenDetailsItem() : JSX.Element[]
  {
  if (!this.props.isOpen) return [];
    const component = this;
    return [<NavDropdown.Item
            key="OpenDetails"
            eventKey="OpenDetails"
            onClick={ () => {
              if (component.props.onOpenDetails) {
                component.props.onOpenDetails(
                  component.props.roleinstance,
                  component.props.perspective.roleType
                );
              } else {
                component.ref.current?.dispatchEvent( new CustomEvent( 'ShowDetails',
                  { detail: 
                    { roleInstance: component.props.roleinstance
                    , roleType: component.props.perspective.roleType }
                  ,  bubbles: true } 
                ));
              }
            }}
          >{
            i18next.t("tableContextMenu_opendetails", { ns: 'preact' }) 
          }</NavDropdown.Item>];
  }

  computeRestoreContextForUserItem() : JSX.Element[]
  {
  if (!this.props.isOpen) return [];
    if (this.props.perspective.roleKind == "UserRole" || this.props.perspective.roleKind == "Public")
    {
      return [<Dropdown.Item
                key="RestoreContextForUser"
                eventKey="RestoreContextForUser"
                onClick={ () => this.restoreContextForUser()}
              >{
                i18next.t("tableContextMenu_restorecontextforuser", { ns: 'preact' })
              }</Dropdown.Item>];
    }
    else
    {
      return [];
    }
  }

  restoreContextForUser()
  {
    const component = this;
    PDRproxy.then(
      function (pproxy)
      {
        return pproxy.restoreContextForUser(
          component.props.perspective.contextInstance,
          component.props.roleinstance,
          component.props.perspective.roleType);
      })
      .catch(e => UserMessagingPromise.then( um =>
        um.addMessageForEndUser(
          { title: i18next.t("restoreContextForUser_title", { ns: 'preact' }) 
          , message: i18next.t("restoreContextForUser_message", {ns: 'preact'})
          , error: e.toString()
          })));
  }

  computePublicUrl() : JSX.Element[]
  {
  if (!this.props.isOpen) return [];
    const roleInstanceWithProps = this.props.perspective.roleInstances[this.props.roleinstance];
    if (roleInstanceWithProps && roleInstanceWithProps.publicUrl)
    {
      const url = window.location.origin + window.location.pathname + "?opencontext=" + encodeURIComponent( roleInstanceWithProps.publicUrl );
      return [<Dropdown.Item
        key="PublicUrl"
        eventKey="PublicUrl"
        onClick={() => {
          if (roleInstanceWithProps.publicUrl) {
            navigator.clipboard.writeText(url)
              .then(() => {
                UserMessagingPromise.then(um =>
                  um.addMessageForEndUser({
                    title: i18next.t("copyPublicUrl_title", { ns: 'preact' }),
                    message: i18next.t("copyPublicUrl_message", { ns: 'preact' }),
                  })
                );
              })
              .catch(e => {
                UserMessagingPromise.then(um =>
                  um.addMessageForEndUser({
                    title: i18next.t("copyPublicUrl_error_title", { ns: 'preact' }),
                    message: i18next.t("copyPublicUrl_error_message", { ns: 'preact' }),
                    error: e.toString(),
                  })
                );
              });
          }
        }}
      >
        {i18next.t("tableContextMenu_publicurl", { ns: 'preact' })}
      </Dropdown.Item>];
    }
    else
    {
      return [];
    }
  }

  computeCopyItem() : JSX.Element[]
  {
  if (!this.props.isOpen) return [];
    const component = this;
    const roleInstanceWithProps = this.props.perspective.roleInstances[this.props.roleinstance];
    if (roleInstanceWithProps)
    {
      return [<Dropdown.Item
                key="Copy"
                eventKey="Copy"
                onClick={ () => component.copy()}
              >{
                i18next.t("tableContextMenu_copy", { ns: 'preact' })
              }</Dropdown.Item>];
    }
    else
    {
      return [];
    }
  }

  copy() {
    const component = this;
    const roleInstanceWithProps = this.props.perspective.roleInstances[this.props.roleinstance];
    navigator.clipboard.writeText(this.props.roleinstance!);
    addRoleToClipboard(
      component.props.roleinstance!, 
      {
        roleData: {
          rolinstance: component.props.roleinstance!,
          cardTitle: roleInstanceWithProps.readableName || "No title",
          roleType: component.props.perspective.roleType,
          contextType: component.props.perspective.contextType,
        },
        addedBehaviour: ["fillARole"],
        myroletype: component.props.perspective.userRoleType,
      },
      component.props.systemExternalRole
      ).catch((e) =>
          UserMessagingPromise.then((um) =>
            um.addMessageForEndUser({
              title: i18next.t("clipboardSet_title", { ns: "preact" }),
              message: i18next.t("clipboardSet_message", { ns: "preact" }),
              error: e.toString(),
            })
          )
        );
}


  render()
  {
    const component = this;
    const isOpen = this.props.isOpen;
    const mode: TableItemContextMenuMode = this.props.mode || "all";

    // Build item groups once so we can reuse them for different modes.
    const openDetailsItems = this.computeOpenDetailsItem();
    const copyItems = this.computeCopyItem();
    const fillItems = this.computeFillItem();
    const replaceFillerItems = this.computeReplaceFillerItem();
    const addItems = this.computeAddItems();
    const removalItems = this.computeRemovalItems();
    const openContextOfFillerItems = this.computeOpenContextOfFillerItem();
    const openContextOfRoleItems = this.computeOpenContextOfRoleItem();
    const actionItems = this.computeActionItems();
    const takeOnThisRoleItems = this.computeTakeOnThisRoleItem();
    const restoreContextForUserItems = this.computeRestoreContextForUserItem();
    const publicUrlItems = this.computePublicUrl();

    let items: JSX.Element[] = [];
    if (isOpen) {
      const nonAddItems = [
        ...openDetailsItems,
        ...copyItems,
        ...fillItems,
        ...replaceFillerItems,
        ...removalItems,
        ...openContextOfFillerItems,
        ...openContextOfRoleItems,
        ...actionItems,
        ...takeOnThisRoleItems,
        ...restoreContextForUserItems,
        ...publicUrlItems
      ];

      if (mode === "addOnly") {
        items = addItems;
      } else if (mode === "rowOnly") {
        items = nonAddItems;
      } else {
        // "all" (default): preserve the existing ordering with add items in the middle.
        items = [
          ...openDetailsItems,
          ...copyItems,
          ...fillItems,
          ...replaceFillerItems,
          ...addItems,
          ...removalItems,
          ...openContextOfFillerItems,
          ...openContextOfRoleItems,
          ...actionItems,
          ...takeOnThisRoleItems,
          ...restoreContextForUserItems,
          ...publicUrlItems
        ];
      }
    }

    if (this.props.renderAsInlineMenu) {
      return <>{items}</>;
    }

    const isAddOnly = mode === "addOnly";

    return <NavDropdown 
            ref={component.ref}
            title={
              <>
                {isAddOnly
                  ? <i className="bi bi-plus-lg" aria-hidden="true"></i>
                  : <i className="bi bi-three-dots-vertical" aria-hidden="true"></i>}
                <span className="visually-hidden">
                  {isAddOnly
                    ? i18next.t("tableContextMenu_new", { ns: 'preact' })
                    : "Actions menu"}
                </span>
              </>
            } 
            className="hide-caret accordion-menu"
            onClickCapture={this.props.onOpenAccordion}
            onClick={e => e.stopPropagation()}
            align="end"
          >
            {items}
          </NavDropdown>;
    }
}
