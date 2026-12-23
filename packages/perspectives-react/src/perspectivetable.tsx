import React, { createRef, useContext, useEffect, useLayoutEffect, useRef, useState } from "react";
import PerspectivesComponent from "./perspectivesComponent";
import {mapRoleVerbsToBehaviourNames} from "./maproleverbstobehaviours.js";
import TableRow from "./tablerow.js";
import TableControls from "./tablecontrols.js";

import
  { Table
  , Form,
  Accordion,
  AccordionContext,
  useAccordionButton
  } from "react-bootstrap";
import "././styles/components.css";
import { CardProperties } from "./cardbehaviour";
import { CardWithFixedBehaviour, WithOutBehavioursProps } from "./adorningComponentWrapper";
import { PDRproxy, ValueT, RoleInstanceT, Perspective, SerialisedProperty, PropertyType, Roleinstancewithprops, FilterValueEntry, FieldDisplayConstraint } from "perspectives-proxy";
import { AppContext } from "./reactcontexts";
import TableItemContextMenu from "./tableItemContextMenu";
import { orderedRoleInstances, orderPropertiesByPerspective } from "./utilities";
import ModelDependencies from "./modelDependencies";
import { rankedInstances, rankForMove } from "./rankedTable";
import { UserMessagingPromise } from "./userMessaging.js";
import i18next from "i18next";

// Wrapper functional component to derive `isOpen` from Accordion context and pass to the menu.
const TableItemContextMenuWithOpen: React.FC<{
  eventKey: string;
  perspective: Perspective;
  roleinstance: RoleInstanceT;
  roleOnClipboard?: any;
  systemExternalRole: RoleInstanceT;
  mode?: "all" | "addOnly" | "rowOnly";
  onCreated?: (roleInstance: RoleInstanceT) => void;
}> = ({ eventKey, ...rest }) => {
  const ctx = useContext(AccordionContext);
  const active = ctx?.activeEventKey;
  const isOpen = Array.isArray(active) ? active.includes(eventKey) : active === eventKey;
  const toggleAccordion = useAccordionButton(eventKey);
  return <TableItemContextMenu {...rest} isOpen={isOpen} onOpenAccordion={isOpen ? undefined : toggleAccordion} />;
};

// Floating row context menu, shown at a screen position (right-click / long-press).
const RowContextMenu: React.FC<{
  visible?: boolean;
  position?: { x: number; y: number };
  perspective: Perspective;
  roleId?: RoleInstanceT;
  onRequestClose?: () => void;
}> = ({ visible, position, perspective, roleId, onRequestClose }) => {
  const { roleOnClipboard, systemExternalRole } = useContext(AppContext);

  const menuRef = useRef<HTMLDivElement | null>(null);
  const isActive = !!(visible && position && roleId);

  // Start invisible so the first render does not flash at an uncorrected position.
  const [computedTop, setComputedTop] = useState<number | null>(null);

  // After each render, check whether the menu overflows the viewport bottom.
  // If so, flip it upward so its bottom edge aligns with the trigger point.
  useLayoutEffect(() => {
    if (!isActive || !position || !menuRef.current) {
      setComputedTop(null);
      return;
    }
    const menuHeight = menuRef.current.getBoundingClientRect().height;
    const viewportHeight = window.innerHeight;
    const top =
      position.y + menuHeight > viewportHeight
        ? Math.max(0, position.y - menuHeight)
        : position.y;
    setComputedTop(top);
  }, [isActive, position?.x, position?.y]);

  const style: React.CSSProperties = isActive && position
    ? {
        position: "fixed",
        top: computedTop !== null ? computedTop : position.y,
        left: position.x,
        zIndex: 2000,
        visibility: computedTop !== null ? "visible" : "hidden"
      }
    : {
        position: "fixed",
        top: 0,
        left: 0,
        zIndex: 2000,
        display: "none"
      };

  useEffect(() => {
    if (!visible) {
      return;
    }

    const handleKeyDown = (event: KeyboardEvent) => {
      if (event.key === "Escape") {
        if (onRequestClose) onRequestClose();
      }
    };

    const handleMouseDown = (event: MouseEvent) => {
      if (!menuRef.current) {
        return;
      }
      if (!menuRef.current.contains(event.target as Node)) {
        if (onRequestClose) onRequestClose();
      }
    };

    document.addEventListener("keydown", handleKeyDown);
    document.addEventListener("mousedown", handleMouseDown);

    return () => {
      document.removeEventListener("keydown", handleKeyDown);
      document.removeEventListener("mousedown", handleMouseDown);
    };
  }, [visible, onRequestClose]);

  if (!isActive) {
    return null;
  }

  return (
    <div
      ref={menuRef}
      className="dropdown-menu show"
      style={style}
      onClick={() => {
        if (onRequestClose) {
          onRequestClose();
        }
      }}
    >
      <TableItemContextMenu
        perspective={perspective}
        roleinstance={roleId}
        roleOnClipboard={roleOnClipboard}
        systemExternalRole={systemExternalRole}
        isOpen={true}
        mode="rowOnly"
        renderAsInlineMenu={true}
        onOpenDetails={(roleInstance, roleType) => {
          if (menuRef.current) {
            menuRef.current.dispatchEvent(
              new CustomEvent('ShowDetails', {
                detail: { roleInstance, roleType },
                bubbles: true,
              })
            );
          }
        }}
        onOpenContextOfRole={(contextExternalRole) => {
          document.body.dispatchEvent(
            new CustomEvent('OpenContext', {
              detail: contextExternalRole,
              bubbles: true,
            })
          );
        }}
      />
    </div>
  );
};

////////////////////////////////////////////////////////////////////////////////
// CARD
////////////////////////////////////////////////////////////////////////////////
// The default component to display in the card column. Shows a plain text control.
// The behaviours granted to the table will be established on this Card component.
// Displays the value of prop cardcolumn of RoleTable (a property of the role).


const RoleCard: React.FC<CardProperties> = (props) => {
  const multiline = (!props.type || props.type === 'text') && !!props.minLines;
  return  <Form.Control
            readOnly
            as={multiline ? "textarea" : "input"}
            {...(multiline ? {
              rows: props.minLines,
              ...(props.maxLines ? { style: { maxHeight: `${props.maxLines * 1.5}em`, overflowY: 'auto' as const } } : {})
            } : {})}
            value={props.title}
            placeholder={props["aria-label"]}
            
            className={`ps-2 ${props.className || ''}`}
            aria-label={props["aria-label"] || props.title}
            type={props.type || 'text'}
            />;
}

////////////////////////////////////////////////////////////////////////////////
// PERSPECTIVESTABLE
////////////////////////////////////////////////////////////////////////////////
// Context type of PerspectiveTable is PSContext


/**
 * Props for the PerspectiveTable component.
 *
 * @interface PerspectiveTableProps
 * @property {Perspective} perspective - The perspective data to be displayed in the table.
 * @property {string} cardcolumn? - The name of the column that contains card data. If omitted, the identifying property of the perspective is used.
 * @property {boolean}   , showcontrolsandcaption?: boolean? - Whether to show the table controls and caption. Default is true.
 * @property {boolean}   , showAsAccordion?: boolean? - Whether to show the table as an accordion. In that case, no controls, nor caption. Default is false.
 */
interface PerspectiveTableProps
  { perspective: Perspective
  , cardcolumn?: string
  , showcontrolsandcaption?: boolean
  , showAsAccordionItem?: boolean
  , showDetails? : boolean
  , openContextOnClick?: boolean
  , sortOnHiddenProperty?: PropertyType
  , sortAscending?: boolean
  , typeAheadFillFromCandidates?: FilterValueEntry[]
  , fieldConstraints?: FieldDisplayConstraint[]
  , noColumnTitles?: boolean
  , helpModeActive?: boolean
  , onHelpTarget?: (perspective: Perspective, anchor: HTMLElement) => void
  }

interface PerspectiveTableState
  { column: string
  , row: RoleInstanceT
  , contextMenuRole?: RoleInstanceT
  , contextMenuPosition?: { x: number; y: number }
  , contextMenuVisible?: boolean
  , reordering?: boolean
  , reorderAnnouncement?: string
  , dropTarget?: { roleId: string; before: boolean }
  , pendingCreatedRow?: RoleInstanceT
  , editCreatedRow?: RoleInstanceT
  }

export default class PerspectiveTable extends PerspectivesComponent<PerspectiveTableProps, PerspectiveTableState>
{
  private cardCache: Map<string, React.ComponentType<WithOutBehavioursProps>>;
  private eventDiv: React.RefObject<HTMLTableSectionElement>;
  private propertyNames: string[];
  private orderedProperties: SerialisedProperty[];
  private draggedRole?: string;
  private moving = false;
  private addControl = createRef<HTMLDivElement>();

  constructor (props : PerspectiveTableProps)
  {
    super(props);
    const component = this;
    this.orderedProperties = [];
    this.propertyNames = [];

    component.orderProperties();
    this.cardCache = new Map();
    this.eventDiv = createRef() as React.RefObject<HTMLTableSectionElement>;
    this.handleKeyDown = this.handleKeyDown.bind( this );

    component.state =
      { column: this.propertyNames[0]
      , row: component.orderedRoleInstances()[0]?.roleId as RoleInstanceT
      , contextMenuRole: undefined
      , contextMenuPosition: undefined
      , contextMenuVisible: false
      };
  }

  // Returns a cached card component for the given role instance.
  // The cache key is determined by the merged set of behaviour names, so rows with the same
  // effective verbs share the same component type (avoiding unnecessary React remounts).
  private getCardRepresentation(roleinstancewithprops: Roleinstancewithprops): React.ComponentType<WithOutBehavioursProps>
  {
    const behaviourNames = mapRoleVerbsToBehaviourNames(this.props.perspective, roleinstancewithprops);
    const cacheKey = [...behaviourNames].sort().join(',');
    if (!this.cardCache.has(cacheKey))
    {
      this.cardCache.set(cacheKey, CardWithFixedBehaviour(RoleCard, behaviourNames));
    }
    return this.cardCache.get(cacheKey)!;
  }

  orderProperties()
  {
    const perspective = this.props.perspective;
    if (perspective.propertyOrder && perspective.propertyOrder.length > 0)
    {
      // When an explicit property order is given by the screen definition (`with props`),
      // use the shared helper to order: listed properties come first, then any remaining.
      this.orderedProperties = orderPropertiesByPerspective(perspective);
    }
    else
    {
      // Default: put the identifying property in the front of the list, so it will be the first column.
      const identifyingProperty = perspective.properties[perspective.identifyingProperty];
      this.orderedProperties = Object.values(perspective.properties);
      this.orderedProperties.splice( this.orderedProperties.indexOf( identifyingProperty), 1);
      if (identifyingProperty)
      {
        this.orderedProperties.unshift(identifyingProperty);
      }
    }
    this.propertyNames = this.orderedProperties.map( p => p.id);
    if (this.hasRankProperty())
    {
      this.orderedProperties = this.orderedProperties.filter(p => p.id !== ModelDependencies.sortedRoleIndex);
      this.propertyNames = this.orderedProperties.map(p => p.id);
    }
    // Finally, remove an eventual sort property from the list of properties.
    if (this.props.sortOnHiddenProperty && this.propertyNames.indexOf(this.props.sortOnHiddenProperty) > -1)
    {
      this.propertyNames.splice(this.propertyNames.indexOf(this.props.sortOnHiddenProperty), 1);
    }
    // Also remove an eventual sort property from the ordered properties.
    if (this.props.sortOnHiddenProperty && this.orderedProperties.map( p => p.id).indexOf(this.props.sortOnHiddenProperty) > -1)
    {
      this.orderedProperties.splice(this.orderedProperties.map( p => p.id).indexOf(this.props.sortOnHiddenProperty), 1);
    }
  }

  componentDidMount ()
  {
    const component = this;
    if (component.eventDiv.current)
    {
      component.eventDiv.current.addEventListener('SetRow',
        function (e: Event)
        {
          const customEvent = e as CustomEvent;
          component.setrow(customEvent.detail.roleInstance);
          e.stopPropagation();
        },
        false);
      component.eventDiv.current.addEventListener('SetColumn',
        function (e)
        {
          const customEvent = e as CustomEvent;
          if (customEvent.detail !== component.state.column)
          {
            component.setState({column: customEvent.detail});
          }
          e.stopPropagation();
        },
        false);
      component.eventDiv.current.addEventListener('SelectCardColumn',
        function (e)
        {
          // By definition of row selection, the card column now becomes the current column.
          component.setState( { column: component.props.cardcolumn || component.props.perspective.identifyingProperty } );
          e.stopPropagation();
        },
        false);
      component.eventDiv.current.addEventListener('RowContextMenu',
        function (e: Event)
        {
          const customEvent = e as CustomEvent;
          const detail = customEvent.detail as { roleInstance: RoleInstanceT; x: number; y: number };
          component.setState({
            contextMenuRole: detail.roleInstance,
            contextMenuPosition: { x: detail.x, y: detail.y },
            contextMenuVisible: true
          });
          e.stopPropagation();
        },
        false);
      }
  }

  componentDidUpdate(prevProps : PerspectiveTableProps)
  {
    if (this.state.pendingCreatedRow && this.props.perspective.roleInstances[this.state.pendingCreatedRow])
    {
      const row = this.state.pendingCreatedRow;
      this.setState({
        row,
        column: this.props.perspective.identifyingProperty,
        pendingCreatedRow: undefined,
        editCreatedRow: row
      }, () => this.dispatchShowDetailsEvent(row));
    }
    // True iff the arrays are not equal.
    function unequalArrays (arr1 : string[], arr2 : string[])
    {
      let found = false;
      let i = -1;
      let j;
      // Is there an element in arr2 that is not in arr1?
      while (!found && i < arr2.length - 1)
      {
        i++;
        j = arr1.findIndex( n => n == arr2[i] );
        if ( j > -1 )
        {
          arr1.splice(j, 1);
        }
        else
        {
          found = true;
        }
      }
      return found || arr1.length > 0;
    }
    // If the selected row has been deleted, set `row` to the first row.
    if (this.state.row && !this.props.perspective.roleInstances[this.state.row] &&
        !(this.state.pendingCreatedRow && this.props.perspective.roleInstances[this.state.pendingCreatedRow]))
    {
      this.setState({row: this.orderedRoleInstances()[0]?.roleId as RoleInstanceT});
    }
    // If we have a different set of properties, recompute the ordered properties.
    if ( unequalArrays( Object.keys( prevProps.perspective.properties ), Object.keys( this.props.perspective.properties ) ) )
    {
      this.orderProperties();
    }
  }

  setrow (cr : RoleInstanceT)
  {
    if (cr !== this.state.row && cr)
    {
      this.setState( {row: cr} );
    }
  }

  // Dispatch ShowDetails event when showDetails is enabled
  // This notifies MSComponent to update the form with the selected role
  private dispatchShowDetailsEvent(roleInstance: RoleInstanceT)
  {
    if (this.props.showDetails && this.eventDiv.current) {
      this.eventDiv.current.dispatchEvent(new CustomEvent('ShowDetails', {
        detail: {
          roleInstance,
          roleType: this.props.perspective.roleType
        },
        bubbles: true
      }));
    }
  }

  handleKeyDown (event : React.KeyboardEvent)
  {
    const component = this;

    const addRowShortcut = event.altKey && !event.ctrlKey && !event.shiftKey &&
      ((!event.metaKey && event.key === "Insert") || (event.metaKey && event.code === "KeyN"));
    if (addRowShortcut)
    {
      const trigger = this.addControl.current?.querySelector<HTMLElement>('[data-table-add-trigger], .accordion-menu .dropdown-toggle');
      if (trigger)
      {
        event.preventDefault();
        event.stopPropagation();
        trigger.click();
      }
      return;
    }
    // When focus is inside a dropdown (e.g. the fillers dropdown in a card
    // cell), let react-bootstrap handle arrow keys and ESC, and do not
    // perform table-level row/column navigation.
    const target = event.target as HTMLElement | null;
    if (target && target.closest('.dropdown'))
    {
      return;
    }

    const columnIndex = component.propertyNames.indexOf( component.state.column );
    const roleIds = component.orderedRoleInstances().map(({roleId}) => roleId as RoleInstanceT);
    const rowIndex = roleIds.indexOf( component.state.row );

    switch(event.key){
      case "ArrowDown": // Down arrow
        if ( rowIndex < roleIds.length - 1 )
        {
          const nextRoleId = roleIds[rowIndex + 1];
          component.setrow( nextRoleId );
          component.dispatchShowDetailsEvent(nextRoleId);
        }
        event.preventDefault();
        break;
      case "ArrowUp": // Up arrow
        if (rowIndex > 0)
        {
          const prevRoleId = roleIds[rowIndex - 1];
          component.setrow( prevRoleId );
          component.dispatchShowDetailsEvent(prevRoleId);
        }
        event.preventDefault();
        break;
      case "ArrowRight": // Right arrow
        if (columnIndex < component.propertyNames.length - 1)
        {
          event.preventDefault();
          component.setState({column: component.propertyNames[columnIndex + 1]});
        }
        event.stopPropagation();
        break;
      case "ArrowLeft": // Left arrow
        if (columnIndex > 0)
        {
          event.preventDefault();
          component.setState({column: component.propertyNames[columnIndex - 1]});
        }
        event.stopPropagation();
        break;
      }
  }

  private orderedRoleInstances(): Roleinstancewithprops[]
  {
    const { perspective, sortOnHiddenProperty, sortAscending } = this.props;
    if (sortOnHiddenProperty === undefined && this.hasRankProperty())
    {
      return rankedInstances(perspective, ModelDependencies.sortedRoleIndex);
    }
    const instances = orderedRoleInstances(perspective);
    if (sortOnHiddenProperty !== undefined)
    {
      instances.sort((r1, r2) => {
        const value1 = parseInt(r1.propertyValues[sortOnHiddenProperty]?.values[0]);
        const value2 = parseInt(r2.propertyValues[sortOnHiddenProperty]?.values[0]);
        if (value1 < value2) return sortAscending ? -1 : 1;
        if (value1 > value2) return sortAscending ? 1 : -1;
        return 0;
      });
    }
    return instances;
  }

  private hasRankProperty(): boolean
  {
    return this.props.perspective.properties[ModelDependencies.sortedRoleIndex] !== undefined;
  }

  private canReorder(role: Roleinstancewithprops): boolean
  {
    const verbs = role.propertyValues[ModelDependencies.sortedRoleIndex]?.propertyVerbs ?? [];
    return this.props.sortOnHiddenProperty === undefined && this.hasRankProperty() &&
      verbs.includes("Consult") && verbs.includes("SetPropertyValue");
  }

  private async moveRow(roleId: string, target: number): Promise<void>
  {
    if (this.moving) return;
    this.moving = true;
    this.setState({ reordering: true, dropTarget: undefined });
    try
    {
      const proxy = await PDRproxy;
      const role = this.props.perspective.roleInstances[roleId];
      if (!role || !this.canReorder(role)) throw new Error("You cannot reorder this row.");
      const rank = rankForMove(this.orderedRoleInstances(), roleId, target, ModelDependencies.sortedRoleIndex);
      await proxy.setProperty(roleId as RoleInstanceT, ModelDependencies.sortedRoleIndex, rank as ValueT, this.props.perspective.userRoleType);
      this.setState({
        reorderAnnouncement: i18next.t("table_rank_moved", { ns: "preact", name: role.readableName, position: target + 1 })
      });
    }
    catch (error)
    {
      this.setState({ reorderAnnouncement: i18next.t("table_rank_failed", { ns: "preact" }) });
      const messaging = await UserMessagingPromise;
      messaging.addMessageForEndUser({
        title: i18next.t("table_rank_title", { ns: "preact" }),
        message: i18next.t("table_rank_failed", { ns: "preact" }),
        error: String(error)
      });
    }
    finally
    {
      this.moving = false;
      this.draggedRole = undefined;
      this.setState({ reordering: false, dropTarget: undefined });
    }
  }

  private dropRow(targetRole: string, before: boolean): void
  {
    if (!this.draggedRole || this.draggedRole === targetRole) return;
    const remaining = this.orderedRoleInstances().filter(role => role.roleId !== this.draggedRole);
    const target = remaining.findIndex(role => role.roleId === targetRole);
    if (target < 0) return;
    void this.moveRow(this.draggedRole, target + (before ? 0 : 1));
  }

  constructTable ()
  {
    const component = this,
      perspective = component.props.perspective;
    const weightsByProperty = new Map(
      (component.props.fieldConstraints ?? []).map(c => [c.propertyType.value as string, c.columnWeight])
    );
    const weighted = component.propertyNames.some(pn => weightsByProperty.get(pn) != null);
    const weights = component.propertyNames.map(pn => weightsByProperty.get(pn) ?? 1);
    const totalWeight = weights.reduce((sum, weight) => sum + weight, 0);
    const instances = this.orderedRoleInstances();
    const reorderable = instances.some(role => this.canReorder(role));
    return <Table
            key={perspective.id}
            responsive={!component.props.showAsAccordionItem}
            striped
            bordered
            hover
            size="sm"
            className={weighted ? "mb-0 weighted-columns" : "mb-0"}>
            {reorderable && <caption className="visually-hidden">
              <span role="status" aria-live="polite" aria-atomic="true">{component.state.reorderAnnouncement}</span>
            </caption>}
            {weighted && <colgroup>
              {reorderable && <col style={{ width: "6rem" }} />}
              {component.propertyNames.map((pn, index) =>
                <col key={pn} style={{ width: `${100 * weights[index] / totalWeight}%` }} />)}
            </colgroup>}
            <thead className={component.props.noColumnTitles ? "visually-hidden" : undefined}>
              <tr>
              {reorderable && <th><span className="visually-hidden">{i18next.t("table_rank_title", { ns: "preact" })}</span></th>}
              { component.propertyNames.map( pn =>
                <th key={pn}>
                  { (perspective.properties[pn]) ? perspective.properties[pn].displayName : null }
                </th>) }
              </tr>
            </thead>
            <tbody
              ref={component.eventDiv}
              onKeyDown={ component.handleKeyDown }
              aria-busy={component.state.reordering || undefined}
            >
              {
                instances.map( (role, index) =>
                  <TableRow
                    key={role.roleId}
                    roleinstance={role.roleId as RoleInstanceT}
                    isselected={ role.roleId == component.state.row }
                    myroletype={component.props.perspective.userRoleType}
                    column={component.state.column}
                    cardcolumn = {perspective.identifyingProperty}
                    roleRepresentation={component.getCardRepresentation(role)}
                    roleinstancewithprops={role}
                    perspective={component.props.perspective}
                    orderedProperties={component.orderedProperties}
                    showDetails={component.props.showDetails}
                    openContextOnClick={component.props.openContextOnClick}
                    typeAheadFillFromCandidates={component.props.typeAheadFillFromCandidates}
                    fieldConstraints={component.props.fieldConstraints}
                    reordering={reorderable ? {
                      enabled: component.canReorder(role) && !component.state.reordering,
                      canMoveUp: index > 0,
                      canMoveDown: index < instances.length - 1,
                      move: direction => { void component.moveRow(role.roleId, index + direction); },
                      dragStart: event => {
                        if (!component.canReorder(role) || component.moving) { event.preventDefault(); return; }
                        event.stopPropagation();
                        component.draggedRole = role.roleId;
                        event.dataTransfer.effectAllowed = "move";
                        event.dataTransfer.setData("application/x-perspectives-ranked-row", role.roleId);
                      },
                      dragEnd: () => { component.draggedRole = undefined; component.setState({ dropTarget: undefined }); },
                      dragOver: event => {
                        if (!component.draggedRole || component.moving) return;
                        event.preventDefault();
                        event.stopPropagation();
                        event.dataTransfer.dropEffect = "move";
                        const rect = event.currentTarget.getBoundingClientRect();
                        const before = event.clientY < rect.top + rect.height / 2;
                        component.setState({ dropTarget: { roleId: role.roleId, before } });
                      },
                      drop: event => {
                        if (!component.draggedRole) return;
                        event.preventDefault();
                        event.stopPropagation();
                        const rect = event.currentTarget.getBoundingClientRect();
                        component.dropRow(role.roleId, event.clientY < rect.top + rect.height / 2);
                      },
                      dropPosition: component.state.dropTarget?.roleId === role.roleId
                        ? (component.state.dropTarget.before ? "before" : "after") : undefined
                    } : undefined}
                    editCard={component.state.editCreatedRow === role.roleId}
                    onEditCardHandled={() => component.setState({ editCreatedRow: undefined })}
                    />)
              }
            </tbody>
          </Table>
  }

  render()
  {
    const component = this,
      perspective = component.props.perspective;
    if (component.stateIsComplete(["row", "contextMenuRole", "contextMenuPosition", "contextMenuVisible", "pendingCreatedRow", "editCreatedRow", "reordering", "reorderAnnouncement", "dropTarget"])) {
      const canAdd = !perspective.isCalculated &&
        (perspective.verbs.includes("Create") ||
         (perspective.roleKind == "ContextRole" && perspective.verbs.includes("CreateAndFill"))) &&
        // Hide plus button for functional roles (max one instance) when an instance already exists
        !(perspective.isFunctional && Object.keys(perspective.roleInstances).length > 0);

      return (
        component.props.showAsAccordionItem ?
          <Accordion.Item eventKey={perspective.roleType} key={perspective.id}>
            <Accordion.Header
              className={`py-1 ${component.props.helpModeActive ? 'help-target-active' : ''}`}
              onClickCapture={(event) => {
                if (!component.props.helpModeActive || !component.props.onHelpTarget) return;
                if ((event.target as HTMLElement).closest('.accordion-actions')) return;
                event.preventDefault();
                event.stopPropagation();
                const anchor = (event.target as HTMLElement).closest('.accordion-button') as HTMLElement | null;
                component.props.onHelpTarget(perspective, anchor ?? event.currentTarget);
              }}
            >
              <div className="d-flex align-items-center w-100" style={{ minWidth: 0 }}>
                <span
                  className="flex-grow-1 text-truncate"
                  style={{ minWidth: 0 }}
                  title={perspective.displayName}
                >
                  {perspective.displayName}
                </span>
                {canAdd && (
                  <div
                    className="d-flex align-items-center ms-2 accordion-actions" /* reuse class for potential styling */
                    ref={component.addControl}
                    onClick={(e) => e.stopPropagation()}
                    onMouseDown={(e) => e.stopPropagation()}
                  >
                    <AppContext.Consumer>
                      {({ roleOnClipboard, systemExternalRole }) =>
                        <TableItemContextMenuWithOpen
                          eventKey={perspective.roleType}
                          perspective={perspective}
                          roleinstance={component.state.row}
                          roleOnClipboard={roleOnClipboard}
                          systemExternalRole={systemExternalRole}
                          mode="addOnly"
                          onCreated={row => component.setState({ pendingCreatedRow: row })}
                        />
                      }
                    </AppContext.Consumer>
                  </div>
                )}
              </div>
            </Accordion.Header>

            <Accordion.Body>
              {component.constructTable()}
            </Accordion.Body>
            <RowContextMenu
              visible={component.state.contextMenuVisible}
              position={component.state.contextMenuPosition}
              perspective={perspective}
              roleId={component.state.contextMenuRole}
                onRequestClose={() => {
                  component.setState({
                    contextMenuVisible: false,
                    contextMenuRole: undefined,
                    contextMenuPosition: undefined
                  });
                }}
            />
          </Accordion.Item>
          :
          // Rest of your existing code for non-accordion view
          (<>
            {component.constructTable()}
            {component.props.showcontrolsandcaption !== false ? 
              <div ref={component.addControl}><TableControls
                perspective={perspective}
                selectedroleinstance={component.state.row}
                onCreated={row => component.setState({ pendingCreatedRow: row })}
              /></div>
              : 
              null}
            <RowContextMenu
              visible={component.state.contextMenuVisible}
              position={component.state.contextMenuPosition}
              perspective={perspective}
              roleId={component.state.contextMenuRole}
              onRequestClose={() => {
                component.setState({
                  contextMenuVisible: false,
                  contextMenuRole: undefined,
                  contextMenuPosition: undefined
                });
              }}
            />
          </>))
      } else {
        return null;
      }
  }
}

