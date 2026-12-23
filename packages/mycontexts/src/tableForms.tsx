import * as React from "react";
const { Component } = React;
import { ContextInstanceT, FormElementDef, Perspective, TableFormDef } from "perspectives-proxy";
import { buildForm, buildMarkDown, buildTable } from "perspectives-react";
import { Accordion } from "react-bootstrap";
import MSComponent, { SlidingPanelContentProps } from "./mscomponent";
import { HelpModeContext } from "./helpTypes";

interface TableFormsProps {
  contextInstance: ContextInstanceT;
  screenelements: TableFormDef[];
  showTablesAndForm: boolean;
}

interface TableFormsState {
  activeKeys: string[];
}

export class TableForms extends Component<TableFormsProps, TableFormsState> {
  state: TableFormsState = { activeKeys: ["0"] };

  componentDidUpdate(prevProps: TableFormsProps) {
    if (prevProps.contextInstance !== this.props.contextInstance) return;
    const belongsToContext = ({ table }: TableFormDef) =>
      table.widgetCommonFields.perspective.contextInstance === this.props.contextInstance;
    if (!prevProps.screenelements.every(belongsToContext) || !this.props.screenelements.every(belongsToContext)) return;

    const previousPerspectives = new Map(
      prevProps.screenelements.map(({ table }) => {
        const perspective = table.widgetCommonFields.perspective;
        return [perspective.id, perspective] as const;
      })
    );
    const added = this.props.screenelements.filter(({ table }) => {
      const perspective = table.widgetCommonFields.perspective;
      const previous = previousPerspectives.get(perspective.id);
      return Object.keys(perspective.roleInstances).some(
        roleId => !previous || !Object.hasOwn(previous.roleInstances, roleId)
      );
    });
    const addedKeys = added.map(({ table }) => table.widgetCommonFields.perspective.roleType);
    if (addedKeys.some(key => !this.state.activeKeys.includes(key))) {
      this.setState(state => ({ activeKeys: [...new Set([...state.activeKeys, ...addedKeys])] }));
    }
  }

  private selectAccordion = (activeKey: string | string[] | null | undefined) => {
    const activeKeys = Array.isArray(activeKey) ? activeKey : activeKey ? [activeKey] : [];
    this.setState(state => {
      const opened = activeKeys.find(key => !state.activeKeys.includes(key));
      return { activeKeys: opened ? [opened] : activeKeys };
    });
  };

  render() {
    const forms = this.props.screenelements.map(({ form }) => form);
    if (forms.length > 0) {
      return (
        <MSComponent 
          isMobile={!this.props.showTablesAndForm} 
          className='bg-light-subtle'
        >
          <HelpModeContext.Consumer>
            {help => (
              <Accordion alwaysOpen activeKey={this.state.activeKeys} onSelect={this.selectAccordion} flush>
                {this.props.screenelements.map(({markdown, table}, index) => {
                  const perspective = table.widgetCommonFields.perspective;
                  const openRoleHelp = (targetPerspective: Perspective, anchor: HTMLElement) => help.openHelp({
                    target: {
                      kind: 'role',
                      contextInstance: targetPerspective.contextInstance,
                      contextType: targetPerspective.contextType,
                      userRoleType: targetPerspective.userRoleType,
                      roleType: targetPerspective.roleType,
                      perspectiveId: targetPerspective.id,
                      label: targetPerspective.displayName,
                    },
                    anchorRect: anchor.getBoundingClientRect(),
                    triggerElement: anchor,
                  });

                  return (
                    <div key={index} className="markdown">
                      {markdown.map((md, markdownIndex) => <div key={markdownIndex}>{buildMarkDown(perspective.contextInstance, perspective.userRoleType, md)}</div>)}
                      {buildTable(table, false, true, this.props.showTablesAndForm, help.active, openRoleHelp)}
                    </div>
                  );
                })}
              </Accordion>
            )}
          </HelpModeContext.Consumer>
          <SelectedForm forms={forms} />
      </MSComponent>)
    }
  }
}

interface SelectedFormProps extends SlidingPanelContentProps {
  forms: FormElementDef[];
}

const SelectedForm: React.FC<SelectedFormProps> = ({ forms, selectedRoleInstance, selectedRoleType }) => {
  if (selectedRoleType && selectedRoleInstance)
  {
    const theForm = forms.find(form => form.widgetCommonFields.perspective.roleType === selectedRoleType);
    if (theForm === undefined) {
      // console.error(`No form found for role type ${selectedRoleType}`);
      return null;
    } else {
      return <>
        <h3 className="column-heading mt-2">{theForm.widgetCommonFields.perspective.displayName}</h3>
        { buildForm(theForm, false, selectedRoleInstance) }
        </>;
    }
  }
};
