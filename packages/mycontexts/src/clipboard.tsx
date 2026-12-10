import * as React from "react";
import { ModelDependencies, PerspectivesComponent, PerspectiveTable } from "perspectives-react";
import { PDRproxy, RoleInstanceT, Perspective, PropertyType } from "perspectives-proxy";

interface ClipboardProps {
  systemuser: RoleInstanceT;
}

interface ClipboardState {
  perspective: Perspective | undefined;
}
export class Clipboard extends PerspectivesComponent<ClipboardProps, ClipboardState> {
  constructor(props: ClipboardProps) {
    super(props);
    this.state = { perspective: undefined };
  }

  componentDidMount(): void {
    const component = this;
    PDRproxy.then( pproxy => {
      pproxy.getPerspectiveForUser( this.props.systemuser, ModelDependencies.itemsOnClipboard, ModelDependencies.WWWUser, (perspectives: Perspective[]) => {
          component.setState({ perspective: perspectives[0] });
        });
      })
  }

  render() {
    if (this.state.perspective === undefined) {
      return null;
    }
    else {
      const properties = { ...this.state.perspective.properties };
      delete properties[ModelDependencies.itemOnClipboardClipboardData];
      return <PerspectiveTable perspective={{ ...this.state.perspective, properties }} showcontrolsandcaption={false}/>;
    }
  }

}