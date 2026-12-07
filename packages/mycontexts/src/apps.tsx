import React, { } from "react";
import { PDRproxy, RoleInstanceT, Perspective } from "perspectives-proxy";
import { ModelDependencies, PerspectivesComponent, PerspectiveTable } from "perspectives-react";

interface AppsProps {
  systemuser: RoleInstanceT;
}

interface AppsState {
  perspective: Perspective | undefined;
}

export class Apps extends PerspectivesComponent<AppsProps, AppsState> {
  constructor(props: AppsProps) {
    super(props);
    this.state = { perspective: undefined };
  }

  componentDidMount() {
    const component = this;
    PDRproxy.then((PDRproxy) => {
      PDRproxy.getPerspective( this.props.systemuser, ModelDependencies.apps , (perspectives: Perspective[]) => {
        component.setState({ perspective: perspectives[0] });
      });
    })
  }

  render() {
    if (this.state.perspective === undefined) {
      return null;
    }
    else {
      // We have a perspective, produce a form.
      return <PerspectiveTable perspective={this.state.perspective} showcontrolsandcaption={false} openContextOnClick/>;
    }
  }
}