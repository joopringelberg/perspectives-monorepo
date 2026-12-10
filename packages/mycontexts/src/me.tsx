import React, { } from "react";
import { FIREANDFORGET, PDRproxy, RoleInstanceT, Perspective, PropertyType } from "perspectives-proxy";
import { i18next, ModelDependencies, PerspectiveBasedForm, PerspectivesComponent, UserMessagingPromise } from "perspectives-react";

interface MeProps {
  systemuser: RoleInstanceT;
}

interface MeState {
  perspective: Perspective | undefined;
}

export class Me extends PerspectivesComponent<MeProps, MeState> {
  constructor(props: MeProps) {
    super(props);
    this.state = { perspective: undefined
    };
  }

  componentDidMount() {
    return PDRproxy.then(async proxy => {
      const identity = await new Promise<RoleInstanceT>((resolve, reject) => {
        proxy.getBinding(this.props.systemuser, bindings => {
          if (bindings[0]) resolve(bindings[0]);
          else reject(new Error("Cannot edit identity: the System User has no identity binding."));
        }, FIREANDFORGET, reject).catch(reject);
      });
      if (!this.__mounted__) return;
      return this.addUnsubscriber(
        proxy.getPerspectiveForUser(identity, ModelDependencies.socialEnvironmentMe, ModelDependencies.socialEnvironmentMe, perspectives => {
          this.setState({ perspective: perspectives[0] });
        })
      );
    }).catch(error => UserMessagingPromise.then(um => um.addMessageForEndUser({
      title: i18next.t("userMessagingPanel_title", { ns: "mycontexts" }),
      message: i18next.t("userMessagingPanel_message", { ns: "mycontexts", warning: String(error) })
    })));
  }

  render() {
    if (this.state.perspective === undefined) {
      return null;
    }
    else {
      const properties: Perspective["properties"] = {};
      for (const name of [ModelDependencies.firstName, ModelDependencies.lastName]) {
        const property = this.state.perspective.properties[name];
        if (property) properties[name] = property;
      }
      const perspective = { ...this.state.perspective, properties };
      return <PerspectiveBasedForm perspective={perspective} cardtitle={"" as PropertyType} showControls={false}/>;
    }
  }
}