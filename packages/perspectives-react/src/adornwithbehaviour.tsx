import { ContextInstanceT, PropertyType, RoleInstanceT, RoleType } from "perspectives-proxy";
import React, { createRef } from "react";
import { Button, Modal } from "react-bootstrap";
import i18next from "i18next";
import { PSRol, PSRolType } from "./reactcontexts";
import { BehaviourAdder, BehaviourComponentProps, CardProperties, InnerCardProperties } from "./cardbehaviour";
import { ComponentProps } from "react";

/*
  Do not use this component to add behaviour to a Card.
  Instead, use the AdorningComponentWrapper component.
  This component is used by the AdorningComponentWrapper component.
*/
// Extend HTMLElement to include optional __swipeCleanup property
interface HTMLElementWithSwipeCleanup extends HTMLElement {
    __swipeCleanup?: () => void;
  }

export interface AdornWithBehaviourProps extends CardProperties, BehaviourComponentProps {
  addedBehaviour: BehaviourAdder[];
  Card: React.ComponentType<InnerCardProperties>;
  externalRef?: React.RefObject<HTMLElement>;
}

interface PendingRemoval {
  message: string;
  contextinstance: ContextInstanceT;
  rolinstance?: RoleInstanceT;
  remove: () => Promise<void>;
}

export class AdornWithBehaviour extends React.Component<AdornWithBehaviourProps, { showRemovalConfirmation: boolean }>
{
  prevRef?: HTMLElement | null;
  addedBehaviour: string[];
  private pendingRemoval?: PendingRemoval;
  declare context: PSRolType;
  static contextType = PSRol
  // This reference will point to the div element that wraps the Card component. 
  // It will have all behaviour handlers.
  // It will also receive focus.
  ref: React.RefObject<HTMLElementWithSwipeCleanup | null>;
  
  constructor(props: AdornWithBehaviourProps) {
    super(props);
    this.addedBehaviour = [];
    this.state = { showRemovalConfirmation: false };
    if (props.externalRef){
      this.ref = props.externalRef;
    }
    else {
      this.ref = createRef();
    }
  }

  componentDidMount() {
    const component = this;
    const domEl = this.ref.current as HTMLElement;
    // Save for componentDidUpdate, so we can see if we need to re-establish behaviour.
    component.prevRef = domEl;
    // Add behaviour to the div DOM element.
    if (domEl) 
      {
        this.props.addedBehaviour.forEach(behaviour => behaviour(domEl!, this, component.props.title));
      }
  }

  componentWillUnmount(): void {
    if (this.ref.current?.__swipeCleanup) {
      // If the element has a swipe cleanup function, call it.
      this.ref.current.__swipeCleanup();
    }
  }

  componentDidUpdate() {
    const component = this;
    if (this.pendingRemoval && !this.isRemovalTargetCurrent(this.pendingRemoval)) {
      this.cancelRemoval();
    }
    const domEl = this.ref.current;
    if (component.prevRef !== domEl) {
      // Do behaviour again.
      if (domEl)
      {
        this.props.addedBehaviour.forEach(behaviour => behaviour(domEl!, this, component.props.title));
      }
    }
  }

  private isRemovalTargetCurrent(pending: PendingRemoval): boolean {
    return pending.contextinstance === this.context.contextinstance
      && pending.rolinstance === this.context.rolinstance;
  }

  requestRemovalConfirmation = (message: string, remove: () => Promise<void>) => {
    if (this.pendingRemoval) return;
    this.pendingRemoval = {
      message,
      remove,
      contextinstance: this.context.contextinstance,
      rolinstance: this.context.rolinstance
    };
    this.setState({ showRemovalConfirmation: true });
  };

  private cancelRemoval = () => {
    this.pendingRemoval = undefined;
    this.setState({ showRemovalConfirmation: false });
  };

  private confirmRemoval = () => {
    const pending = this.pendingRemoval;
    this.pendingRemoval = undefined;
    this.setState({ showRemovalConfirmation: false }, () => {
      if (pending && this.isRemovalTargetCurrent(pending)) {
        void pending.remove();
      }
    });
  };

  render() {
    const component = this;
    const confirmationMessage = this.pendingRemoval?.message ?? "";
    return (
      <>
        <div ref={component.ref as React.RefObject<HTMLDivElement>}
          // This might be a handler added in the context of a perspectives table.
          onClick={this.props.onClick}
          tabIndex={this.props.tabIndex}
        >
          <this.props.Card
            title={this.props.title}
            aria-label={this.props["aria-label"]}
            className={this.props.className}
            type={this.props.type}
            minLines={this.props.minLines}
            maxLines={this.props.maxLines}
          />
        </div>
        {this.state.showRemovalConfirmation && (
          <Modal
            show
            onHide={this.cancelRemoval}
            backdrop="static"
            size="sm"
            animation={false}
            aria-label={confirmationMessage}
          >
            <Modal.Header closeButton closeLabel={i18next.t("remove_confirmation_cancel", { ns: "preact" })}>
              <Modal.Title>{confirmationMessage}</Modal.Title>
            </Modal.Header>
            <Modal.Footer>
              <Button variant="secondary" autoFocus onClick={this.cancelRemoval}>
                {i18next.t("remove_confirmation_cancel", { ns: "preact" })}
              </Button>
              <Button variant="danger" onClick={this.confirmRemoval}>
                {i18next.t("remove_confirmation_remove", { ns: "preact" })}
              </Button>
            </Modal.Footer>
          </Modal>
        )}
      </>
    );
  }
}