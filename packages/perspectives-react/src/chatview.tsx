import React from "react";
import { FontAwesomeIcon } from "@fortawesome/react-fontawesome";
import { faPaperPlane } from "@fortawesome/free-solid-svg-icons/faPaperPlane";

interface MessageListProps {
  children: React.ReactNode;
  label: string;
}

export class ChatMessageList extends React.Component<MessageListProps> {
  private list = React.createRef<HTMLDivElement>();
  private content = React.createRef<HTMLDivElement>();
  private following = true;
  private observer?: ResizeObserver;

  private scrollToBottom = () => {
    const list = this.list.current;
    if (list) list.scrollTop = list.scrollHeight;
  };

  private onScroll = () => {
    const list = this.list.current;
    if (list) {
      this.following = list.scrollHeight - list.scrollTop - list.clientHeight <= 2;
    }
  };

  componentDidMount() {
    this.scrollToBottom();
    if (typeof ResizeObserver !== "undefined") {
      this.observer = new ResizeObserver(() => {
        if (this.following) this.scrollToBottom();
      });
      if (this.list.current) this.observer.observe(this.list.current);
      if (this.content.current) this.observer.observe(this.content.current);
    }
  }

  getSnapshotBeforeUpdate() {
    return this.following;
  }

  componentDidUpdate(_prevProps: MessageListProps, _prevState: unknown, wasFollowing: boolean) {
    if (wasFollowing) this.scrollToBottom();
  }

  componentWillUnmount() {
    this.observer?.disconnect();
  }

  render() {
    return (
      <div className="p-chat__messages" ref={this.list} onScroll={this.onScroll}
        role="region" aria-label={this.props.label} tabIndex={0}>
        <div ref={this.content}>{this.props.children}</div>
      </div>
    );
  }
}

interface ComposerProps {
  onSend: (payload: string) => void;
  placeholder: string;
  sendLabel: string;
}

interface ComposerState {
  hasText: boolean;
}

export class ChatComposer extends React.Component<ComposerProps, ComposerState> {
  private editor = React.createRef<HTMLDivElement>();
  state: ComposerState = { hasText: false };

  private send = () => {
    const editor = this.editor.current;
    if (!editor || !editor.textContent?.length) return;
    const payload = editor.innerHTML;
    editor.innerHTML = "";
    this.setState({ hasText: false });
    this.props.onSend(payload);
    editor.focus();
  };

  private onKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
    if (event.key === "Enter" && !event.shiftKey && !event.nativeEvent.isComposing) {
      event.preventDefault();
      this.send();
    }
  };

  render() {
    return (
      <div className="p-chat__composer">
        <div className="p-chat__editor" ref={this.editor} contentEditable
          role="textbox" aria-multiline="true" aria-label={this.props.placeholder}
          data-placeholder={this.props.placeholder}
          onInput={event => this.setState({ hasText: !!event.currentTarget.textContent?.length })}
          onKeyDown={this.onKeyDown} />
        <button type="button" className="p-chat__button" aria-label={this.props.sendLabel}
          title={this.props.sendLabel} disabled={!this.state.hasText} onClick={this.send}>
          <FontAwesomeIcon icon={faPaperPlane} />
        </button>
      </div>
    );
  }
}
