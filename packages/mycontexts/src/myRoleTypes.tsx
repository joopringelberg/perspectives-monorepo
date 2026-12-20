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

import * as React from "react";
import { PDRproxy, RoleInstanceT, UserRoleType, RoleType } from 'perspectives-proxy';
import {AppContext, UserMessagingPromise, PerspectivesComponent} from "perspectives-react";
import i18next from "i18next";
import { Dropdown, Table } from "react-bootstrap";

interface MyRoleTypesProps
{
  externalRoleId: RoleInstanceT;
  title: string;
  currentroletype: RoleType;
  presentation?: 'table' | 'dropdown';
}

interface MyRoleTypesState
{
  myRoleTypes: Record<UserRoleType, string>;
  loading: boolean;
  failed: boolean;
}

export class MyRoleTypes extends PerspectivesComponent<MyRoleTypesProps, MyRoleTypesState>
{
  constructor( props: MyRoleTypesProps )
  {
    super( props);
    this.state = {myRoleTypes: {}, loading: true, failed: false};
  }

  private requestId = 0;

  componentDidMount()
  {
    this.loadRoleTypes();
  }

  componentWillUnmount()
  {
    this.requestId++;
    super.componentWillUnmount();
  }

  loadRoleTypes()
  {
    const requestId = ++this.requestId;
    const { externalRoleId, title } = this.props;
    this.setState({myRoleTypes: {}, loading: true, failed: false});
    PDRproxy.then(pproxy => pproxy.getAllMyRoleTypes(externalRoleId))
      .then(myRoleTypes => {
        if (requestId === this.requestId) this.setState({myRoleTypes, loading: false});
      })
      .catch(e => {
        if (requestId !== this.requestId) return;
        this.setState({loading: false, failed: true});
        UserMessagingPromise.then(um =>
          um.addMessageForEndUser(
            { title: i18next.t("app_myroletypes_title", { ns: 'mycontexts' })
            , message: i18next.t("app_myroletypes_message", {context: title, ns: 'mycontexts'})
            , error: e.toString()
          }));
      });
  }

  handleSelect(userRoleType: UserRoleType)
  {
      PDRproxy
        .then( pproxy => pproxy.setPreferredUserRoleType( this.props.externalRoleId, userRoleType) )
        .catch(e => UserMessagingPromise.then( um => 
          um.addMessageForEndUser(
            { title: i18next.t("setMyRoleTypes_title", { ns: 'mycontexts' }) 
            , message: i18next.t("setMyRoleTypes_message", {preferredType: userRoleType, ns: 'mycontexts'})
            , error: e.toString()
          })));
  }

  // Reset the user role types when we've got another role.
  componentDidUpdate(prevProps : MyRoleTypesProps )
  {
    if (this.props.externalRoleId !== prevProps.externalRoleId )
    {
      this.loadRoleTypes();
    }
  }

  render()
  {
    if (this.props.presentation === 'dropdown') {
      if (this.state.loading) {
        return <Dropdown.ItemText>{i18next.t("findContext_loading", {ns: 'mycontexts'})}</Dropdown.ItemText>;
      }
      if (this.state.failed) {
        return <Dropdown.ItemText>{i18next.t("app_myroletypes_message", {context: this.props.title, ns: 'mycontexts'})}</Dropdown.ItemText>;
      }
      if (Object.keys(this.state.myRoleTypes).length === 0) {
        return <Dropdown.ItemText>{i18next.t("myroles_empty", {ns: 'mycontexts'})}</Dropdown.ItemText>;
      }
      return <>
        {Object.keys(this.state.myRoleTypes).map((rt: UserRoleType) =>
          <Dropdown.Item key={rt} onClick={() => this.handleSelect(rt)} active={rt === this.props.currentroletype} aria-current={rt === this.props.currentroletype ? 'true' : undefined}>
            {this.state.myRoleTypes[rt]}
            {rt === this.props.currentroletype ? <i className="bi bi-check ms-2" aria-hidden="true" /> : null}
          </Dropdown.Item>
        )}
      </>;
    }
    // build a table.
    // Add an onclickhandler to the table. Handle it to set the current user role type.
    return  <Table striped bordered hover>
              <thead>
                <tr>
                  <th>Choose role type</th>
                </tr>
              </thead>
              <tbody>
                {
                  Object.keys( this.state.myRoleTypes ).map(
                    (rt: UserRoleType) =>
                    {
                      return  <tr key={rt} onClick={() => this.handleSelect(rt)}>
                                <td>{ this.state.myRoleTypes[rt] } { rt === this.props.currentroletype ? <i className="bi bi-check text-success"></i> : null }</td>
                              </tr>;
                    })
                }
              </tbody>
            </Table>
  }
}

MyRoleTypes.contextType = AppContext;

