# -*- coding: utf-8 -*-

# Copyright (C) 2026 Tomáš Cerha <t.cerha@gmail.com>
#
# This program is free software; you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation; either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

"""Web version of Pytis Demo (a Wiking application).

The specifications of the wx application (from `pytis.demo.misc` and
`pytis.demo.cb`) are published on the web without any changes, so the web
forms may be compared with the wx forms.  Wiking creates the modules for them
automatically (see `wiking.DefaultModule`), because `pytis.demo` is named in
`search_modules`.  The modules have the same names as the specifications,
such as 'misc.Invoices', so the references between the specifications
(codebooks, bindings, nested rows) work on the web just as in the wx
application.  This module only defines the application (its menu and URI
mapping), the default behavior of the automatically created modules and the
modules which only exist on the web.

The database is the database of the wx Pytis Demo.  To run the application,
configure a Wiking site with the following options:

    dbname = 'pytis-demo'
    search_modules = ('pytis.demo.web', 'pytis.demo', 'wiking')

"""

import wiking
import pytis.data as pd
import pytis.dbdefs.demo
from pytis.presentation import Field, computer, Editable, SelectionType, CbComputer
from pytis.util import translations

_ = translations('pytis-demo')


@wiking.overrides(wiking.Application)
class Application(wiking.Application):

    _MAPPING = dict(
        wiking.Application._MAPPING,
        invoices='misc.Invoices',
        customers='misc.Customers',
        countries='cb.Countries',
        continents='cb.Continents',
        **{'runtime-filters': 'RuntimeFilterDemo'}
    )

    def site_title(self, req):
        return _("Pytis Demo")

    def languages(self):
        return ['en', 'cs']

    def menu(self, req):
        return [wiking.MenuItem(uri, wiking.module(modname).title())
                for uri, modname in self._MAPPING.items()
                if not uri.startswith('_') and '.' not in uri]


@wiking.overrides(wiking.DefaultModule)
class DefaultModule(wiking.DefaultModule):
    """Base class of the demo modules (everything is allowed to everyone)."""

    def _authorized(self, req, action, **kwargs):
        return True


class RuntimeFilterDemo(DefaultModule):
    """Demonstration of runtime filters and few other AJAX form features.

    This module serves as an example of dynamic form features on the web
    (through AJAX).  The specification of computers, editability and runtime
    filters is just the same as in the fat client application.  This way the
    web forms gain nearly all the comfort we have in the fat client.

    This module doesn't exist in the fat client application, so its
    specification is defined directly here just for the web.

    """
    class Spec(wiking.Specification):
        title = _("Runtime filters")
        table = pytis.dbdefs.demo.RuntimeFilterDemo

        def fields(self):
            return (
                Field('id'),
                Field('continent', _("Continent"), width=3, codebook='cb.Continents',
                      selection_type=SelectionType.RADIO, not_null=True,
                      descr=_("Select continent to limit country selection below to "
                              "given continent.")),
                Field('country', _("Country"),
                      codebook='cb.Countries', selection_type=SelectionType.CHOICE,
                      runtime_filter=computer(self._country_filter), not_null=True,
                      editable=computer(lambda r, continent: continent is not None),
                      descr=_("Select the country. Use the radio buttons above to limit the "
                              "available options to countries of given continent.")),
                Field('filter', _("Customer filter"), type=pd.String(), default='*', virtual=True,
                      descr=_("Enter a wildcard expression to filter only matching customers "
                              "in the codebook field below.")),
                Field('customer_id', _("Customer"),
                      codebook='misc.Customers', display='name', not_null=True,
                      runtime_filter=computer(self._customer_filter),
                      descr=_("Select the customer.  Only the customers of the selected "
                              "country matching the filter above are available.  The sample "
                              "customers are only from some countries, so the list is empty "
                              "for the other countries.")),
                Field('email', _("E-mail"), type=pd.String(), editable=Editable.NEVER,
                      virtual=True, computer=CbComputer('customer_id', 'email')),
                Field('kind', _("Customer kind"), type=pd.String(), editable=Editable.NEVER,
                      virtual=True,
                      computer=computer(self._kind),
                      enumerator=pd.FixedEnumerator(('company', 'person')), not_null=True,
                      display=lambda x: {'company': _("Company with VAT ID"),
                                         'person': _("Person")}.get(x, x),
                      selection_type=SelectionType.RADIO),
            )
        layout = ('continent', 'country', 'filter', 'customer_id', 'email', 'kind')

        def _country_filter(self, row, continent):
            if continent:
                return pd.EQ('continent', pd.Value(pd.String(), continent.upper()))
            else:
                return None

        def _customer_filter(self, row, country, filter):
            condition = pd.WM('name', pd.WMValue(pd.String(), filter or '*'), ignore_case=True)
            if country:
                condition = pd.AND(condition, pd.EQ('country', pd.sval(country)))
            return condition

        def _kind(self, row, customer_id):
            if customer_id is None:
                return None
            vat_id = row.cb_value('customer_id', 'vat_id')
            return 'company' if vat_id and vat_id.value() else 'person'
