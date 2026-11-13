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

The Wiking modules defined here use the same specifications as the wx
application (from 'pytis.demo.misc' and 'pytis.demo.cb'), so the web forms
may be compared with the wx forms.  The specifications only refer to the
related specifications (codebooks, bindings, nested rows) by the names of
the Wiking modules instead of the names of the wx specifications (see the
class attributes, such as '_customers', overridden below).

The database is the database of the wx Pytis Demo.  To run the application,
configure a Wiking site with the following options:

    dbname = 'pytis-demo'
    modules = ('pytis.demo.web', 'wiking')

"""

import wiking
import pytis.data as pd
import pytis.demo.cb
import pytis.demo.misc
from pytis.presentation import Field, computer, Editable, SelectionType, CbComputer
from pytis.util import translations

_ = translations('pytis-demo')


class Application(wiking.Application):

    _MAPPING = dict(
        wiking.Application._MAPPING,
        invoices='Invoices',
        customers='Customers',
        countries='Countries',
        continents='Continents',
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


class DemoModule(wiking.PytisModule):
    """Base class of the demo modules (everything is allowed to everyone)."""

    def _authorized(self, req, action, **kwargs):
        return True


class Continents(DemoModule):

    class Spec(wiking.Specification, pytis.demo.cb.Continents):
        _countries = 'Countries'

        def bindings(self):
            # Only the bindings to the modules available on the web.
            return [b for b in super().bindings() if b.name() == 'Countries']


class Countries(DemoModule):

    class Spec(wiking.Specification, pytis.demo.cb.Countries):
        _continents = 'Continents'


class Customers(DemoModule):

    class Spec(wiking.Specification, pytis.demo.misc.Customers):
        _countries = 'Countries'
        _invoices = 'Invoices'


class Invoices(DemoModule):
    """Invoices with their items edited as nested rows (see 'misc.Invoices')."""

    class Spec(wiking.Specification, pytis.demo.misc.Invoices):
        _customers = 'Customers'
        _items = 'InvoiceItems'

        def _customize_fields(self, fields):
            super()._customize_fields(fields)
            # The list selection is not supported by web forms.
            fields.modify('customer_id', selection_type=SelectionType.CHOICE)

        def bindings(self):
            # Bindings with generated content are not supported on the web.
            return [b for b in super().bindings() if b.name()]


class InvoiceItems(DemoModule):

    class Spec(wiking.Specification, pytis.demo.misc.InvoiceItems):
        _invoices = 'Invoices'


class RuntimeFilterDemo(DemoModule):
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

        def fields(self):
            return (
                Field('id'),
                Field('continent', _("Continent"), width=3, codebook='Continents',
                      selection_type=SelectionType.RADIO, not_null=True,
                      descr=_("Select continent to limit country selection below to "
                              "given continent.")),
                Field('country', _("Country"),
                      codebook='Countries', selection_type=SelectionType.CHOICE,
                      runtime_filter=computer(self._country_filter), not_null=True,
                      editable=computer(lambda r, continent: continent is not None),
                      descr=_("Select the country. Use the radio buttons above to limit the "
                              "available options to countries of given continent.")),
                Field('filter', _("Customer filter"), default='*', virtual=True,
                      descr=_("Enter a wildcard expression to filter only matching customers "
                              "in the codebook field below.")),
                Field('customer_id', _("Customer"),
                      codebook='Customers', display='name', not_null=True,
                      runtime_filter=computer(self._customer_filter),
                      descr=_("Select the customer.  Only the customers of the selected "
                              "country matching the filter above are available.  The sample "
                              "customers are only from some countries, so the list is empty "
                              "for the other countries.")),
                Field('email', _("E-mail"), editable=Editable.NEVER, virtual=True,
                      computer=CbComputer('customer_id', 'email')),
                Field('kind', _("Customer kind"), editable=Editable.NEVER, virtual=True,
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
