# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2007-2017 OUI Technology Ltd.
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
# along with this program; if not, write to the Free Software
# Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA.

from __future__ import unicode_literals
from __future__ import print_function

import datetime
import decimal
import io

import pytis.data
import pytis.data as pd
import pytis.output
import pytis.presentation as pp
import pytis.extensions
import lcg

from pytis.api import app
from pytis.util import nextval, translations
from pytis.presentation import (
    Specification, Field, FieldSet, HGroup, PostProcess,
    once, TabGroup, Binding, CbComputer, computer, procedure,
    SelectionType, Action, QueryFields, PrintAction
)
from pytis.output import PrintSpecification
import pytis.dbdefs.demo as dbdefs

_ = translations('pytis-demo')


class InputFields(Specification):
    """Demonstration of most available input field types.

    This example shows:

    1. "Basic fields", such as textual, numeric or date entries where the value
      is only limited by the field data type,

    2. "Range fields", where you enter the lower and the upper bounds of a
      range into two basic fields,

    3. "Enumeration fields", where the value is additionally limited to a
      certain set of available values from which the user selects (typically
      used to represent 1: N database relations).

    4. "Nested rows", where a variable number of rows of other fields is
      edited within the record (typically used to edit the related records of
      1:N relations together with the main record, such as invoice items).

    By "enumeration" we understand the set of valid values for a particular
    field.  This set of values is provided by an "enumerator" bound to the
    field's data type.  A simple enumerator may provide a fixed set of values
    defined in the specification, but the most typical usage is an enumerator
    bound to a data object.  This makes the enumeration user editable as any
    other data view of a Pytis application.  This type of enumeration is called
    a "Codebook".  Any Pytis specification may be used as a codebook.  This
    demo, for example, defines the codebooks of countries and continents.  See
    their specifications in the file `cb.py` for more details.

    There are several kinds of enumeration fields.  The kind used for a
    particular field is determined by `selection_type` in field specification.
    The default is the "Codebook" field.  Other representations may use radio
    boxes, choices or other kinds of selections.  This demo shows how different
    selection types behave.

    Using `pytis.data.RestrictedMemData` as the data object class (specified by
    the attribute `data_cls`) makes it possible to create a specification, which
    is not bound to any database table.  The data object doesn't hold any data,
    but otherwise it acts as any other data object. This can be useful for
    example when you want to get some more complicated user input.  A form on
    top of a virtual specification can be used as a dialog, but allows the full
    power of pytis forms.  Form values can be retrieved as its return value.

    The following differences apply:

    * Since it is not possible to determine field data types automatically
      from the data specification (or database introspection), the default type
      is always `pytis.data.String`.

    * If you need to pass a codebook type (it is different from
      `pytis.data.String`), you will also need to pass all its constructor
      arguments, including `enumerator`.  This makes it quite difficult, since
      you can't rely on automatic enumerator construction based on the
      `codebook` argument.

    Except for the restrictions mentioned above, everything else works just the
    same, so all the features used in this specification can be used generally
    in all pytis specifications.

    Virtual data objects can still have relations with other (non virtual) data
    objects, such as codebooks.

    """

    class _Fruits(pp.Enumeration):
        """Static enumeration of fruits (inner values and their UI labels)."""
        enumeration = (
            ('apples', _('Apples')),
            ('bananas', _('Bananas')),
            ('oranges', _('Oranges')),
        )

    class _VatRates(pp.Enumeration):
        """Static enumeration of VAT rates in percents."""
        enumeration = (
            (15, '15 %'),
            (21, '21 %'),
        )
        default = 21

    public = True
    title = _("Enumeration fields")
    data_cls = pd.RestrictedMemData

    def fields(self):
        return (
            # Basic fields
            Field('text', _("Text"), type=pd.String(maxlen=50), width=30,
                  editable=computer(self._editable)),
            Field('completion', _("Completion"), type=pd.String(maxlen=20),
                  editable=computer(self._editable),
                  completer=('John', 'Jane', 'Joe', 'Judith', 'Jeremy',
                             'Peter', 'Paul', 'Paula', 'Richard', 'Samantha', 'Samuel',
                             'Steve', 'Sue'),
                  descr=_("Text entry with autocompletion.  The 'completer' provides "
                          "available completions.  As opposed to enumerator (which "
                          "also provides autocompletion values), completer has no "
                          "effect on validation. You can define a static (like here), "
                          "dynamic or database connected list of completions.")),
            Field('multiline', _("Multiline"), type=pd.String(), width=30, height=4,
                  editable=computer(self._editable)),
            Field('password', _("Password"), type=pd.Password(maxlen=20, verify=True),
                  editable=computer(self._editable), width=14,
                  descr=_("Password field doesn't display the current value.  If 'verify' "
                          "is set to True in field's type, the field requires the value to "
                          "be entered twice and validation makes sure both values match.")),
            Field('number', _("Number"), type=pd.Integer(), default=0,
                  editable=computer(self._editable),
                  descr=_("A simple numeric field.")),
            Field('slider', _("Slider"), type=pd.Integer(minimum=20, maximum=50),
                  default=30, slider=True, width=2,
                  editable=computer(self._editable),
                  descr=_("A simple numeric field.")),
            Field('float', _("Decimal"), type=pd.Float(precision=2), default=0,
                  editable=computer(self._editable)),
            Field('date', _("Date"), default=pd.Date.datetime, type=pd.Date(),
                  editable=computer(self._editable),
                  descr=_("Date entry field with a calendar control and a default value.")),
            Field('time', _("Time"), type=pytis.data.Time(),
                  editable=computer(self._editable)),
            Field('datetime', _("Date and time"), type=pytis.data.DateTime(),
                  editable=computer(self._editable)),
            Field('file', _("File"), type=pytis.data.Binary(),
                  editable=computer(self._editable)),
            Field('image', _("Image"), type=pytis.data.Image(),
                  editable=computer(self._editable)),
            Field('color', _("Color"), type=pytis.data.Color(),
                  editable=computer(self._editable)),

            # Enumeration fields
            Field('editable', _("Check box"), type=pd.Boolean(), default=True,
                  descr=_("Check/uncheck this checkbox to enable/disable all other "
                          "form fields.  This field demonstrates a simple boolean "
                          "checkbox field.  It also demonstrates how to make fields "
                          "editable based on the values of some other fields (any "
                          "more complicated logic is possible in the 'computer' of "
                          "the 'editable' property in field specification). "
                          "Finally it demonstrates how all field types look in the "
                          "editable and non-editable state.")),
            Field('choice', _("Choice"), type=pd.String(not_null=True, maxlen=2),
                  codebook='cb.Continents',
                  selection_type=SelectionType.CHOICE,
                  editable=computer(self._editable),
                  descr=_("Simple pull-down menu selection.")),
            Field('radio', _("Radio box"), not_null=True,
                  enumerator=self._Fruits,
                  editable=computer(self._editable),
                  selection_type=SelectionType.RADIO,
                  descr=_("Radio box selection.  The enumeration is defined statically by "
                          "an Enumeration class.")),
            Field('listbox', _("List box"), not_null=True,
                  enumerator=self._Fruits,
                  selection_type=SelectionType.LISTBOX,
                  editable=computer(self._editable),
                  descr=_("List selection which becomes scrollable when the number of "
                          "items exceeds its height.")),
            Field('codebook', _("Codebook"), type=pd.String(not_null=True, maxlen=2),
                  codebook='cb.Countries', width=2,
                  # SelectionType.CODEBOOK is actually the default when 'codebook' is set.
                  selection_type=SelectionType.CODEBOOK,
                  post_process=PostProcess.UPPER,
                  editable=computer(self._editable),
                  descr=_(
                      "This field provides a text entry for writing down the code directly.  "
                      "It most convenient when the codebook contains a relatively large number of "
                      "items while their codes are short and simple.  Then the user most often "
                      "knows the codes without looking them up.  Right from the text entry field, "
                      "there is a codebook invocation button, which allows the user to select the "
                      "item from a codebook form (when he doesn't remember the code or wants to "
                      "see the full listing of all available items for some other reason).  "
                      "Further on the right, there is a gray field called `display'.  It shows "
                      "the description of the currently selected item (eg. the full name for the "
                      "selected code).  Thus it provides immediate feedback when the user "
                      "modifies the value.  It is empty when the entered code is invalid (not "
                      "contained in the codebook).  It is updated with any change of the field "
                      "value.")),
            Field('listfield', _("List Field"), type=pd.String(not_null=True, maxlen=2),
                  codebook='cb.Countries', compact=True, height=6,
                  selection_type=SelectionType.LIST,
                  editable=computer(self._editable),
                  descr=_("This field also allows direct codebook manipulations through the row "
                          "context menu.")),

            # Range fields
            Field('intrange', _("Numeric range"), type=pytis.data.IntegerRange(),
                  editable=computer(self._editable)),
            Field('daterange', _("Date range"), type=pytis.data.DateRange(),
                  editable=computer(self._editable)),

            # Nested rows
            Field('items', _("Invoice items"), minlen=1, compact=True,
                  nested_rows=pp.NestedRows(
                      fields=(
                          Field('id', type=pd.Integer()),
                          Field('position', _("No."), type=pd.Integer(),
                                editable=False, width=3),
                          Field('description', _("Description"), type=pd.String(not_null=True),
                                width=30),
                          Field('vat', _("VAT rate"), type=pd.Integer(not_null=True),
                                enumerator=self._VatRates),
                          Field('quantity', _("Quantity"), type=pd.Integer(not_null=True),
                                default=1, width=5),
                          Field('price', _("Unit price"),
                                type=pd.Float(precision=2, not_null=True), width=10),
                          Field('total', _("Total"), type=pd.Float(precision=2),
                                editable=False, width=10,
                                computer=computer(lambda r, quantity, price, vat:
                                                  round(quantity * price * (100 + vat) / 100, 2),
                                                  validate=True, fallback=None)),
                      ),
                      columns=('position', 'description', 'vat', 'quantity', 'price', 'total'),
                      footer=(None, None, None, None, None, 'items_total'),
                      rows=2,
                      position='position',
                  ),
                  editable=computer(self._editable),
                  descr=_("Nested rows are edited within the record.  The rows may be added "
                          "and removed and their number may be limited (here at least one "
                          "row is required).  The row numbers and row totals are computed "
                          "fields of the nested rows, the total price in the footer row is "
                          "a computed field of the main record depending on the nested "
                          "rows.")),
            Field('items_total', _("Total price"), type=pd.Float(precision=2),
                  editable=False, width=10,
                  computer=computer(lambda r, items: sum(item['total'].value() or 0
                                                         for item in items))),
        )

    def layout(self):
        fields = [f for f in self.fields if f.id() not in ('items', 'items_total')]
        return TabGroup(
            (_("Field types"),
             HGroup(
                 FieldSet(_("Basic fields"),
                          [f.id() for f in fields
                           if ('enumerator' not in f.type_kwargs() and
                               not isinstance(f.type(), (pd.Range, pd.Boolean)))]),
                 (FieldSet(_("Enumeration fields"),
                           [f.id() for f in fields
                            if 'enumerator' in f.type_kwargs() or
                            isinstance(f.type(), pd.Boolean)]),
                  FieldSet(_("Range fields"),
                           [f.id() for f in fields if isinstance(f.type(), pd.Range)])),
             )),
            (_("Nested rows"),
             ('items',)),
        )

    def _editable(self, record, editable):
        return editable


class RuntimeFilter(Specification):
    """This specification demonstrates codebook runtime filtering.

    Runtime filter is a condition determining valid codebook items (available
    for selection).  This condition is recomputed in runtime similarly as the
    values of computed fields.  It can also depend on values of other fields in
    the current row.  The filter determines the items available for selection in
    the user interface controls as well as the validation process.

    Filters can be applied as conditions for database selects (`runtime_filter`)
    or as arguments to database or non-database functions (`runtime_arguments`).
    This specification shows database select condition and non-database function
    arguments.

    """
    public = True
    title = _("Codebook runtime filter demo")
    data_cls = pd.RestrictedMemData

    class _SystemGroups(pd.Enumerator):
        """Dynamic enumeration with values read from external source."""

        def values(self):
            groups = [[x.strip() for x in line.split(':')]
                      for line in open('/etc/group').readlines()
                      if not line.startswith('#')]
            return [group for group, _, gid, members in groups if members]

    class _SystemGroupMembers(pd.Enumerator):
        """Dynamic enumeration with values read from external source and filtering."""

        def values(self, group):
            if group is None:
                return ()
            else:
                return [line.split(':')[3].strip() for line in open('/etc/group').readlines()
                        if line and line.startswith(group + ':')][0].split(',')

    def fields(self):
        return (
            Field('filter', _("Country name filter"), default='*',
                  descr=_("Enter a wildcard expression to filter only matching countries in the "
                          "codebook field below.")),
            Field('switch', _("Show only european countries"), editable=True,
                  type=pd.Boolean(), default=True,
                  descr=_("Check/uncheck this checkbox to enable/disable non-european "
                          "countries in the codebook field below.")),
            Field('country', _("Country"), width=2,
                  type=pd.String, not_null=True, maxlen=2,
                  codebook='cb.Countries',
                  runtime_filter=self._country_filter,
                  descr=_("Lists countries filtered by the above two fields.")),
            Field('group', _("Group"),
                  enumerator=self._SystemGroups(), not_null=True,
                  descr=_("Lists system user groups.")),
            Field('user', _("User"),
                  enumerator=self._SystemGroupMembers(), not_null=True,
                  runtime_arguments=computer(lambda record, group: dict(group=group)),
                  descr=_("Lists users of the above selected group.")),
        )

    @pp.help(_("Only countries matching the above two fields are offered."))
    def _country_filter(self, row, filter, switch):
        """Return the validity condition as pd.Operator instance."""
        cond = pd.WM('name', pd.WMValue(pd.String(), filter or '*'))
        if switch:
            cond = pd.AND(cond, pd.EQ('continent', pd.Value(pd.String(), 'EU')))
        return cond


class Passwords(Specification):
    """Simple test of password fields.

    The form uses plain text passwords as well as MD5 passwords.  The input
    field contains two text entry widgets.  You must fill the same value into
    both of them to be able to set/change the password.  Empty password is
    indicated by an empty field.  When the password contains a value, the
    control shows eight positions, regardless how long the actual password is,
    just as an indication that the value is not empty.

    In practice, passwords will not be stored directly within the database. They
    will be typically protected by hashing.  This may be done by creating a
    virtual password field for the user interaction and a computed database
    fields which generates the hashed value based on the UI field's plain text
    value.  This demo shpould be extended to give an example.

    """
    public = True
    table = dbdefs.Passwords
    layout = ('name', 'passwd')

    def _customize_fields(self, fields):
        fields.modify('id', fixed=True, editable=False,
                      default=nextval('passwords_id_seq'))
        fields.modify('passwd', type=pd.Password(minlen=4, maxlen=16, verify=True),
                      disable_column=True),


class Customers(Specification):
    """Customers of the invoices (see 'Invoices')."""
    public = True
    title = _("Customers")
    help = _("A simple codebook of customers used by the invoices.  The side form shows "
             "the invoices of the current customer (see the binding below the form).")
    table = dbdefs.Customers
    columns = ('name', 'country', 'vat_id', 'email')
    layout = ('name', 'address', 'country', 'vat_id', 'email')
    sorting = (('name', pd.ASCENDENT),)
    cb = pp.CodebookSpec(display='name', columns=('name', 'country', 'vat_id'))

    def _customize_fields(self, fields):
        fields.modify('customer_id', editable=False)
        fields.set_property('width', name=30, address=30, vat_id=14, email=30)
        fields.modify('address', height=3,
                      descr=_("The postal address of the customer printed on the invoices.  "
                              "The field has multiple lines (see the argument 'height' of "
                              "'Field')."))
        fields.modify('country', codebook='cb.Countries', selection_type=SelectionType.CHOICE,
                      descr=_("Select the country from the codebook of countries (see the "
                              "arguments 'codebook' and 'selection_type' of 'Field')."))
        fields.modify('vat_id', post_process=PostProcess.UPPER,
                      filter=pp.TextFilter.ALPHANUMERIC,
                      descr=_("Only letters and digits may be entered and the value is "
                              "converted to upper case (see the arguments 'filter' and "
                              "'post_process' of 'Field')."))
        fields.modify('email', type=pd.Email(),
                      descr=_("The value must be a valid e-mail address (see the data type "
                              "'pytis.data.Email')."))

    def bindings(self):
        return (
            Binding('invoices', _("Invoices"), 'misc.Invoices', 'customer_id',
                    descr=_("Invoices of the current customer displayed in a side form (see "
                            "'Binding').")),
        )


class InvoiceItems(Specification):
    """Items of invoices edited as nested rows within the invoice (see 'Invoices')."""
    public = True
    title = _("Invoice Items")
    table = dbdefs.InvoiceItems
    columns = ('position', 'description', 'quantity', 'unit', 'unit_price', 'vat_rate', 'total')
    sorting = (('invoice_id', pd.ASCENDENT), ('position', pd.ASCENDENT),)

    class _VatRates(pp.Enumeration):
        enumeration = (
            (15, '15 %'),
            (21, '21 %'),
        )
        default = 21

    class _Units(pp.Enumeration):
        enumeration = (
            ('pcs', _("pcs")),
            ('h', _("hours")),
        )
        default = 'pcs'

    def _customize_fields(self, fields):
        fields.modify('invoice_id', codebook='misc.Invoices')
        fields.modify('position', label=_("No."), editable=False, width=3,
                      descr=_("The number of the item.  The items are numbered automatically "
                              "as they are inserted, moved and removed (see the argument "
                              "'position' of 'NestedRows')."))
        fields.set_property('width', description=30, quantity=5, unit_price=10)
        fields.modify('unit_price', type=pd.Monetary(not_null=True))
        fields.modify('unit', enumerator=self._Units)
        fields.modify('vat_rate', enumerator=self._VatRates,
                      descr=_("Select the VAT rate from a fixed list of rates (see the "
                              "argument 'enumerator' of 'Field' and the class 'Enumeration')."))
        # The values inherited from the invoice (see 'NestedRows(inherit=...)' in
        # 'Invoices').  They are only virtual, they are not stored with the items.
        fields.append(Field('invoice_canceled', type=pd.Boolean(), virtual=True,
                            default=False))
        for key in ('description', 'quantity', 'unit', 'unit_price', 'vat_rate'):
            fields.modify(key, editable=computer(self._editable))
        fields.append(Field('total', _("Total"), type=pd.Monetary(), virtual=True,
                            editable=False, width=10,
                            computer=computer(self._total, validate=True, fallback=None),
                            descr=_("The total price of the item including VAT.  It is "
                                    "computed from the quantity, price and VAT rate and not "
                                    "stored in the database (see the arguments 'virtual' and "
                                    "'computer' of 'Field').")))

    def _editable(self, row, invoice_canceled):
        # The items of canceled invoices can't be edited.
        return not invoice_canceled

    def _total(self, row, quantity, unit_price, vat_rate):
        # Rounded the same way as in the database view (see 'dbdefs.InvoicesView').
        total = decimal.Decimal(str(unit_price)) * quantity * (100 + vat_rate) / 100
        return total.quantize(decimal.Decimal('0.01'), rounding=decimal.ROUND_HALF_UP)


class Invoices(Specification):
    """Invoices -- the showcase of a typical database form.

    Most of the demonstrated features are described in the descriptions of
    the fields, actions, profiles etc., so that they are visible also in the
    user interface (tooltips, help).

    """
    public = True
    title = _("Invoices")
    singular = _("Invoice")
    help = _(
        "The invoices demonstrate the typical features of database forms: the "
        "invoice items edited as nested rows within the invoice form, computed "
        "fields and default values, a codebook field filtered by a search field, "
        "profiles (predefined filters), query fields controlling the row "
        "highlighting, row and field styles, actions on the current row and on "
        "selected rows, a user transaction, print specifications and bindings "
        "displaying related records or generated content.  See the descriptions "
        "of the fields and actions for the details.  The overdue invoices are "
        "highlighted, the canceled invoices are displayed in gray with a "
        "strikethrough number."
    )
    table = dbdefs.InvoicesView
    columns = ('number', 'customer_name', 'date_issued', 'due_date', 'paid', 'total')
    sorting = (('number', pd.DESCENDANT),)
    cb = pp.CodebookSpec(display='number', columns=('number', 'customer_name', 'total'))
    layout = TabGroup(
        (_("Invoice"), (
            HGroup(FieldSet(_("Customer"), ('customer_search', 'customer_id',
                                             'customer_address')),
                   FieldSet(_("Invoice"), ('number', 'date_issued', 'tax_date', 'due_date',
                                           'paid', 'canceled'))),
            'items',
        )),
        (_("Notes"), ('notes',)),
    )
    grouping_functions = (
        ('f_date_year', _("Year"), pd.DateTime, pd.Integer()),
        ('f_date_month', _("Month"), pd.DateTime, pd.Integer()),
    )
    profiles = (
        pp.Profile('unpaid', _("Unpaid"),
                   filter=pd.AND(pd.EQ('paid', pd.Value(pd.Date(), None)),
                                 pd.EQ('canceled', pd.bval(False))),
                   descr=_("Invoices which were not paid yet, except for the canceled ones "
                           "(see 'Profile').")),
        pp.Profile('overdue', _("Overdue"), filter=pd.EQ('overdue', pd.bval(True)),
                   descr=_("Unpaid invoices after the due date.  The filter uses the column "
                           "'overdue' computed in the database view.")),
        pp.Profile('paid', _("Paid"), filter=pd.NE('paid', pd.Value(pd.Date(), None)),
                   descr=_("Invoices which were paid.")),
        pp.Profile('canceled', _("Canceled"), filter=pd.EQ('canceled', pd.bval(True)),
                   descr=_("Canceled invoices.")),
    )
    query_fields = QueryFields(
        (Field('due_limit', _("Highlight unpaid due before"), type=pd.Date(not_null=True),
               default=datetime.date.today,
               descr=_("The unpaid invoices due before this date are highlighted in the list.  "
                       "Change the date to see more or less of them (see 'QueryFields' and the "
                       "method 'row_style()' of the specification).")),),
        autoinit=True,
    )

    def _customize_fields(self, fields):
        fields.modify('invoice_id', editable=False)
        fields.set_property('width', number=10, customer_name=30)
        fields.modify('number', editable=once, nocopy=True,
                      computer=computer(self._number),
                      style=lambda r: pp.Style(overstrike=True) if r['canceled'].value() else None,
                      descr=_("The next free number in the year of issue is assigned "
                              "automatically.  It may be changed when inserting a new invoice, "
                              "but not later (see the arguments 'computer' and 'editable' of "
                              "'Field'). The computer calls a database function (see "
                              "'pytis.data.dbfunction()')."))
        fields.append(Field('customer_search', _("Search"), virtual=True, width=30,
                            descr=_("Type a part of the name, address, VAT ID or e-mail of the "
                                    "customer to filter the list below.  This is a virtual "
                                    "field used in the runtime filter of the customer field "
                                    "(see the argument 'runtime_filter' of 'Field').")))
        fields.modify('customer_id', codebook='misc.Customers', width=40, height=5,
                      selection_type=SelectionType.LIST,
                      runtime_filter=computer(self._customer_filter),
                      descr=_("Select the customer from the list filtered by the search field "
                              "above (see the arguments 'codebook', 'selection_type' and "
                              "'runtime_filter' of 'Field')."))
        fields.append(Field('customer_address', _("Address"), virtual=True, height=3,
                            width=30, editable=False,
                            computer=CbComputer('customer_id', 'address'),
                            descr=_("The address of the selected customer taken from the "
                                    "codebook (see 'CbComputer').")))
        fields.modify('customer_name', label=_("Customer"))
        fields.modify('date_issued', default=datetime.date.today, nocopy=True,
                      descr=_("The current date is the default (see the argument 'default' of "
                              "'Field')."))
        fields.modify('tax_date', nocopy=True, computer=computer(lambda r, date_issued:
                                                                 date_issued),
                      descr=_("The date of issue is used by default, but you may change it.  "
                              "The value is computed from the date of issue only when the date "
                              "of issue changes (see the argument 'computer' of 'Field')."))
        fields.modify('due_date', nocopy=True, computer=computer(self._due_date),
                      style=lambda r: (pp.Style(foreground='#d00', bold=True)
                                       if self._overdue(r) else None),
                      descr=_("14 days after the date of issue by default.  Displayed in red "
                              "when the invoice is overdue (see the argument 'style' of "
                              "'Field')."))
        fields.modify('paid', nocopy=True,
                      descr=_("The date of payment, empty for unpaid invoices.  Use the action "
                              "'Mark as paid' to set it (see 'Action')."))
        fields.modify('canceled', nocopy=True,
                      descr=_("Canceled invoices are displayed in gray with a strikethrough "
                              "number and their items can't be edited.  The items inherit the "
                              "value from the invoice (see the argument 'inherit' of "
                              "'NestedRows') and their editability depends on it (see the "
                              "argument 'editable' of 'Field')."))
        fields.modify('notes', height=6, width=60, compact=True,
                      text_format=pp.TextFormat.LCG,
                      descr=_("Internal notes formatted as structured text.  They are "
                              "displayed in the invoice preview (see the argument "
                              "'text_format' of 'Field')."))
        fields.append(Field('items', _("Items"), minlen=1, compact=True, nested_rows=pp.NestedRows(
            name='misc.InvoiceItems', binding_column='invoice_id',
            columns=('position', 'description', 'quantity', 'unit', 'unit_price', 'vat_rate',
                     'total'),
            footer=(None, None, None, None, None, None, 'total'),
            position='position',
            inherit={'invoice_canceled': 'canceled'},
        ), descr=_("The items of the invoice.  Use the button on the right of each row to "
                   "insert, move or remove items.  The items are saved together with the "
                   "invoice and the total price below them is updated as they change (see the "
                   "argument 'nested_rows' of 'Field' and the class 'NestedRows', namely its "
                   "arguments 'position', 'footer' and 'inherit').")))
        fields.modify('total', label=_("Total"), type=pd.Monetary(), editable=False,
                      width=10, computer=computer(self._total),
                      descr=_("The total price of the invoice including VAT.  It is computed "
                              "in the database view for the list of invoices (to allow sorting "
                              "and filtering) and by a computer in the form to be updated as "
                              "the items change (see the argument 'computer' of 'Field')."))
        fields.modify('overdue', label=_("Overdue"))

    def _number(self, row, date_issued):
        if date_issued is None:
            return None
        last = pd.dbfunction(dbdefs.LastInvoiceNumber, year=date_issued.year)
        return '%d-%03d' % (date_issued.year, int(last.split('-')[1]) + 1 if last else 1)

    def _customer_filter(self, row, customer_search, customer_id):
        if not customer_search:
            return None
        condition = pd.AND(*[pd.OR(*[pd.WM(c, pd.WMValue(pd.String(), '*%s*' % word),
                                           ignore_case=True)
                                     for c in ('name', 'address', 'vat_id', 'email')])
                             for word in customer_search.split()])
        # Keep the current customer in the list.
        if customer_id is not None:
            condition = pd.OR(condition, pd.EQ('customer_id', pd.ival(customer_id)))
        return condition

    def _due_date(self, row, date_issued):
        if date_issued is None:
            return None
        return date_issued + datetime.timedelta(days=14)

    @pp.help(_("The due date must not precede the date of issue (see the argument 'check' "
               "of 'ViewSpec')."))
    def check(self, row, date_issued, due_date):
        if date_issued and due_date and due_date < date_issued:
            return _("The due date precedes the date of issue.")

    def _total(self, row, items):
        return sum(item['total'].value() or 0 for item in items)

    def _overdue(self, row, limit=None):
        due_date = row['due_date'].value()
        return (row['paid'].value() is None and not row['canceled'].value() and
                due_date is not None and due_date < (limit or datetime.date.today()))

    def row_style(self, row):
        # The limit is taken from the query fields (only available in wx forms).
        try:
            limit = row.form.query_fields.row['due_limit'].value()
        except AttributeError:
            limit = None
        if row['canceled'].value():
            return pp.Style(foreground='#888')
        elif self._overdue(row, limit):
            return pp.Style(background='#fdd')
        else:
            return None

    def bindings(self):
        return (
            Binding('items', _("Items"), 'misc.InvoiceItems', 'invoice_id',
                    descr=_("The items of the current invoice displayed in a side form (see "
                            "'Binding').")),
            Binding('customer-invoices', _("Other invoices of the customer"), 'misc.Invoices',
                    condition=lambda r: pd.AND(pd.EQ('customer_id', r['customer_id']),
                                               pd.NE('invoice_id', r['invoice_id'])),
                    prefill=lambda r: {'customer_id': r['customer_id'].value()},
                    descr=_("The other invoices of the customer of the current invoice.  The "
                            "side form has no binding column, as it is not related to the "
                            "current invoice by its key, but by its customer.  So the relation "
                            "is given by 'condition' and a new invoice inserted in the side "
                            "form gets the customer by 'prefill' (see 'Binding').")),
            Binding('preview', _("Preview"), content=pp.WebContent(self._preview, inline=True),
                    descr=_("The invoice displayed as a web page generated by LCG (see the "
                            "argument 'content' of 'Binding').")),
        )

    def _preview(self, row):
        items = row['items'].value()
        columns = (('position', _("No.")), ('description', _("Description")),
                   ('quantity', _("Quantity")), ('unit_price', _("Unit price")),
                   ('vat_rate', _("VAT rate")), ('total', _("Total")))
        # The content is wrapped in a container to restrict the style sheet
        # to it, as the content is displayed directly within the page on the web.
        return pytis.util.lcg_node(
            lcg.Container((
                lcg.fieldset((
                    (_("Customer"), row['customer_name'].value() or ''),
                    (_("Issued"), lcg.LocalizableDateTime(row['date_issued'].value())),
                    (_("Due date"), lcg.LocalizableDateTime(row['due_date'].value())),
                    (_("Total"), row['total'].export()),
                )),
                lcg.Table(
                    [lcg.TableRow([lcg.TableHeading(lcg.coerce(label))
                                   for key, label in columns])] +
                    [lcg.TableRow([lcg.TableCell(lcg.coerce(item[key].export()),
                                                 align=None if key == 'description' else
                                                 lcg.TableCell.RIGHT)
                                   for key, label in columns])
                     for item in items]
                ),
                lcg.sec(_("Notes"), lcg.Parser().parse(row['notes'].value()), name='notes')
                if row['notes'].value() else lcg.Content(),
            ), name='invoice-preview'),
            title=_("Invoice %s", row['number'].value()),
            resources=('pytis-demo-invoice.css',),
        )

    def prints(self):
        return (
            # Print specification accessing the current row (including the nested
            # rows) through the parameter P_ROW (see 'output/Invoices.py').
            PrintAction('invoice', _("Invoice"), 'Invoices.Invoice'),
            # Print with a handler, which merges the outputs of two printouts.
            PrintAction('invoice-languages', _("Invoice summary in two languages"),
                        'Invoices.InvoiceSummary', handler=self._print_handler),
        )

    def _print_handler(self, row):
        """Demonstration of using PrintAction handler.

        The output document is created by merging the output of two printout
        results.

        """
        try:
            from PyPDF2 import PdfMerger, PdfReader
        except ImportError:
            from PyPDF2 import PdfFileMerger as PdfMerger, PdfFileReader as PdfReader

        merger = PdfMerger()
        for lang in ('cs', 'en'):
            output = io.BytesIO()
            app.printout(
                'Invoices', 'Invoices.InvoiceSummary',
                parameters=dict([(k, row[k].export())
                                 for k in ('number', 'customer_name', 'total')],
                                language=lang),
                language=lang, output_file=output,
            )
            merger.append(PdfReader(io.BytesIO(output.getvalue())))
        result = io.BytesIO()
        merger.write(result)
        app.launch_file(data=result.getvalue(), suffix='.pdf')

    def actions(self):
        return (
            Action('toggle_paid', _("Mark as paid/unpaid"), self._toggle_paid, hotkey='m',
                   enabled=lambda r: not r['canceled'].value(),
                   descr=_("Set the payment date of the current invoice to today or clear it.  "
                           "The action calls a function, which updates the data and may be "
                           "also called from a standalone script (see 'mark_paid()' and "
                           "'demo/script.py').")),
            Action('mark_selected_paid', _("Mark selected as paid"), self._mark_selected,
                   context=pp.ActionContext.SELECTION,
                   descr=_("Mark all selected invoices as paid today (see the argument "
                           "'context' of 'Action').")),
            Action('mark_selected_unpaid', _("Mark selected as unpaid"), self._mark_selected,
                   context=pp.ActionContext.SELECTION, paid=False,
                   descr=_("Clear the payment date of all selected invoices (see the argument "
                           "'context' of 'Action').")),
            Action('edit_unpaid', _("Edit unpaid invoices"), self._edit_unpaid, hotkey='e',
                   descr=_("Edit all unpaid invoices one by one.  All the changes are saved at "
                           "the end or discarded when you cancel editing of any of them, as "
                           "the forms run in a common user transaction (see the argument "
                           "'transaction' of 'app.edit_record()').")),
            Action('reminder', _("Print payment reminder"), self._print_reminder,
                   descr=_("Print the payment reminder of the current invoice (see "
                           "'app.printout()').")),
        )

    def _toggle_paid(self, row):
        mark_paid(row['invoice_id'].value(), paid=row['paid'].value() is None)

    def _mark_selected(self, rows, paid=True):
        mark_paid([r['invoice_id'].value() for r in rows], paid=paid)

    def _edit_unpaid(self, row):
        # Serves for testing user transactions.
        data = row.data()
        transaction = pd.transaction()
        try:
            for invoice_id in data.select_map(lambda r: r['invoice_id'],
                                              condition=pd.AND(
                                                  pd.EQ('paid', pd.Value(pd.Date(), None)),
                                                  pd.EQ('canceled', pd.bval(False)))):
                if not app.edit_record(self, invoice_id, transaction=transaction):
                    app.warning("Transaction aborted")
                    transaction.rollback()
                    return
        except Exception:
            transaction.rollback()
            raise
        else:
            transaction.commit()

    def _print_reminder(self, row):
        app.printout('misc.Invoices', 'misc.StandalonePrint', row=row)


class XInvoices(Specification):
    # Just for DMP testing
    public = True
    title = _("XInvoices")
    table = dbdefs.InvoicesView

    def _customize_fields(self, fields):
        fields.append(Field('total2', _("Total without VAT"), virtual=True,
                            type=pd.Float(precision=2),
                            computer=computer(lambda r, total: total and total / 1.21)))
        fields.set_property('width', number=10, customer_name=30)
        fields.modify('number', style=lambda r: (pp.Style(overstrike=True)
                                                 if r['canceled'].value() else None))


def mark_paid(invoice_id=None, paid=True):
    """Mark given invoices as paid today or unpaid.

    Demonstrates a function working with application data which can be called
    from within application code (above) or from a standalone script (see
    `demo/script.py`).

    As demonstrated below, a limited set of Pytis API can also be used in such
    functions.  More exactly these are the API methods and properties defined by
    `pytis.application.BaseApplication`.

    Arguments:
      invoice_id (int or sequence): Invoice id or a sequence of invoice ids.  If
        None, all overdue invoices are affected.
      paid (bool): Mark the invoices as paid today when true, as unpaid when false.

    Returns:
      The number of updated invoices.

    """
    assert isinstance(paid, bool)
    assert invoice_id is None or isinstance(invoice_id, (int, tuple, list))
    row = pd.Row((('paid', pd.Value(pd.Date(), datetime.date.today() if paid else None)),))
    if invoice_id is None:
        condition = pd.EQ('overdue', pd.bval(True))
    elif isinstance(invoice_id, (list, tuple)):
        condition = pd.OR(*[pd.EQ('invoice_id', pd.ival(x)) for x in invoice_id])
    else:
        condition = pd.EQ('invoice_id', pd.ival(invoice_id))
    import pytis.extensions
    count = pytis.extensions.dbupdate_many('misc.Invoices', condition=condition,
                                           update_row=row)
    if paid:
        message = _("Marked %d invoices as paid")
    else:
        message = _("Marked %d invoices as unpaid")
    app.echo(message % count)
    return count


# TreeOrder is dead, long live LTree! (see below)
class _TreeOrder(pp.PrettyTreeOrder, pd.Name):
    pass


class ObsoleteTree(Specification):
    """Demonstration of a foldable form."""
    public = True
    title = _("Tree")
    table = dbdefs.Tree
    fields = (
        Field('id', _("ID")),
        Field('tid', _("Tree ID")),
        Field('name', _("Name"), type=_TreeOrder(tree_column_id='tid')),
        Field('amount', _("Amount"), fixed=True),
        Field('description', _("Description")),
    )
    layout = ('id', 'name', 'amount', 'description',)
    columns = ('name', 'amount', 'description',)
    sorting = (('id', pd.ASCENDENT,),)
    aggregations = (pd.Data.AGG_SUM,)


class _TreeOrderLTree(pp.PrettyFoldable, pd.Name):
    pass


class Tree(Specification):
    """Demonstration of a foldable form."""
    public = True
    title = _("Foldable Tree")
    table = dbdefs.Tree
    layout = ('id', 'name', 'amount', 'description',)
    columns = ('name', 'amount', 'description',)
    sorting = (('id', pd.ASCENDENT,),)
    aggregations = (pd.Data.AGG_SUM,)

    def _customize_fields(self, fields):
        fields.set_property('label', id=_("ID"), name=_("Name"), amount=_("Amount"),
                            description=_("Description"))
        fields.modify('name', type=_TreeOrderLTree(tree_column_id='id',
                                                   subcount_column_id='id_nsub'))
        fields.modify('amount', fixed=True)


class LongTable(Specification):
    """Table containing a lot of rows."""
    public = True
    title = _("Long Table")
    table = dbdefs.Longtable
    sorting = (('id', pd.ASCENDENT,),)

    def _customize_fields(self, fields):
        fields.modify('id', fixed=True, editable=False,
                      default=nextval('longtable_id_seq'))

    def actions(self):
        return (
            Action('process', _("Process selection"), self._process,
                   context=pp.ActionContext.SELECTION, hotkey='p'),
        )

    def _process(self, rows):
        def process(update, row, n):
            update(message=_("Processing row {}: {}").format(n, row['value'].value()))
        app.run(process, over=rows, elapsed_time=True, can_abort=True)


class SlowLongTable(LongTable):
    """Read-only long table with slow default sorting.

    Useful for some testing purposes, not for real applications. :-)

    """
    public = True
    title = _("Slow Long Table")
    table = dbdefs.Slowlongtable
    sorting = (('value', pd.ASCENDENT,),)

    def _customize_fields(self, fields):
        fields.modify('value', style=lambda r: (pp.Style(overstrike=True)
                                                if (r['id'].value() ^ 4) % 2 == 0
                                                else None))

    def row_style(self, row):
        return (row['id'].value() ^ 3) % 2 and pp.Style(background='#ffd') or None


class FastLongTable(LongTable):
    """Read-only long table with faster default sorting."""
    public = True
    title = _("Fast Long Table")
    table = dbdefs.Fastlongtable
    sorting = (('value', pd.ASCENDENT,),)


class Files(Specification):
    """Files and URLs."""
    public = True
    title = _("Files and URLs")
    table = dbdefs.Files

    def _customize_fields(self, fields):
        fields.modify('id', fixed=True)

    def actions(self):
        return (
            Action('open-file', _("Open file"), self._open_file),
            Action('open-url', _("Open URL"), self._open_url),
        )

    def _open_file(self, row):
        app.launch_file(row['file'].value())

    def _open_url(self, row):
        app.launch_url(row['url'].value())


class StandalonePrint(pytis.output.PrintSpecification):
    """Payment reminder of an invoice (see the action 'reminder' in 'Invoices').

    Demonstrates a print specification defined in code (not in the 'output'
    directory) with a page background image, printed through 'app.printout()'.

    """

    def page_header(self):
        return lcg.coerce(_("Payment Reminder"))

    def page_footer(self):
        return lcg.coerce(_("Pytis Demo"))

    def page_background(self):
        return pytis.output.Image('bg.tiff', standalone=False)

    def body(self):
        spec = self._parameter(pytis.output.P_NAME)
        row = self._parameter((spec, pytis.output.P_ROW,))
        p = pytis.output.Paragraph(_("Invoice %(number)s of %(total)s was due on %(due_date)s.",
                                     number=row['number'].export(),
                                     total=row['total'].export(),
                                     due_date=row['due_date'].export()))
        presentation = lcg.Presentation()
        presentation.noindent = True
        doc = pytis.output.Document(pytis.output.Group(pytis.output.VSpace(10), p, vertical=True),
                                    page_header=self.page_header(),
                                    page_footer=self.page_footer(),
                                    page_background=self.page_background(),
                                    presentation={None: presentation})
        return [doc]


class RandomNumbers(Specification):
    """Demonstration of query fields and argument provider."""
    public = True
    title = _("Random numbers controlled by query fields")
    table = dbdefs.RandomNumbers
    query_fields = QueryFields(
        (Field('count', _("Row Count"), type=pytis.data.Integer(not_null=True), default=10),
         Field('minimum', _("Min"), type=pytis.data.Integer(not_null=True), default=0),
         Field('maximum', _("Max"), type=pytis.data.Integer(not_null=True), default=100,
               check=lambda r, minimum, maximum: (_("Max must be greater than Min!")
                                                  if maximum < minimum else None))),
        autoinit=True,
    )

    def argument_provider(self, query_fields, **kwargs):
        return dict([(k, query_fields[k]) for k in ('count', 'minimum', 'maximum')])


class RangeTypes(Specification):
    public = True
    table = dbdefs.RangeTypes
    title = _("RangeTypes")
    layout = ('int_range', 'date_range', 'datetime_range')

    def _customize_fields(self, fields):
        fields.modify('range_id', default=nextval('range_types_range_id_seq'))
        fields.modify('int_range', width=4)
