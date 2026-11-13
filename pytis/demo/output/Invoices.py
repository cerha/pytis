# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2007-2016 OUI Technology Ltd.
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

"""Print specifications of the invoices (see the 'prints' of 'misc.Invoices')."""

from __future__ import unicode_literals
from __future__ import print_function

import lcg
import datetime
from pytis.output import UMm, PAGE_WIDTH, PAGE_HEIGHT, PAGE_LANDSCAPE_MODE, PAGE_TOP_MARGIN, \
    PAGE_BOTTOM_MARGIN, PAGE_LEFT_MARGIN, PAGE_RIGHT_MARGIN, P_NAME, P_ROW, HGroup, VGroup, \
    HSpace, VSpace, Bold, FontSize, f_smaller, PageNumber, PrintSpecification, \
    StructuredText, Table
from pytis.util import translations

_ = translations('pytis-demo')


class Invoice(PrintSpecification):
    """The invoice printed from the current row of the form.

    The row is available through the parameter P_ROW, including the nested rows
    of the invoice items (row['items']).

    """

    def init(self):
        self._row = self._parameter((self._parameter(P_NAME), P_ROW))
        return True

    def page_header(self):
        return f_smaller(HGroup(
            _("Pytis Demo"),
            HSpace(None),
            lcg.LocalizableDateTime(datetime.date.today()),
        ))

    def page_footer(self):
        return f_smaller(HGroup(HSpace(None), PageNumber()))

    def body(self):
        row = self._row
        right = Table.Column.ALIGN_RIGHT
        columns = (
            Table.Column(_("No."), width=4, alignment=right),
            Table.Column(_("Description"), width=40),
            Table.Column(_("Quantity"), width=8, alignment=right),
            Table.Column(_("Unit price"), width=12, alignment=right),
            Table.Column(_("VAT rate"), width=8, alignment=right),
            Table.Column(_("Total"), width=12, alignment=right),
        )
        items = [[item[key].export() for key in ('position', 'description', 'quantity',
                                                 'unit_price', 'vat_rate', 'total')]
                 for item in row['items'].value()]
        header = [HGroup(label, ': ', value) for label, value in (
            (_("Customer"), row['customer_name'].value() or ''),
            (_("Issued"), row['date_issued'].export()),
            (_("Due date"), row['due_date'].export()),
        )]
        return VGroup(*(
            [FontSize(1.6, Bold(_("Invoice %s", row['number'].value()))),
             VSpace(UMm(6))] +
            header +
            [VSpace(UMm(6)),
             Table(columns, *items),
             VSpace(UMm(4)),
             HGroup(HSpace(None), Bold(_("Total: %s", row['total'].export()))),
             VSpace(UMm(6)),
             StructuredText(row['notes'].value() or '')]
        ))


class InvoiceSummary(PrintSpecification):
    """The summary of an invoice printed in given language.

    The values are passed as parameters (see the print handler in
    'misc.Invoices', which prints the summary in two languages).

    """

    def page_layout(self):
        return {
            PAGE_WIDTH: UMm(210),
            PAGE_HEIGHT: UMm(297),
            PAGE_LANDSCAPE_MODE: False,
            PAGE_TOP_MARGIN: UMm(10),
            PAGE_BOTTOM_MARGIN: UMm(10),
            PAGE_LEFT_MARGIN: UMm(10),
            PAGE_RIGHT_MARGIN: UMm(10),
        }

    def body(self):
        return VGroup(*[HGroup(label, ': ', self._parameter(param, '-'))
                        for param, label in (('number', _("Invoice number")),
                                             ('customer_name', _("Customer")),
                                             ('total', _("Total")))])

    def page_header(self):
        return f_smaller(HGroup(
            _("Print Specification Demo"),
            HSpace(None),
            lcg.LocalizableDateTime(datetime.date.today()),
        ))

    def page_footer(self):
        return f_smaller(HGroup(
            _("Language: %s", self._parameter('language')),
            HSpace(None),
            PageNumber(),
        ))
