#!/usr/bin/env python

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2001-2016 OUI Technology Ltd.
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

import bs4
import datetime
import itertools
import lcg
import pytest


import pytis.data as pd
import pytis.presentation as pp
import pytis.util
import pytis.web as pw
from xml.sax import saxutils


class Timezone(datetime.tzinfo):
    _ZERO_DIFF = datetime.timedelta(0)

    def utcoffset(self, dt):
        return self._ZERO_DIFF

    def tzname(self, dt):
        return "XXX"

    def dst(self, dt):
        return self._ZERO_DIFF


tests = (
    (pp.Field('numeric', type=pd.Integer()),
     (5, '5')),
    (pp.Field('string', type=pd.String()),
     ('x', 'x')),
    (pp.Field('multiline', type=pd.String(), height=4),
     ('xxx\nxxx', 'xxx\nxxx')),
    (pp.Field('date', type=pd.Date()),
     (datetime.date(2016, 8, 30), '30.\xa008.\xa02016')),
    (pp.Field('datetime', type=pd.DateTime()),
     (datetime.datetime(2016, 8, 30, 12, 40, tzinfo=Timezone()), '30.\xa008.\xa02016 12:40:00')),
    (pp.Field('daterange', type=pd.DateRange()),
     (pd.DateRange().adjust_value((datetime.date(1975, 8, 30),
                                   datetime.date(2016, 8, 30))),
      ('30.\xa008.\xa01975', '30.\xa008.\xa02016'))),
    (pp.Field('boolean', type=pd.Boolean()),
     (True, 'T'),
     (False, 'F')),
    (pp.Field('checklist', type=pd.Array(inner_type=pd.Integer()),
              enumerator=pd.FixedEnumerator(range(10)),
              selection_type=pp.SelectionType.CHECKLIST),
     ((pd.ival(1), pd.ival(4)), ('1', '4'))),
    (pp.Field('choice', type=pd.Integer(),
              enumerator=pd.FixedEnumerator(range(10)),
              selection_type=pp.SelectionType.CHOICE),
     (5, '5')),
    (pp.Field('radio', type=pd.Integer(),
              enumerator=pd.FixedEnumerator(range(10)),
              selection_type=pp.SelectionType.RADIO),
     (5, '5')),
)


class Request:
    """Minimal request representation for testing purposes."""

    def __init__(self, params=None):
        self._params = params or {}

    def param(self, name, default=None):
        return self._params.get(name, default)

    def has_param(self, name):
        return name in self._params

    def cookie(self, name, default=None):
        return default

    def set_cookie(self, name, value, **kwargs):
        pass

    def localizer(self):
        return lcg.Localizer('en')


def export_context(lang):
    exporter = lcg.Html5Exporter(sorted_attributes=True)
    node = lcg.ContentNode('test')
    return exporter.context(node, lang=lang, timezone=Timezone())


@pytest.fixture(params=tests)
def field_params(request):
    fspec = request.param[0]
    values = request.param[1:]
    columns = [pd.ColumnSpec(fspec.id(), fspec.type())]
    data = pd.Data(columns, columns[0])
    row = pp.PresentedRow((fspec,), data, None, new=True)
    field = pw.Field.create(row, fspec, None, None)
    context = export_context('cs')
    return row, field, context, values


def field_test(f):
    """Decorator running given test func for all fields defined in 'tests' and their test data."""
    def x(field_params):
        row, field, context, values = field_params
        for value, exported in values:
            f(row, field, context, value, exported)
    return x


@field_test
def test_validation(row, field, context, value, exported):
    req = Request(params={field.id: exported})
    assert field.validate(req, context.locale_data()) is None
    assert row[field.id].value() == value


def test_date_input_without_spaces():
    # The Czech date format contains spaces, but they may be omitted on input.
    fspec = pp.Field('date', type=pd.Date())
    columns = [pd.ColumnSpec(fspec.id(), fspec.type())]
    row = pp.PresentedRow((fspec,), pd.Data(columns, columns[0]), None, new=True)
    field = pw.Field.create(row, fspec, None, None)
    locale_data = export_context('cs').locale_data()
    for string in ('30.8.2016', '30.08.2016', '30. 08.2016'):
        assert field.validate(Request(params={'date': string}), locale_data) is None
        assert row['date'].value() == datetime.date(2016, 8, 30)


@field_test
def test_hidden(row, field, context, value, exported):
    row[field.id] = pd.Value(field.type, value)
    result = context.localize(field.hidden(context))
    expected = ''.join(
        '<input name="{}" type="hidden" value={}/>'.format(field.id, saxutils.quoteattr(v))
        for v in pytis.util.xtuple(exported)
    )
    # TODO: Compare exactly once the LCG version separating the parts of Czech
    # dates by no-break spaces is released and required.  The older versions
    # format the dates without them.
    assert result.replace('\xa0', '') == expected.replace('\xa0', '')


def field_editor(fspec, *other_fields, **values):
    """Return the exported editor of the field 'fspec' in a row of given fields and values."""
    fields = (fspec,) + other_fields
    columns = [pd.ColumnSpec(f.id(), f.type()) for f in fields]
    row = pp.PresentedRow(fields, pd.Data(columns, columns[0]), None, new=True)
    for key, value in values.items():
        row[key] = pd.Value(row.type(key), value)
    context = export_context('cs')
    return context.localize(pw.Field.create(row, fspec, None, None).editor(context))


def test_non_editable_text_field_is_readonly():
    result = field_editor(pp.Field('x', type=pd.String(), editable=pp.Editable.NEVER))
    assert 'readonly' in result
    assert 'disabled' not in result
    result = field_editor(pp.Field('x', type=pd.String()))
    assert 'readonly' not in result
    assert 'disabled' not in result


def test_non_editable_checkbox_is_disabled():
    # Read-only checkboxes are not supported by HTML.
    result = field_editor(pp.Field('x', type=pd.Boolean(), editable=pp.Editable.NEVER))
    assert 'disabled' in result
    assert 'readonly' not in result


def test_autofill():
    result = field_editor(pp.Field('x', type=pd.String(), autofill='username'))
    assert 'autocomplete="username"' in result
    result = field_editor(pp.Field('x', type=pd.String()))
    assert 'autocomplete' not in result
    # The hint is also passed for non-editable fields (used by password managers).
    result = field_editor(pp.Field('x', type=pd.String(), autofill='username',
                                   editable=pp.Editable.NEVER))
    assert 'autocomplete="username"' in result


def test_autofill_function():
    fspec = pp.Field('x', type=pd.String(),
                     autofill=lambda row: 'email' if row['own'].value() else 'off')
    own = pp.Field('own', type=pd.Boolean())
    assert 'autocomplete="email"' in field_editor(fspec, own, own=True)
    assert 'autocomplete="off"' in field_editor(fspec, own, own=False)


def test_dynamic_text():
    class Spec(pp.Specification):
        fields = (pp.Field('id', type=pd.Integer()), pp.Field('a', 'A', type=pd.String()))
        layout = ('a', pp.Text(lambda row, a: a and 'Value: ' + a), pp.Text('Static'))
        data_cls = pd.MemData

    def export(a):
        spec = Spec()
        view = spec.view_spec()
        row = pp.PresentedRow(view.fields(), spec.data_spec().create(), None, new=True,
                              prefill={'a': a})
        form = pw.ShowForm(view, Request(), lambda *args, **kwargs: None, row)
        return form.export(export_context('en'))
    result = export('xyz')
    assert '<div>Value: xyz</div>' in result
    assert '<div>Static</div>' in result
    # Empty text is omitted.
    result = export(None)
    assert 'Value:' not in result
    assert result.count('<div>') == 1


def test_password_autofill():
    result = field_editor(pp.Field('x', type=pd.Password(verify=True)))
    # Both the field and its verification field.
    assert result.count('autocomplete="new-password"') == 2
    result = field_editor(pp.Field('x', type=pd.Password(verify=False)))
    assert 'autocomplete="current-password"' in result
    result = field_editor(pp.Field('x', type=pd.Password(verify=True), autofill='off'))
    assert result.count('autocomplete="off"') == 2


def test_empty_mandatory_field():
    # The error says that the field is mandatory and the invalid field refers
    # to the element displaying the error as its description, so that screen
    # readers announce the error together with the field.
    fspec = pp.Field('x', 'X', type=pd.String(not_null=True))
    columns = [pd.ColumnSpec(fspec.id(), fspec.type())]
    row = pp.PresentedRow((fspec,), pd.Data(columns, columns[0]), None, new=True)
    field = pw.Field.create(row, fspec, None, None)
    context = export_context('en')
    assert 'aria-invalid' not in context.localize(field.editor(context))
    error = field.validate(Request(params={'x': ''}), context.locale_data())
    assert context.localize(error.message()) == 'Empty value (this field is mandatory)'
    result = context.localize(field.editor(context))
    assert 'aria-invalid="true"' in result
    assert 'aria-describedby="%s"' % field.error_html_id() in result
    # Other errors are not about the field being mandatory.
    fspec = pp.Field('x', 'X', type=pd.Integer(not_null=True))
    columns = [pd.ColumnSpec(fspec.id(), fspec.type())]
    row = pp.PresentedRow((fspec,), pd.Data(columns, columns[0]), None, new=True)
    field = pw.Field.create(row, fspec, None, None)
    error = field.validate(Request(params={'x': 'x'}), context.locale_data())
    assert 'mandatory' not in context.localize(error.message())


class TestNestedRows:

    class Invoices(pp.Specification):
        fields = (
            pp.Field('invoice_id', type=pd.Integer()),
            pp.Field('items', 'Items', minlen=1, nested_rows=pp.NestedRows(
                fields=(
                    pp.Field('id', type=pd.Integer()),
                    pp.Field('position', 'No.', type=pd.Integer(),
                             editable=pp.Editable.NEVER),
                    pp.Field('price', 'Price', type=pd.Integer(not_null=True)),
                    pp.Field('double', 'Double', type=pd.Integer(),
                             editable=pp.Editable.NEVER,
                             computer=pp.computer(lambda r, price: price and 2 * price)),
                ),
                columns=('position', 'price', 'double'),
                footer=(None, None, 'total'),
                rows=2,
                position='position',
            )),
            pp.Field('total', 'Total', type=pd.Integer(), virtual=True,
                     editable=pp.Editable.NEVER, computer=pp.computer(lambda r, items: sum(i['price'].value() or 0
                                                               for i in items))),
        )
        data_cls = pd.MemData

    def _field(self):
        spec = self.Invoices()
        row = pp.PresentedRow(spec.view_spec().fields(), spec.data_spec().create(), None,
                              new=True)
        fspec = [f for f in row.fields() if f.id() == 'items'][0]
        return row, pw.Field.create(row, fspec, None, None)

    def _validate(self, field, **params):
        req = Request(dict((k.replace('__', '/'), v) for k, v in params.items()))
        return req, field.validate(req, lcg.Localizer('en').locale_data())

    def test_editor(self):
        row, field = self._field()
        html = field.editor(export_context('en'))
        assert 'name="items/r1/price"' in html
        assert 'name="items/r2/price"' in html
        assert 'name="items/__row__/price"' in html
        assert '<input name="items" type="hidden" value="r2"/>' in html
        assert 'name="total"' in html

    def test_validate(self):
        row, field = self._field()
        # The row r2 moved before r1, the new row r3 inserted between them.
        req, error = self._validate(field, items=('', 'r2', 'r3', 'r1'), items__r1__price='1',
                                    items__r2__price='2', items__r3__price='3')
        assert error is None
        assert [(r['position'].value(), r['price'].value(), r['double'].value())
                for r in row['items']] == [(1, 2, 4), (2, 3, 6), (3, 1, 2)]
        assert row['total'].value() == 6
        # Rows removed.
        req, error = self._validate(field, items=('', 'r3'), items__r3__price='3')
        assert [r['price'].value() for r in row['items']] == [3]

    def test_validation_errors(self):
        row, field = self._field()
        req, error = self._validate(field, items=('', 'r1', 'r2'), items__r1__price='x',
                                    items__r2__price='2')
        assert lcg.Localizer('en').localize(error.message()) == 'Row 1: Price: Not an integer'
        req, error = self._validate(field, items='')
        assert error is not None
        assert row['items'].value() == ()

    def test_update_data(self):
        row, field = self._field()
        req, error = self._validate(field, items=('', 'r1', 'r2'), items__r1__price='5',
                                    items__r1__position='1', items__r2__price='7',
                                    items__r2__position='1', items__r2___new='1')
        data = field.nested_update_data(req, lcg.Localizer('en').localize, {})
        assert data['items/r1/double'] == dict(editable=False, value='10', localized_value='10')
        # The position was not updated in the request.
        assert data['items/r2/position']['value'] == '2'
        # The values of editable fields are only sent for new rows when they differ.
        assert 'value' not in data['items/r1/price']
        assert 'value' not in data['items/r2/price']
        assert data['total']['value'] == '12'



class TestBrowseForm:
    """Tests of the exported browse form listing records in memory."""

    class Names(pp.Specification):
        fields = (pp.Field('id', type=pd.Integer()), pp.Field('name', 'Name', type=pd.String()))
        sorting = (('name', pd.ASCENDENT),)
        data_cls = pd.MemData

    def _export(self, initials='ABCDE', lang='en', form_cls=pw.BrowseForm, form_kwargs={},
                **params):
        """Return the parsed export of the form listing 125 names: Aak, Aal, ..., Eur.

        'initials' is a sequence of five initial strings of the names and
        'params' are the request parameters of the form.

        """
        spec = self.Names()
        data = spec.data_spec().create()
        # MemData ignores sorting, so the rows are inserted in the sorting order.
        names = sorted(''.join(x) for x in itertools.product(initials, 'aeiou', 'klmnr'))
        for i, name in enumerate(names):
            data.insert(pd.Row((('id', pd.ival(i)), ('name', pd.sval(name)))))
        view = spec.view_spec()
        form = form_cls(view, Request(dict(form_name='names', **params)),
                        lambda row, kind, target: (
                            '/names' if row is None and kind == pw.UriType.RECORD else None
                        ),
                        pp.PresentedRow(view.fields(), data, None), name='names', **form_kwargs)
        context = export_context(lang)
        return bs4.BeautifulSoup(context.localize(form.export(context)), 'html.parser')

    def _index_search_levels(self, html):
        """Return the index search levels as a list of pairs (LABEL, LINKS) in given 'html'."""
        controls = html.select('.list-form-controls.top .index-search-controls')
        assert len(controls) == 1
        dropdown = controls[0]
        # The levels are in a dropdown presented as a menu.
        assert html.find('script', string='new lcg.Dropdown("%s", true)' % dropdown['id'])
        levels = []
        for level in dropdown.select('.dropdown-panel .level'):
            # Screen readers announce the label of the level when entering it.
            assert level['role'] == 'group'
            label = html.find(id=level['aria-labelledby'])
            assert label in level.children
            levels.append((label.get_text(), [a.get_text() for a in level.find_all('a')]))
        return levels

    def test_index_search_levels(self):
        assert self._index_search_levels(self._export()) == [
            ('Name:', ['A', 'B', 'C', 'D', 'E']),
        ]
        html = self._export(index_search='Ce')
        assert self._index_search_levels(html) == [
            ('Name:', ['A', 'B', 'C', 'D', 'E']),
            ('Name on "C":', ['Ca', 'Ce', 'Ci', 'Co', 'Cu']),
            ('Name on "Ce":', ['Cek', 'Cel', 'Cem', 'Cen', 'Cer']),
        ]
        link = html.find('a', string='Cel')
        assert link['href'] == '/names?form_name=names&index_search=Cel#found-record'

    def test_index_search_levels_czech(self):
        # 'Ch' is a separate letter in Czech.
        html = self._export(initials=('A', 'B', 'C', 'Ch', 'D'), lang='cs', index_search='Ch')
        assert [links for label, links in self._index_search_levels(html)] == [
            ['A', 'B', 'C', 'Ch', 'D'],
            ['Cha', 'Che', 'Chi', 'Cho', 'Chu'],
        ]

    def test_index_search_found_record(self):
        html = self._export(index_search='Ce')
        # The form turned to the page with the first record beginning with 'Ce'.
        assert html.find(id='found-record').find(class_='id-name').get_text() == 'Cek'
        assert [x.get_text() for x in html.select('.results')] == [
            'Skipped to record 56 of 125.',
        ]
        assert html.select_one('.summary').get_text() == 'Displayed records 51-100 of total 125'
        # Nothing found.
        html = self._export(index_search='X')
        assert html.find(id='found-record') is None
        assert html.select('.results') == []
        # No index search.
        html = self._export()
        assert html.find(id='found-record') is None
        assert html.select('.results') == []

    def test_page_selection_in_long_lists(self):
        def pages(html):
            selection = html.select_one('.list-form-controls.top .offset-selection')
            return [a.get_text() for a in selection.select('.choices a')]
        params = dict(limit='5', **{'list-form-controls-submitted': '1'})
        initials = 'ABCDEFG'  # 175 records, 35 pages.
        html = self._export(initials=initials, form_kwargs=dict(limits=(5, 10)),
                            offset='110', **params)
        # All the pages are offered up to '_MAX_PAGE_LINKS'.
        assert pages(html) == [str(i) for i in range(1, 36)]

        class Form(pw.BrowseForm):
            _MAX_PAGE_LINKS = 20
        # Beyond the limit, only the main pages are offered (page 23 is current).
        html = self._export(initials=initials, form_cls=Form,
                            form_kwargs=dict(limits=(5, 10)), offset='110', **params)
        assert pages(html) == ['1', '10'] + [str(i) for i in range(20, 31)] + ['35']

    def test_main_pages(self):
        def main_pages(current, neighbors, pages=20000):
            return sorted(pw.BrowseForm._main_pages(current, pages, neighbors))
        # At least 'neighbors' steps by one up to a multiple of ten, then by
        # tens up to a multiple of hundred, by hundreds up to a multiple of
        # thousand and so on (to both sides).
        assert main_pages(3457, 7) == (
            [1, 1000] +
            list(range(2000, 3300, 100)) +
            list(range(3300, 3450, 10)) +
            list(range(3450, 3471)) +
            list(range(3480, 3600, 10)) +
            list(range(3600, 5000, 100)) +
            list(range(5000, 20001, 1000))
        )
        # Only up to the nearest multiple with no neighbors required.
        assert main_pages(3457, 0) == (
            [1, 1000, 2000, 3000, 3100, 3200, 3300, 3400, 3410, 3420, 3430, 3440] +
            list(range(3450, 3461)) +
            [3470, 3480, 3490, 3500, 3600, 3700, 3800, 3900, 4000] +
            list(range(5000, 10001, 1000)) + [20000]
        )
        # 'neighbors' + 9 pages at most by one to one side.
        assert [n for n in main_pages(3456, 5) if 3440 < n < 3480] == list(range(3450, 3471))
        # Near the first and the last page.
        assert main_pages(3, 1) == list(range(1, 11)) + list(range(20, 101, 10)) + \
            list(range(200, 1001, 100)) + list(range(2000, 10001, 1000)) + [20000]
        assert main_pages(35, 1, pages=35) == [1, 10, 20, 30, 31, 32, 33, 34, 35]

    def test_page_numbers(self):
        def page_numbers(current, pages):
            return list(pw.BrowseForm._page_numbers(current, pages))
        assert page_numbers(57, 100) == list(range(1, 101))
        # Approximately '_MAX_PAGE_LINKS' page numbers in longer lists.
        for current, pages, count in ((57, 120, 94), (3457, 5000, 87), (3457, 20000, 93),
                                      (123457, 1000000, 92)):
            numbers = page_numbers(current, pages)
            assert len(numbers) == count
            assert numbers == sorted(set(numbers))
            assert {1, current, pages} <= set(numbers)
        # Over the limit, when even the minimal main page numbers exceed it.
        assert len(page_numbers(500000, 1000000)) == 101

    def test_text_search_results(self):
        def results(query):
            html = self._export(query=query, **{'list-form-controls-submitted': '1'})
            assert html.find(id='names-search-field')['value'] == query
            return [x.get_text() for x in html.select('.results')]
        # Without the browser's suggestions (Safari submitted on the second Enter).
        assert self._export(query='Ce')\
            .find(id='names-search-field')['autocomplete'] == 'off'
        assert results('Ce') == ['Found 5 records matching the search expression.']
        assert results('Cek') == ['Found 1 record matching the search expression.']
