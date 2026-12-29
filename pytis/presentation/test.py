#!/usr/bin/env python
# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2001-2017 OUI Technology Ltd.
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

from __future__ import print_function
from builtins import range

import pytest
import doctest
import re
import sys

import pytis.data as pd
import pytis.presentation as pp
import pytis.util

unistr = type(u'')  # Python 2/3 transition hack.

############
# field.py #
############

class TestField:

    def test_sorting(self):
        fields = (
            pp.Field('a', 'Field A'),
            pp.Field('b', 'Field B'),
            pp.Field('c', 'Field C'),
            pp.Field('d', 'Field D'),
        )
        unsorted = (fields[2], fields[0], fields[1], fields[3])
        assert tuple(sorted(unsorted)) == fields

    def test_editable(self):
        fields = (pp.Field('id', type=pd.Integer()),
                  pp.Field('a', type=pd.Integer(), editable=pp.Editable.ALWAYS),
                  pp.Field('b', type=pd.Integer(), editable=pp.Editable.NEVER),
                  pp.Field('c', type=pd.Integer(), editable=pp.Editable.ONCE),
                  pp.Field('d', type=pd.Integer(), editable=pp.once),
                  pp.Field('e', type=pd.Integer(), editable=lambda row, a: a > 1),
                  pp.Field('f', type=pd.Integer(), editable=None),
                  pp.Field('g', type=pd.Integer(),
                           editable=pp.Computer(lambda row, field_id: field_id == 'g',
                                                depends=())))
        assert fields[1].editable() is True
        assert fields[2].editable() is False
        assert fields[6].editable() is True
        assert all(isinstance(f.editable(), pp.Computer) for f in fields[3:6] + fields[7:])
        assert fields[3].editable().depends() == fields[4].editable().depends() == ()
        assert fields[5].editable().depends() == ('a',)
        data = pd.Data([pd.ColumnSpec(f.id(), f.type()) for f in fields],
                       pd.ColumnSpec('id', pd.Integer()))
        for new, a, editable in ((True, 1, (True, False, True, True, False, True, True)),
                                 (False, 2, (True, False, False, False, True, True, True))):
            row = pp.PresentedRow(fields, data, None, new=new, prefill={'a': a})
            assert tuple(row.editable(f) for f in 'abcdefg') == editable

    def test_invalid_editable(self):
        for editable in ('ALWAYS', 'NEVER', 'ONCE', 1, 0):
            with pytest.raises(AssertionError):
                pp.Field('a', editable=editable)


class TestText:

    def test_static(self):
        assert pp.Text('Hello').text() == 'Hello'

    def test_dynamic(self):
        fields = (pp.Field('id', type=pd.Integer()), pp.Field('a', type=pd.String()),
                  pp.Field('b', type=pd.Integer()))
        row = pp.PresentedRow(fields, pd.Data([pd.ColumnSpec(f.id(), f.type()) for f in fields],
                                              pd.ColumnSpec('id', pd.Integer())),
                              None, new=True, prefill={'a': 'x', 'b': 3})
        # A function is wrapped by `computer` with dependencies given by its arguments.
        text = pp.Text(lambda row, a, b: '%s=%d' % (a, b)).text()
        assert isinstance(text, pp.Computer)
        assert text.depends() == ('a', 'b')
        assert text(row) == 'x=3'
        # A Computer instance is used as is.
        computer = pp.Computer(lambda row: row['a'].value(), depends=('a',))
        assert pp.Text(computer).text() is computer

    def test_invalid(self):
        with pytest.raises(AssertionError):
            pp.Text(1)


class TestFields:

    def test_override(self):
        class LabeledField(pp.Field):
            def __init__(self, id, label, **kwargs):
                super(LabeledField, self).__init__(id, label + ':', **kwargs)

        fields = pp.Specification._Fields((
            pp.Field('a', 'A', type=pd.Integer(), width=5),
            pp.Field('b_c', 'B', type=pd.String()),
            pp.Field('x', 'X', type=pd.String(), virtual=True),
        ))
        fields.override(LabeledField('a', 'Aa'), pp.Field('b-c', 'Bc', dbcolumn='b_c'))
        assert [f.id() for f in fields] == ['a', 'b-c', 'x']
        a, bc = fields.get('a'), fields.get('b-c')
        assert (a.label(), a.width(), isinstance(a.type(), pd.Integer)) == ('Aa:', 5, True)
        assert (bc.label(), bc.dbcolumn(), isinstance(bc.type(), pd.String)) == \
            ('Bc', 'b_c', True)
        with pytest.raises(KeyError):
            fields.override(pp.Field('x'))


class TestPresentedRow:

    def setUp(self):
        self.longMessage = True

    def _enumerator(self, columns, data=()):
        return pd.DataEnumerator(pd.DataFactory(
            pd.MemData,
            [pd.ColumnSpec(c, pd.String()) for c in columns],
            data=data,
        ))

    def _row(self, fields=(), row=None, **kwargs):
        class Specification(pp.Specification):
            data_cls = pd.MemData
        Specification.fields = fields
        return pp.PresentedRow(fields, Specification().data_spec().create(), row, **kwargs)

    def _mega_row(self, new=False, row=None, singleline=False, **prefill):
        # TODO: This all-in-one row was historically used for all tests
        # but it proved to be problematic.  You can not see the definition
        # of the fields from paticular tests so it is hard to guess the test
        # logic.  Morover the specification is getting too complicated
        # and hard to maintain usable in all situations.  Thus new tests should
        # Define their own fields directly just for their purpose.

        class BigString(pd.String, pd.Big):
            pass

        class SpecialEnumerator(pd.FixedEnumerator):
            # This class is overriden just to allow definition of runtime_filter
            # and runtime_arguments for the same field (which is only important
            # to improve test coverage)

            def values(self, a=None):
                # Accepts argument a as returned by runtime_arguments.
                return super(SpecialEnumerator, self).values()

        fields = (
            pp.Field('a', type=pd.Integer(not_null=True)),
            pp.Field('b', type=pd.Integer(not_null=True,
                                          enumerator=SpecialEnumerator(range(101))),
                     runtime_filter=pp.computer(lambda r, a: lambda x: x % a == 0, validate=True),
                     runtime_arguments=pp.computer(lambda r, a: dict(a=a))),
            pp.Field('c', type=pd.Integer(not_null=True), default=lambda: 5),
            pp.Field('d', type=pd.Integer(),
                     editable=pp.computer(lambda r, total: total > 5 if total else False),
                     computer=pp.computer(lambda r, c: c * 2, validate=True)),
            pp.Field('fruit', type=pd.String(), codebook='Fruits', display='title',
                     null_display='none'),
            pp.Field('fruit_code', virtual=True, computer=pp.CbComputer('fruit', 'code')),
            pp.Field('range', type=pd.IntegerRange(),
                     visible=pp.computer(lambda r, a: a != 0)),
            pp.Field('total', type=pd.Integer(), virtual=True,
                     editable=pp.Editable.NEVER,
                     computer=pp.computer(lambda r, b, c: b + c, validate=True, fallback=0)),
            pp.Field('half_total', type=pd.Integer(), virtual=True,
                     editable=pp.Editable.NEVER,
                     computer=pp.computer(lambda r, total:
                                          total // 2 if total is not None else None)),
            pp.Field('x', type=pd.Integer(), virtual=True, default=88),
            pp.Field('password', type=pd.Password(), virtual=True),
            pp.Field('big', type=BigString(), virtual=True),
            pp.Field('array', type=pd.Array, inner_type=pd.String,
                     codebook='Fruits', display='title', virtual=True),
        )

        class Fruits(pytis.presentation.Specification):
            fields = (
                pp.Field('id'),
                pp.Field('title'),
                pp.Field('code', type=pd.Integer()),
                pp.Field('tropical', type=pd.Boolean()),
            )
            data_cls = pd.MemData
            data = (('apl', 'Apple', 123, False),
                    ('ban', 'Banana', 234, True),
                    ('str', 'Strawberry', 234, False),
                    ('org', 'Orange', 456, True))

        class TestResolver(pytis.util.Resolver):
            _specifications = {'Fruits': Fruits}

            def _get_object_by_name(self, name):
                try:
                    return self._specifications[name]
                except KeyError:
                    return super(TestResolver, self)._get_object_by_name(name)

        pytis.config.resolver = TestResolver()
        return self._row(fields, row=row, new=new, singleline=singleline, prefill=prefill)

    def _data_row(self, row, **values):
        return pd.Row([(f.id(), pd.Value(f.type(), values.get(f.id())))
                       for f in row.fields() if not f.virtual()])

    def _check_values(self, row, **kwargs):
        for key, value in kwargs.items():
            rvalue = row[key].value()
            if isinstance(row[key].type(), pd.Range) and rvalue is not None:
                rvalue = tuple(rvalue)
            assert rvalue == value

    def test_init(self):
        row = self._mega_row(new=True)
        self._check_values(row, a=None, b=None, c=5, d=10, total=0, x=88, range=None)
        row = self._mega_row()
        self._check_values(row, a=None, b=None, c=None, d=None, total=None)
        data_row = self._data_row(row, a=4, b=100, c=77, d=18, range=(1, 8))
        row = self._mega_row(row=data_row, new=True)
        self._check_values(row, a=4, b=100, c=77, d=18, x=88, total=177, range=(1, 8))
        row = self._mega_row(row=data_row)
        self._check_values(row, a=4, b=100, c=77, d=18, x=None, total=177)

    def test_str(self):
        class BigString(pd.String, pd.Big):
            pass
        row = self._row((
            pp.Field('x', type=pd.Integer(not_null=True)),
            pp.Field('y', type=pd.Integer(), default=88),
            pp.Field('passwd', type=pd.Password()),
            pp.Field('data', type=BigString()),
        ), new=True, prefill=dict(x=1, y=3, passwd='secret', data=1024 * 'x'))
        assert unistr(row) == '<PresentedRow: x=1, y=3, passwd=***, data=<BigString 1 kB>>'

    def test_str_uninitialized(self):
        row = self._row((pp.Field('x'), pp.Field('y')))
        delattr(row, '_row')
        assert re.match(r'<PresentedRow: [0-9a-h]+>', unistr(row))

    def test_prefill(self):
        row = self._mega_row(new=True, a=1, b=pd.ival(3), d=77)
        self._check_values(row, a=1, b=3, c=5, d=77, x=88)

    def test_new(self):
        row = self._row((pp.Field('x'), pp.Field('y')))
        assert not row.new()
        row = self._row((pp.Field('x'), pp.Field('y')), new=True)
        assert row.new()

    def test_key(self):
        row = self._row((pp.Field('x', type=pd.Integer(not_null=True)), pp.Field('y')))
        assert row.key() == (pd.Value(pd.Integer(not_null=True), None),)
        row['x'] = 1
        assert row.key() == (pd.Value(pd.Integer(not_null=True), 1),)

    def test_fields(self):
        fields = (pp.Field('x'), pp.Field('y'))
        row = self._row(fields)
        assert row.fields() == fields

    def test_keys(self):
        row = self._row((pp.Field('x'), pp.Field('y')))
        assert sorted(row.keys()) == ['x', 'y']

    def test_resolver(self):
        row = self._row((pp.Field('x'), pp.Field('y')))
        assert row.resolver() == pytis.config.resolver

    def test_data(self):
        row = self._row((pp.Field('x'), pp.Field('y')))
        assert isinstance(row.data(), pd.MemData)

    def test_set_transaction(self):
        row = self._row((pp.Field('x'), pp.Field('y')))
        assert row.transaction() == None
        # TODO: This whole test file tries to avoid using a real database connection,
        # so we can't create a real transaction here.  Using 'x' is invalid for
        # real use but it stil verifies that set_transaction works as long as
        # set_transaction doesn't validate its argument.
        transaction = 'x'  # pd.transaction()
        row.set_transaction(transaction)
        assert row.transaction() == transaction

    def test_original_row(self):
        r = pd.Row([(k, pd.Value(pd.Integer(), v)) for k, v in
                    dict(a=None, b=6, c=None, d=3).items()])
        row = self._mega_row(new=True, row=r, b=22, c=33, d=44)
        r1 = row.original_row()
        self._check_values(r1, a=None, b=22, c=33, d=44)
        r2 = row.original_row(initialized=False)
        self._check_values(r2, a=None, b=6, c=None, d=3)

    def test_prefill_default(self):
        row = self._mega_row(new=True, b=22, c=33, d=44, x=55)
        self._check_values(row, b=22, c=33, d=44, x=55)

    def test_setitem(self):
        row = self._mega_row()
        self._check_values(row, a=None, b=None, c=None, d=None)
        row['a'] = 5
        self._check_values(row, a=5, b=None, c=None, d=None)
        row['b'] = 10
        self._check_values(row, a=5, b=10, c=None, d=None)
        row['c'] = 20
        self._check_values(row, a=5, b=10, c=20, d=40, total=30)
        row['d'] = 30
        self._check_values(row, a=5, b=10, c=20, d=30, total=30)
        row['total'] = 3
        self._check_values(row, a=5, b=10, c=20, d=30, total=3)
        row['array'] = ('apl', 'str')
        assert [v.value() for v in row['array'].value()] == ['apl', 'str']
        with pytest.raises(TypeError):
            row['c'] = 'x'
        with pytest.raises(TypeError):
            row['c'] = pd.sval('x')
        with pytest.raises(TypeError):
            row['array'] = (1, 2)

    def test_get(self):
        row = self._mega_row(new=True, a=4)
        assert row.get('a').value() == 4
        assert row.get('aaa') is None
        assert row.get('aaa', default=10) == 10

    def test_computer(self):
        row = self._mega_row(new=True, b=3)
        assert row.get('total', lazy=True).value() is None
        self._check_values(row, d=10, total=8, half_total=4)
        row['c'] = 100
        self._check_values(row, d=200, total=103, half_total=51)
        row['a'] = 4
        row['b'] = 100
        row['c'] = 88
        row['range'] = (8, 9)
        assert row.get('total', lazy=True).value() == 103
        self._check_values(row, a=4, b=100, c=88, total=188)
        row['b'] = None
        self._check_values(row, total=0, d=176)
        row['c'] = None
        self._check_values(row, total=0, d=176)
        row['c'] = 2
        self._check_values(row, total=0, d=4)
        row['b'] = 1
        self._check_values(row, total=3, d=4)

    def test_binary_computer(self):
        a = b'\x04\x00\x00\x05\x00\x19\x00'
        b = b'\x00\x05\x04\xa4\xbb\x10\x00'
        row = self._row((
            pp.Field('x', type=pd.String()),
            pp.Field('data', type=pd.Binary(not_null=True),
                     computer=pp.computer(lambda r, x: x == 'a' and a or x == 'b' and b or None)),
        ))
        assert row['data'].value() is None
        row['x'] = pd.sval('a')
        assert row['data'].value() == a
        assert isinstance(row['data'].value(), pd.Binary.Data)
        row['x'] = pd.sval('b')
        assert row['data'].value() == b

    def test_recursive_computer_validation(self):
        fields = (
            pp.Field('a', type=pd.Integer(not_null=True),
                     computer=pp.computer(lambda r, b: 2 * b, validate=True)),
            pp.Field('b', type=pd.Integer(not_null=True,
                                          enumerator=pd.FixedEnumerator(range(101))),
                     runtime_filter=pp.computer(lambda r, a: lambda x: x % a == 0, validate=True)),
        )
        # The computer for 'a' is called to compute the initial value and will lead to recursion
        # because it requires validation of 'b' which needs the value of 'a'...
        with pytest.raises(RuntimeError):
            self._row(fields, new=True)

        class Specification(pp.Specification):
            pass
        Specification.fields = fields
        # ViewSpec initialization should detect the cyclic dependency.
        with pytest.raises(AssertionError):
            Specification().view_spec()

        class Specification2(Specification):

            def _customize_fields(self, fields):
                fields.modify('b', runtime_filter=pp.computer(lambda r, a: lambda x: x % a == 0,
                                                              validate=True, novalidate=('a',)))
        row = self._row(Specification2().view_spec().fields(), new=True)
        # 'a' is None so runtime_filter will try to compute x % None (because 'a' is not validated).
        with pytest.raises(TypeError):
            row.enumerate('b')

    def test_cb_computer(self):
        row = self._mega_row(new=True, fruit='str')
        assert isinstance(row.type('fruit_code'), pytis.data.Integer)
        assert row['fruit_code'].value() == 234

    def test_prefill_computer(self):
        row = self._mega_row(new=True, b=2, c=2, total=88)
        self._check_values(row, b=2, c=2, total=88, half_total=44)

    def test_validation(self):
        row = self._mega_row()
        assert row.validate('a', '2') is None
        assert row.validate('b', '2.3') is not None
        assert row.validate('c', '8') is None
        assert row.validate('d', '12') is None
        self._check_values(row, a=2, b=None, c=8, d=12, total=0)
        assert row.invalid_string('a') is None
        assert row.invalid_string('b') == '2.3'
        assert row.validate('b', '12') is None
        assert row.invalid_string('b') is None
        assert row.validate('range', ('2', '12')) is None
        self._check_values(row, b=12, c=8, total=20, range=(2, 12))
        assert row.validate('range', ('2', 'x12')) is not None
        self._check_values(row, range=(2, 12))
        assert row.invalid_string('range') == ('2', 'x12')

    def test_set_row(self):
        row = self._mega_row(new=True)
        self._check_values(row, a=None, b=None, c=5, total=0, half_total=0)
        row.set_row(self._data_row(row, b=10, c=20))
        self._check_values(row, a=None, b=10, c=20, total=30, half_total=15)
        row.set_row(None)
        self._check_values(row, a=None, b=None, c=5, total=0, half_total=0)
        row = self._mega_row()
        self._check_values(row, a=None, b=None, c=None, total=None, half_total=None)
        row.set_row(self._data_row(row, b=10, c=20))
        self._check_values(row, a=None, b=10, c=20, total=30, half_total=15)
        row.set_row(None)
        self._check_values(row, a=None, b=None, c=None, total=None, half_total=None)

    def test_editable(self):
        row = self._mega_row(b=2, c=1)
        assert row.editable('a')
        assert not row.editable('d')
        row['b'] = 5
        assert row.editable('d')

    def test_visible(self):
        row = self._mega_row(a=0, new=True)
        assert row.visible('a')
        assert not row.visible('range')
        row['a'] = 1
        assert row.visible('range')

    def test_callback(self):
        row = self._mega_row(new=True, b=3)
        changed = []

        def callback(id):
            def cb():
                row[id].value()
                changed.append(id)
            return cb
        for id in ('a', 'b', 'c', 'd', 'total', 'half_total'):
            row.register_callback(row.CALL_CHANGE, id, callback(id))
        # self._check_values(row, d=10, total=8, half_total=4)
        # assert 'd' in changed and 'total' in changed and 'half_total' in changed, changed
        # del changed[0:len(changed)]
        row['c'] = 100
        # self._check_values(row, d=200, total=103, half_total=51.5)
        assert 'd' in changed
        assert 'total' in changed
        assert 'half_total' in changed
        del changed[0:len(changed)]
        row.set_row(self._data_row(row, a=1, b=10, c=20, d=30))
        assert 'a' in changed
        assert 'b' in changed
        assert 'c' in changed
        assert 'd' in changed
        assert 'total' in changed
        assert 'half_total' in changed

    def test_unregister_callback(self):
        row = self._mega_row(new=True, b=3)
        changed = []
        row.register_callback(row.CALL_CHANGE, 'c', lambda: changed.append(1))
        row['c'] = 100
        assert changed == [1]
        row.unregister_callback(row.CALL_CHANGE, 'c')
        row.unregister_callback(row.CALL_CHANGE, 'c')
        row['c'] = 200
        assert changed == [1]
        row.register_callback(row.CALL_CHANGE, 'c', lambda: changed.append(2))
        row['c'] = 300
        assert changed == [1, 2]

    def test_editability_callbacks(self):
        enabled = [None]  # we need a mutable object...
        row = self._mega_row(a=6)

        def callback():
            enabled[0] = row.editable('d')
        row.register_callback(row.CALL_EDITABILITY_CHANGE, 'd', callback)
        with pytest.raises(pytis.util.ProgramError):
            row.register_callback(row.CALL_EDITABILITY_CHANGE, 'd', lambda: None)
        assert enabled[0] is None
        row['a'] = 8
        assert enabled[0] is None
        row['c'] = 3
        assert not enabled[0]
        row['b'] = 2
        assert not enabled[0]
        row['b'] = 3
        assert row['total'].value() == 6
        assert enabled[0]
        row['c'] = 2
        assert row['total'].value() == 5
        assert not enabled[0]

    def test_editability_fallback(self):
        row = self._row((
            pp.Field('id', type=pd.Integer()),
            pp.Field('n', type=pd.Integer(not_null=True)),
            pp.Field('x', type=pd.Integer(),
                     editable=pp.computer(lambda r, n: n > 0, validate=True, fallback=False)),
        ), new=True)
        assert not row.editable('x')
        row['n'] = 1
        assert row.editable('x')
        # Regression: The fallback was returned once the value was computed.
        assert row.editable('x')

    def test_register_computed(self):
        row = self._row((
            pp.Field('id', type=pd.Integer()),
            pp.Field('a', type=pd.Integer()),
            pp.Field('b', type=pd.Integer()),
            pp.Field('total', type=pd.Integer(), virtual=True,
                     computer=pp.computer(lambda r, a, b: (a or 0) + (b or 0))),
        ), new=True, prefill={'a': 1, 'b': 2})
        computed = []
        computer = pp.computer(lambda r, total: 'Total: %d' % total)
        row.register_computed('text', computer)
        row.register_callback(row.CALL_COMPUTED_CHANGE, 'text',
                              lambda: computed.append(row.computed('text')))
        assert row.computed('text') == 'Total: 3'
        # Indirect dependency through the computed field.
        row['a'] = 5
        assert computed == ['Total: 7']
        row.set_row(None)
        assert computed == ['Total: 7', 'Total: 0']
        # Repeated registration of the same computer is ignored.
        row.register_computed('text', computer)
        with pytest.raises(pytis.util.ProgramError):
            row.register_computed('text', pp.computer(lambda r: ''))
        # The keys are independent of field identifiers.
        row.register_computed('a', pp.computer(lambda r, b: b and b * 10))
        row['b'] = 2
        assert row.computed('a') == 20
        assert row['a'].value() is None
        assert not row.depends('b', ('a',))

    def test_register_computed_validation(self):
        row = self._row((
            pp.Field('id', type=pd.Integer()),
            pp.Field('n', type=pd.Integer(not_null=True)),
        ), new=True)
        computed = []
        row.register_computed('x', pp.computer(lambda r, n: n * 2, validate=True, fallback=-1))
        row.register_callback(row.CALL_COMPUTED_CHANGE, 'x',
                              lambda: computed.append(row.computed('x')))
        assert row.computed('x') == -1
        row['n'] = 4
        assert row.computed('x') == 8
        state = row.save_state()
        row['n'] = 5
        assert computed == [8, 10]
        row.restore_state(state)
        assert computed == [8, 10, 8]

    def test_runtime_filter(self):
        def enum(row, key):
            return tuple(x for x, display in row.enumerate('b'))
        row = self._mega_row(a=20, b=0, c=5)
        assert enum(row, 'b') == (0, 20, 40, 60, 80, 100)

    def _filtered_codebook_row(self, **kwargs):
        # A codebook field restricted to its current value by its runtime filter
        # (as a codebook narrowed by a search field typically is), with computers
        # reading the codebook through cb_value() and enumerate().
        enumerator = self._enumerator(('id', 'title'),
                                      data=(('1', 'First'), ('2', 'Second'), ('3', 'Third')))

        def title(row, cb):
            value = row.cb_value('cb', 'title')
            return value.value() if value is not None else None
        fields = (
            pp.Field('cb', type=pd.String(enumerator=enumerator), display='title',
                     runtime_filter=pp.computer(lambda r, cb: pd.EQ('id', pd.sval(cb)))),
            pp.Field('title', type=pd.String(), computer=pp.computer(title)),
            pp.Field('n', type=pd.Integer(),
                     computer=pp.computer(lambda r, cb: len(r.enumerate('cb')))),
        )
        return self._row(fields, new=True, **kwargs)

    def test_set_row_runtime_filter(self):
        # Computers invoked by set_row() see the runtime filter of the new row,
        # also when the filter was evaluated for the previous row.
        row = self._filtered_codebook_row(prefill=dict(cb='1'))
        assert row['title'].value() == 'First'
        assert row.cb_value('cb', 'title').value() == 'First'
        row.set_row(None, reset=True, prefill=dict(cb='2'))
        assert row['title'].value() == 'Second'

    def test_set_row_runtime_filter_in_batch(self):
        # The same over a sequence of rows, as set by batch insertion, including
        # a repeated value followed by a different one.
        row = self._filtered_codebook_row(prefill=dict(cb='1'))
        for value, title in (('1', 'First'), ('1', 'First'), ('2', 'Second'), ('3', 'Third')):
            row.set_row(None, reset=True, prefill=dict(cb=value))
            assert row['title'].value() == title
            # Evaluate the filter as a form displaying the field does.
            row.cb_value('cb', 'title')

    def test_set_row_runtime_filter_enumerate(self):
        # Computers calling enumerate() see the enumeration of the new row.
        row = self._filtered_codebook_row(prefill=dict(cb='1'))
        assert row['n'].value() == 1
        assert row.enumerate('cb') == [('1', 'First')]
        row.set_row(None, reset=True, prefill=dict(cb=None))
        assert row['n'].value() == 0
        row.set_row(None, reset=True, prefill=dict(cb='3'))
        assert row['n'].value() == 1
        assert row.enumerate('cb') == [('3', 'Third')]

    def test_set_row_original_row(self):
        # Computers invoked by set_row(reset=True) see the new row as the
        # original row, not the original row of the previous row.
        row = self._row((
            pp.Field('a', type=pd.Integer()),
            pp.Field('orig_a', type=pd.Integer(),
                     computer=pp.computer(lambda r, a: r.original_row()['a'].value())),
            pp.Field('a_changed', type=pd.Boolean(),
                     computer=pp.computer(lambda r, a: r.field_changed('a'))),
        ), new=True, prefill=dict(a=1))
        for a in (1, 2, 3):
            row.set_row(None, reset=True, prefill=dict(a=a))
            assert row['orig_a'].value() == a
            assert row['a_changed'].value() is False
            assert not row.changed()

    def test_enumerate(self):
        row = self._mega_row()
        enum = [('apl', u'Apple'), ('ban', u'Banana'), ('str', u'Strawberry'), ('org', u'Orange')]
        assert row.enumerate('fruit') == enum
        assert row.enumerate('c') == None
        assert row.enumerate('array') == enum

    def test_enumeration_callbacks(self):
        called = []

        def callback():
            called.append(True)
        row = self._mega_row(a=0)
        row.register_callback(row.CALL_ENUMERATION_CHANGE, 'b', callback)
        row['a'] = 5
        assert len(called) == 1

    def test_has_key(self):
        row = self._mega_row()
        assert 'a' in row
        assert 'half_total' in row
        assert 'blabla' not in row

    def test_changed(self):
        row = self._mega_row()
        assert not row.changed()
        row['b'] = 333
        assert row.changed()

    def test_field_changed(self):
        row = self._mega_row(b=3, c=8)
        assert not row.field_changed('a')
        assert not row.field_changed('b')
        assert not row.field_changed('c')
        row['b'] = 7
        assert not row.field_changed('a')
        assert row.field_changed('b')
        assert not row.field_changed('c')
        assert row.validate('a', '3.4') is not None
        assert row.field_changed('a')
        assert row.validate('a', '') is not None
        assert not row.field_changed('a')

    def test_format(self):
        row = self._mega_row(singleline=True, range=(8, 9))
        r1 = row.format('range')
        r2 = row.format('range', single=False)
        assert r1 == u'8 — 9'
        assert r2 == ('8', '9')

    def test_codebook(self):
        row = self._mega_row()
        assert row.codebook('a') is None
        assert row.codebook('b') is None
        assert row.codebook('fruit') == 'Fruits'

    def test_cb_value(self):
        row = self._mega_row(fruit='apl')
        assert row.cb_value('fruit', 'title').value() == 'Apple'
        assert row.cb_value('fruit', 'code').value() == 123
        row['fruit'] = 'ban'
        assert row.cb_value('fruit', 'title').value() == 'Banana'

    def test_display(self):
        row = self._mega_row(fruit='str')
        assert row.display('a') == ''
        assert row.display('fruit') == 'Strawberry'
        row['fruit'] = 'apl'
        assert row.display('fruit') == 'Apple'
        row['fruit'] = None
        assert row.display('fruit') == 'none'
        row['array'] = ('apl', 'str')
        assert row.display('array') == 'Apple, Strawberry'

    def test_prefer_display(self):
        row = self._mega_row()
        assert not row.prefer_display('a')

    def test_display_functions(self):
        enumerator = self._enumerator(('id', 'title', 'letter'),
                                      data=(('1', 'First', 'A'), ('2', 'Second', 'B')))
        fields = (
            pp.Field('a'),
            pp.Field('b', type=pd.String(enumerator=enumerator),
                     display=lambda x: '-' + x + '-'),
            pp.Field('c', type=pd.String(enumerator=enumerator),
                     display=lambda row: row['title'].value().lower()),
        )
        row = self._row(fields, None, new=True, prefill=dict(b='1', c='2'))
        assert row.display('b') == '-1-'
        assert row.display('c') == 'second'

    def test_inline_display(self):
        enumerator = self._enumerator(('id', 'title', 'letter'),
                                      data=(('1', 'First', 'A'), ('2', 'Second', 'B')))
        fields = (
            pp.Field('a', type=pd.String(enumerator=enumerator), display='title',
                     inline_display='b', null_display='-'),
            pp.Field('b', type=pd.String()),
        )
        row = self._row(fields, new=True, prefill=dict(a='1', b='FIRST'))
        assert row.display('a') == 'FIRST'
        assert row.display('a', export=lambda x: x.value().lower()) == 'first'
        row['b'] = None
        assert row.display('a') == '-'

    def test_depends(self):
        row = self._mega_row()
        assert not row.depends('a', (x for x in row.keys() if x != 'b'))
        assert not row.depends('b', ('a', 'b', 'c'))
        assert not row.depends('c', ('b',))
        assert not row.depends('b', ('c',))
        assert row.depends('b', ('d',))
        assert row.depends('b', ('a', 'b', 'c', 'd'))
        assert row.depends('c', ('d',))
        assert not row.depends('d', row.keys())
        assert not row.depends('x', row.keys())
        assert row.depends('total', ('half_total', 'd'))
        assert not row.depends('total', ('a', 'b', 'c', 'x', 'total'))
        assert not row.depends('half_total', any)
        assert row.depends('fruit', ('fruit_code',))

    def test_filename(self):
        row = self._row((
            pp.Field('x', default='aaa'),
            pp.Field('y', filename='x'),
            pp.Field('z', filename=lambda r: 'file_%s.pdf' % r['x'].value()),
        ), new=True)
        assert row.filename('x') == None
        assert row.filename('y') == 'aaa'
        assert row.filename('z') == 'file_aaa.pdf'

    def test_virtual_field_type_class(self):
        row = self._row((
            pp.Field('a', type=pytis.data.Integer),
        ))
        assert isinstance(row.type('a'), pytis.data.Integer)

    def test_invalid_codebook_field_type(self):
        row = self._row((
            pp.Field('a', codebook='InvalidName'),
        ))
        assert isinstance(row.type('a'), pytis.data.String)

    def test_permissions(self):
        data = pd.RestrictedMemData(
            [pd.ColumnSpec(c, pd.String()) for c in ('x', 'y', 'z')],
            access_rights=pd.AccessRights(
                ('x', (None, pd.Permission.ALL)),
                ('y', (None, pd.Permission.VIEW)),
                ('z', ((), pd.Permission.ALL))),
        )
        row = pp.PresentedRow((
            pp.Field('x'),
            pp.Field('y'),
            pp.Field('z'),
            pp.Field('zz', virtual=True, computer=pp.computer(lambda r, z: '-' + z + '-')),
        ), data, None, new=True)
        assert row.permitted('x', pd.Permission.VIEW)
        assert row.permitted('x', True)
        assert row.permitted('y', pd.Permission.VIEW)
        assert not row.permitted('y', pd.Permission.UPDATE)
        assert not row.permitted('z', pd.Permission.VIEW)
        protected_row = row.protected()
        with pytest.raises(protected_row.ProtectionError):
            protected_row['z'].value()
        with pytest.raises(protected_row.ProtectionError):
            protected_row['zz'].value()
        # Cover special cases for a non-permitted field in various methods.
        assert row.get('z', secure=True) is None
        assert row.display('z') == ''
        assert row.enumerate('z') == []
        assert not row.editable('z')

    def test_completer(self):
        import locale
        completer = self._enumerator(
            ('x',),
            data=(('Apple',), ('Bananas',), ('Basil',), ('Bacardi',), ('Cinamon',)),
        )
        fields = (
            pp.Field('a', type=pd.Integer(not_null=True)),
            pp.Field('x0', type=pd.String(enumerator=pd.FixedEnumerator(('a', 'b', 'c')))),
            pp.Field('x1', type=pd.String(), completer=('yes', 'no', 'maybe')),
            pp.Field('x2', type=pd.String(), completer=completer,
                     runtime_filter=pp.computer(lambda r, a:
                                                pd.NE('x', pd.sval('Bacardi'))
                                                if a == 1 else None)),
            pp.Field('x3', type=pd.String(), completer=('Luděk', 'Eda', 'Čočkin', 'Franta', 'Adam')),
        )
        row = self._row(fields, new=True)
        assert not row.has_completer('a')
        assert row.has_completer('x0')
        assert row.has_completer('x1', static=True)
        assert row.has_completer('x2')
        assert not row.has_completer('x2', static=True)
        assert row.completions('a') == []
        assert row.completions('x0') == ['a', 'b', 'c']
        assert row.completions('x1') == ['maybe', 'no', 'yes']
        assert row.completions('x1', prefix='y') == ['yes']
        assert row.completions('x2') == ('Apple', 'Bananas', 'Basil', 'Bacardi', 'Cinamon')
        assert row.completions('x2', prefix='ba') == ('Bananas', 'Basil', 'Bacardi')
        row['a'] = 1
        assert row.completions('x2', prefix='ba') == ('Bananas', 'Basil')
        if sys.platform != 'darwin':
            # Locale aware sorting doesn't work on macOS as noted in PresentedRow.completions().
            locale.setlocale(locale.LC_COLLATE, 'C')
            assert row.completions('x3') == ['Adam', 'Eda', 'Franta', 'Luděk', 'Čočkin']
            locale.setlocale(locale.LC_COLLATE, 'cs_CZ.UTF-8')
            assert row.completions('x3') == ['Adam', 'Čočkin', 'Eda', 'Franta', 'Luděk']

    def test_unique(self):
        data = pd.MemData(
            (pd.ColumnSpec('a', pd.String(not_null=True, unique=True)),),
            data=(('1',), ('2',), ('3',)),
        )
        row = pp.PresentedRow((pp.Field('a'),), data, None, new=True)
        assert row.validate('a', '1') is not None
        assert row.validate('a', '4') is None

    def test_attachment_storage(self):
        storage = pytis.presentation.AttachmentStorage()
        row = self._row((
            pp.Field('a', type=pd.String()),
            pp.Field('b', type=pd.String(), attachment_storage=storage),
            pp.Field('c', type=pd.String(), attachment_storage=lambda row: storage),
        ))
        assert row.attachment_storage('a') is None
        assert row.attachment_storage('b') == storage
        assert row.attachment_storage('c') == storage

    # Tests for previously existing bugs.  These tests help fixing the bugs
    # and prevent their future re-appearance.

    def test_validation_order(self):
        # This test reproduces a previously existing bug in computer input
        # validation dependencies.
        fields = (
            pp.Field('a', type=pd.String(not_null=True)),
            pp.Field('b', type=pd.String(not_null=True, maxlen=1),
                     computer=pp.computer(lambda r, a: a[0].upper(), validate=True)),
            pp.Field('c', type=pd.String(enumerator=pd.FixedEnumerator(range(10)), not_null=True),
                     computer=pp.computer(lambda r, b: str(ord(b) % 10), validate=True)),
        )
        row = self._row(fields, new=True)
        row.validate('a', 'foo')
        assert row['b'].value() == 'F'
        assert row['c'].value() == '0'
        # Set 'b' to an invalid value (violates maxlen=1).
        row.validate('b', 'xxx')

        def cb():
            # This used to fail when the computer for 'c' was not called
            # due to invalid value of 'b' (when 'b' validity was not refreshed
            # correctly).
            assert row['c'].value() == '6'
        row.register_callback(row.CALL_CHANGE, 'c', cb)
        row.validate('a', 'bar')

    def test_validation_cache(self):
        # This test reproduces a previously existing bug in validation result caching.
        enumerator = self._enumerator(('id', 'title'), data=(('1', 'First'), ('2', 'Second')))
        row = self._row((
            pp.Field('a', type=pd.String(not_null=True, enumerator=enumerator)),
        ))
        assert not row.validate('a', '3') is None
        data = enumerator._data  # There is currently no need to make this public elsewhere.
        data.insert(pd.Row((('id', pd.sval('3')), ('title', pd.sval('Third')))))
        assert row.validate('a', '3') == None

    def test_cbcomputer_display(self):
        enumerator = self._enumerator(('id', 'title'), data=(('1', 'First'), ('2', 'Second')))
        fields = (
            pp.Field('a', type=pd.String(enumerator=enumerator), display='title'),
            pp.Field('b', computer=pp.CbComputer('a', 'title')),
        )
        row = self._row(fields)
        row['a'] = '1'
        assert row.display('a') == 'First'
        assert row.display('b') == ''

    def test_editable_always_bool(self):
        row = self._row((
            pp.Field('a', type=pd.String()),
            pp.Field('b', type=pd.Integer()),
            pp.Field('c', editable=pp.computer(lambda r, a, b: a or b)),
        ))
        for a, b, editable in (
                (None, None, False),
                ('', None, False),
                (None, 0, False),
                ('', 0, False),
                (None, 1, True),
                ('', 5, True),
                ('x', None, True),
                ('y', 8, True),
        ):
            row['a'] = a
            row['b'] = b
            assert row.editable('c') is editable

    def test_prefill_untouched(self):
        row = self._row((
            pp.Field('a', type=pd.Integer()),
            pp.Field('b', type=pd.Integer()),
        ))
        prefill = dict(a=5, b=8)
        row.set_row(None, reset=True, prefill=prefill)
        assert prefill == dict(a=5, b=8)

    def test_keyerror(self):
        row = self._row((
            pp.Field('x', type=pd.Integer()),
            pp.Field('y', type=pd.Integer(), computer=pp.computer(lambda r, x: x + r['z'].value())),
        ))
        with pytest.raises(KeyError) as exc_info:
            row['a']
        assert exc_info.value.args[0] == 'a'
        assert row.get('a') is None
        row['x'] = pd.ival(1)
        with pytest.raises(KeyError) as exc_info:
            row['y']
        assert exc_info.value.args[0] == 'z'
        row['x'] = pd.ival(2)
        with pytest.raises(KeyError) as exc_info:
            row.get('y')
        assert exc_info.value.args[0] == 'z'
        row['x'] = pd.ival(3)
        with pytest.raises(KeyError) as exc_info:
            row.format('y')
        assert exc_info.value.args[0] == 'z'


        with pytest.raises(KeyError):
            # New row raises the KeyError already in construction time.
            row = self._row((
                pp.Field('x', type=pd.Integer(), computer=pp.computer(lambda r: r['xx'].value())),
            ), new=True)


class TestNestedRows:

    class Items(pp.Specification):
        fields = (
            pp.Field('item_id', type=pd.Integer()),
            pp.Field('invoice_id', type=pd.Integer()),
            pp.Field('description', type=pd.String()),
            pp.Field('price', type=pd.Integer()),
        )
        data_cls = pd.MemData
        data = ((1, 10, 'A', 100), (2, 10, 'B', 200), (3, 11, 'C', 300), (4, 10, 'D', 50))

    class OrderedItems(pp.Specification):
        fields = (
            pp.Field('item_id', type=pd.Integer()),
            pp.Field('invoice_id', type=pd.Integer()),
            pp.Field('position', type=pd.Integer()),
            pp.Field('price', type=pd.Integer()),
            pp.Field('label', virtual=True,
                     computer=pp.computer(lambda r, position: 'Item %s' % position)),
        )
        data_cls = pd.MemData
        data = ((1, 10, 1, 100), (2, 10, 2, 200), (3, 10, 3, 50))

    @pytest.fixture(autouse=True)
    def resolver(self):
        specifications = {'Items': self.Items, 'OrderedItems': self.OrderedItems}

        class TestResolver(pytis.util.Resolver):
            def _get_object_by_name(self, name):
                if name in specifications:
                    return specifications[name]
                return super(TestResolver, self)._get_object_by_name(name)
        resolver = pytis.config.resolver
        pytis.config.resolver = TestResolver()
        yield
        pytis.config.resolver = resolver

    def _row(self, nested_rows, row=None, minlen=None, **kwargs):
        class Invoices(pp.Specification):
            fields = (
                pp.Field('invoice_id', type=pd.Integer()),
                pp.Field('items', nested_rows=nested_rows, minlen=minlen),
                pp.Field('total', type=pd.Integer(), virtual=True,
                         computer=pp.computer(lambda r, items: sum(i['price'].value() or 0
                                                                   for i in items))),
            )
            data_cls = pd.MemData
        spec = Invoices()
        if isinstance(row, dict):
            row = pd.Row([(k, pd.ival(v)) for k, v in row.items()])
        return pp.PresentedRow(spec.view_spec().fields(), spec.data_spec().create(), row,
                               **kwargs)

    def _prices(self, row):
        return [item['price'].value() for item in row['items']]

    def test_new_row(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', rows=2,
                                      prefill=lambda r: dict(price=5)), new=True)
        assert str(row) == '<PresentedRow: invoice_id=None, items=<not loaded>, total=10>'
        assert type(row['items']) is pd.Value
        assert len(row['items'].value()) == 2
        assert len(row.nested('items')) == 2
        assert row['items'][0]['price'].value() == 5
        assert all(item.new() for item in row['items'])
        assert self._prices(row) == [5, 5]
        assert not row.changed()
        assert not row.field_changed('items')

    def test_no_rows(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', rows=0), new=True)
        assert row['items'].value() == ()
        assert row['total'].value() == 0
        row = self._row(pp.NestedRows('Items', 'invoice_id'))
        assert row['items'].value() == ()

    def test_existing_rows(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', prefill=lambda r: dict(price=5)),
                        row=dict(invoice_id=10))
        assert self._prices(row) == [100, 200, 50]
        assert [item.new() for item in row['items']] == [False, False, False]
        assert row['total'].value() == 350
        assert not row.changed()
        assert not row.field_changed('items')

    def test_modification(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', rows=1), new=True)
        changes = []
        row.register_callback(row.CALL_CHANGE, 'items', lambda: changes.append('items'))
        row.register_callback(row.CALL_CHANGE, 'total', lambda: changes.append('total'))
        row['items'][0]['price'] = 10
        assert row['total'].value() == 10
        assert changes == ['total']
        item = row.nested('items').append(price=20)
        assert item['price'].value() == 20
        assert self._prices(row) == [10, 20]
        assert row['total'].value() == 30
        assert changes == ['total', 'total', 'items']
        row.nested('items').insert(0, price=30)
        assert self._prices(row) == [30, 10, 20]
        row.nested('items').remove(item)
        assert self._prices(row) == [30, 10]
        del row.nested('items')[0]
        assert self._prices(row) == [10]
        assert row['total'].value() == 10
        with pytest.raises(ValueError):
            row.nested('items').remove(item)
        row['items'] = ()
        assert row['items'].value() == ()
        assert row['total'].value() == 0

    def test_nested(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', rows=1), new=True)
        items = row.nested('items')
        value = row['items']
        item = items.append()
        assert len(items) == 2
        assert items[1] is item
        assert list(items) == list(row['items'].value())
        # The value is a snapshot, the nested rows instance reflects the changes.
        assert len(value.value()) == 1
        with pytest.raises(TypeError):
            row.nested('total')

    def test_changed(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id'), row=dict(invoice_id=10))
        row['items'][0]['price'] = 10
        assert row.changed()
        assert row.field_changed('items')
        row = self._row(pp.NestedRows('Items', 'invoice_id'), row=dict(invoice_id=10))
        del row.nested('items')[0]
        assert row.changed()
        row = self._row(pp.NestedRows('Items', 'invoice_id'), row=dict(invoice_id=10))
        row.nested('items').append()
        assert row.changed()
        row.set_row(pd.Row([('invoice_id', pd.ival(11))]), reset=True)
        assert not row.changed()
        assert self._prices(row) == [300]

    def test_operations(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id'), row=dict(invoice_id=10))
        items = row['items'].value()
        row.nested('items').remove(items[0])
        items[1]['price'] = 20
        row.nested('items').append(item_id=5, description='E', price=60)
        row['invoice_id'] = 12  # Only to test that the current key is used for insertion.
        operations = [(method.__name__, args) for method, args in row.nested('items').operations()]
        assert [(name, len(args)) for name, args in operations] == [
            ('delete', 1), ('update', 2), ('insert', 1),
        ]
        assert operations[0][1][0][0].value() == 1
        assert operations[1][1][0][0].value() == 2
        assert [(k, v.value()) for k, v in operations[1][1][1].items()] == [('price', 20)]
        assert sorted((k, v.value()) for k, v in operations[2][1][0].items()) == [
            ('description', 'E'), ('invoice_id', 12), ('item_id', 5), ('price', 60),
        ]
        data = items[0].data()
        for method, args in row.nested('items').operations():
            method(*args)
        assert data.select_map(lambda r: (r['item_id'].value(), r['invoice_id'].value())) == [
            (2, 10), (3, 11), (4, 10), (5, 12),
        ]

    def test_new_row_operations(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', rows=2), new=True)
        row['invoice_id'] = 20
        operations = row.nested('items').operations()
        assert [method.__name__ for method, args in operations] == ['insert', 'insert']
        assert [args[0]['invoice_id'].value() for method, args in operations] == [20, 20]
        # The empty values are not inserted (to apply the database defaults).
        assert [list(args[0].keys()) for method, args in operations] == [['invoice_id']] * 2

    def test_copy(self):
        nested_rows = pp.NestedRows('Items', 'invoice_id')
        row = self._row(nested_rows, row=dict(invoice_id=10))
        copy = self._row(nested_rows, new=True, prefill=dict(items=row['items']))
        assert self._prices(copy) == [100, 200, 50]
        assert all(item.new() for item in copy['items'])
        assert [item['item_id'].value() for item in copy['items']] == [None, None, None]
        assert not any(a is b for a, b in zip(row['items'], copy['items']))

    def test_virtual(self):
        row = self._row(pp.NestedRows(fields=(
            pp.Field('id', type=pd.Integer()),
            pp.Field('price', type=pd.Integer()),
        ), rows=2), new=True)
        row['items'][0]['price'] = 5
        row['items'][1]['price'] = 7
        assert row['total'].value() == 12
        assert row.nested('items').operations() == []
        assert not row.changed()

    def test_position(self):
        row = self._row(pp.NestedRows('OrderedItems', 'invoice_id', position='position'),
                        row=dict(invoice_id=10))
        assert [i['label'].value() for i in row['items']] == ['Item 1', 'Item 2', 'Item 3']
        assert not row.changed()
        item = row.nested('items').insert(0, item_id=4, price=10)
        assert [i['label'].value() for i in row['items']] == [
            'Item 1', 'Item 2', 'Item 3', 'Item 4',
        ]
        assert [i['price'].value() for i in row['items']] == [10, 100, 200, 50]
        del row.nested('items')[2]
        row.nested('items').remove(item)
        assert [(i['price'].value(), i['position'].value()) for i in row['items']] == [
            (100, 1), (50, 2),
        ]
        operations = [(method.__name__, args) for method, args in row.nested('items').operations()]
        assert [name for name, args in operations] == ['delete', 'update']
        assert [(k, v.value()) for k, v in operations[1][1][1].items()] == [('position', 2)]

    def test_virtual_position(self):
        row = self._row(pp.NestedRows(fields=(
            pp.Field('id', type=pd.Integer()),
            pp.Field('position', type=pd.Integer(), virtual=True),
            pp.Field('price', type=pd.Integer(),
                     computer=pp.computer(lambda r, position: 10 * position)),
        ), rows=2, position='position'), new=True)
        assert row['total'].value() == 30
        assert not row.changed()
        first = row.nested('items').insert(0)
        assert [i['price'].value() for i in row['items']] == [10, 20, 30]
        assert row['total'].value() == 60
        last = row.nested('items').insert(-1)
        assert [i['position'].value() for i in row['items']] == [1, 2, 3, 4]
        assert row['items'][0] is first
        assert row['items'][2] is last

    def test_unknown_position(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', position='xxx'), new=True)
        with pytest.raises(pytis.util.ProgramError):
            row['items']

    def test_minlen(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', rows=0), new=True, minlen=1)
        assert row.type('items').check_constraints(row['items'].value()) is not None
        row.nested('items').append()
        assert row.type('items').check_constraints(row['items'].value()) is None

    def test_value(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id'), row=dict(invoice_id=10))
        value = row['items']
        assert value == pd.Value(row.type('items'), value.value())
        assert value[0]['price'].value() == 100
        assert [item['price'].value() for item in value] == [100, 200, 50]
        assert value.export() == ''

    def test_prefill_dicts(self):
        row = self._row(pp.NestedRows('OrderedItems', 'invoice_id', position='position'),
                        new=True, prefill=dict(items=(dict(price=10), dict(price=20))))
        assert self._prices(row) == [10, 20]
        assert [i['label'].value() for i in row['items']] == ['Item 1', 'Item 2']
        assert all(item.new() for item in row['items'])
        row = self._row(pp.NestedRows('Items', 'invoice_id'), row=dict(invoice_id=10),
                        prefill=dict(items=[row['items'][0], dict(price=30)]))
        assert self._prices(row) == [10, 30]
        assert all(item.new() for item in row['items'])

    def test_set_row_new(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id', rows=1), new=True)
        assert len(row['items'].value()) == 1
        row.set_row(pd.Row([('invoice_id', pd.ival(10))]), reset=True)
        assert row.new()
        assert len(row['items'].value()) == 1
        row.set_row(pd.Row([('invoice_id', pd.ival(10))]), reset=True, new=False)
        assert not row.new()
        assert self._prices(row) == [100, 200, 50]

    def test_state(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id'), row=dict(invoice_id=10))
        items = row['items'].value()
        row.nested('items').remove(items[0])
        items[1]['price'] = 20
        row.nested('items').append(price=60)
        state = row.save_state()
        operations = [(m.__name__, args) for m, args in row.nested('items').operations()]
        for i in range(2):
            row.set_row(pd.Row([('invoice_id', pd.ival(11))]), reset=True, new=True)
            assert self._prices(row) == [None]
            row.restore_state(state)
            assert not row.new()
            assert row['invoice_id'].value() == 10
            assert row['items'][0] is items[1]
            assert self._prices(row) == [20, 50, 60]
            assert row['total'].value() == 130
            assert row.changed()
            assert row.original_row()['invoice_id'].value() == 10
            assert [(m.__name__, args) for m, args in row.nested('items').operations()] == \
                operations
        row['invoice_id'] = 12
        assert row['invoice_id'].value() == 12
        row.restore_state(state)
        assert row['invoice_id'].value() == 10

    def test_state_not_loaded(self):
        row = self._row(pp.NestedRows('Items', 'invoice_id'), new=True,
                        prefill=dict(items=(dict(price=10),)))
        state = row.save_state()
        row.nested('items').append(price=20)
        row.restore_state(state)
        assert self._prices(row) == [10]
        assert row.new()
        assert not row.changed()

    def _inheriting_row(self, inherit, **kwargs):
        class Invoices(pp.Specification):
            fields = (
                pp.Field('invoice_id', type=pd.Integer()),
                pp.Field('customer', type=pd.String()),
                pp.Field('currency', type=pd.String(), virtual=True,
                         computer=pp.computer(lambda r, customer:
                                              'EUR' if customer == 'X' else 'CZK')),
                pp.Field('items', nested_rows=pp.NestedRows(fields=(
                    pp.Field('id', type=pd.Integer()),
                    pp.Field('price', type=pd.Integer()),
                    pp.Field('currency', type=pd.String()),
                    pp.Field('label', computer=pp.computer(lambda r, price, currency:
                                                           '%s %s' % (price, currency))),
                ), rows=1, inherit=inherit)),
            )
            data_cls = pd.MemData
        spec = Invoices()
        return pp.PresentedRow(spec.view_spec().fields(), spec.data_spec().create(), None,
                               new=True, **kwargs)

    def test_inherit(self):
        row = self._inheriting_row(('currency',))
        item = row['items'][0]
        item['price'] = 10
        assert item['label'].value() == '10 CZK'
        changes = []
        item.register_callback(item.CALL_CHANGE, 'label', lambda: changes.append('label'))
        row['customer'] = 'X'
        assert changes == ['label']
        assert item['label'].value() == '10 EUR'
        assert row.nested('items').append()['currency'].value() == 'EUR'
        row = self._inheriting_row(('currency',),
                                   prefill=dict(customer='X', items=[dict(price=5)]))
        assert row['items'][0]['label'].value() == '5 EUR'

    def test_inherit_mapping(self):
        row = self._inheriting_row({'price': 'invoice_id'}, prefill=dict(invoice_id=7))
        assert row['items'][0]['label'].value() == '7 None'
        row['invoice_id'] = 8
        assert row['items'][0]['price'].value() == 8

    def test_unknown_inherit(self):
        with pytest.raises(pytis.util.ProgramError):
            self._inheriting_row(('customer',))['items']
        with pytest.raises(pytis.util.ProgramError):
            self._inheriting_row({'currency': 'xxx'})


class TestViewerContent:

    def test_conversion(self):
        # The deprecated form of the specification is converted on the fly, so
        # that the rest of the code only deals with 'ViewerContent' instances.
        def binding(**kwargs):
            return pp.Binding('x', 'X', **kwargs).content()
        content = (lambda row: 'x')
        assert isinstance(binding(content=content), pp.WebContent)
        assert isinstance(binding(content=content, content_type='html'), pp.WebContent)
        assert isinstance(binding(content=content, content_type='lcg'), pp.WebContent)
        assert isinstance(binding(content=content, content_type='uri'), pp.WebContent)
        assert isinstance(binding(content=content, content_type='pdf'), pp.PdfContent)
        assert isinstance(binding(uri=content), pp.WebContent)
        assert binding(content=content).content(row='x') == 'x'

    def test_column_conversion(self):
        # A string used to be the identifier of the main form column.
        def binding(**kwargs):
            return pp.Binding('x', 'X', **kwargs).content()
        assert isinstance(binding(content='c'), pp.WebColumnContent)
        assert isinstance(binding(content='c', content_type='uri'), pp.WebColumnContent)
        assert isinstance(binding(content='c', content_type='pdf'), pp.PdfColumnContent)
        assert binding(content='c', content_type='pdf').column() == 'c'

    def test_content(self):
        # The content may be a plain value or a function of the main form row.
        assert pp.WebContent('https://x.org').content(None) == 'https://x.org'
        assert pp.WebContent(lambda row: row).content('row') == 'row'

    def test_deprecated_uri_content_type(self):
        # The deprecated content type used to imply the same origin restriction,
        # which now has to be stated explicitly.
        content = (lambda row: 'https://x.org/a')
        for kwargs in (dict(content=content, content_type='uri'), dict(uri=content)):
            spec = pp.Binding('x', 'X', **kwargs).content()
            assert isinstance(spec, pp.WebContent)
            assert spec.restrict_navigation() == pp.SAME_ORIGIN
        column = pp.Binding('x', 'X', content='c', content_type='uri').content()
        assert isinstance(column, pp.WebColumnContent)
        assert column.restrict_navigation() == pp.SAME_ORIGIN

    def test_defaults(self):
        content = (lambda row: 'x')
        assert pp.WebContent(content).restrict_navigation() is None
        assert pp.WebContent(content).on_navigation() is None
        assert pp.WebContent(content).base_uri() == ''
        assert pp.WebContent(content).inline() is False

    def test_inline(self):
        # Only relevant on the web, where the content is displayed in an iframe
        # by default.
        assert pp.WebContent(lambda row: 'x', inline=True).inline() is True
        assert pp.WebColumnContent('c', inline=True).inline() is True

    def test_xml_content(self):
        # 'XMLContent' only marks the content as XML.  The conversion to HTML
        # is performed by the form (see 'pytis.util.xml_to_html').
        assert pp.XMLContent(lambda row: '<a/>').content(None) == '<a/>'
        assert pp.XMLContent(lambda row: '<a/>').style() == 'pastie'
        assert pp.XMLContent(lambda row: '<a/>', style='colorful').style() == 'colorful'
        assert isinstance(pp.XMLColumnContent('c'), pp.WebContent)

    def test_column_content_big_value(self):
        # 'pytis.data.Big' column values are not present in the form row, so
        # they are read from the database, but only the column itself is read.
        class BigString(pd.String, pd.Big):
            pass

        class Specification(pp.Specification):
            data_cls = pd.MemData
            fields = (pp.Field('id', type=pd.Integer(not_null=True)),
                      pp.Field('x', type=pd.String()),
                      pp.Field('data', type=BigString()))
        data = Specification().data_spec().create()
        row = pp.PresentedRow(Specification.fields, data,
                              pd.Row((('id', pd.Value(data.find_column('id').type(), 1)),
                                      ('x', pd.sval(None)))))
        data.insert(pd.Row([(c.id(), pd.Value(c.type(), {'id': 1, 'data': '<a/>'}.get(c.id())))
                            for c in data.columns()]))
        columns = []
        data_row = data.row

        def recording_row(key, **kwargs):
            columns.append(kwargs['columns'])
            return data_row(key, **kwargs)
        data.row = recording_row
        assert pp.WebColumnContent('data').content(row) == '<a/>'
        assert columns == [['id', 'data']]
        # An empty value of a non-Big column is not read from the database again.
        assert pp.WebColumnContent('x').content(row) is None
        assert columns == [['id', 'data']]

    def test_invalid_specification(self):
        content = (lambda row: 'x')
        with pytest.raises(AssertionError):
            # 'content_type' has no meaning together with a 'ViewerContent' instance.
            pp.Binding('x', 'X', content=pp.WebContent(content), content_type='uri')
        with pytest.raises(AssertionError):
            pp.Binding('x', 'X', content=content, content_type='nonsense')
        with pytest.raises(AssertionError):
            pp.Binding('x', 'X', name='Spec', binding_column='y',
                       content=pp.WebContent(content))
        with pytest.raises(AssertionError):
            pp.WebContent(content, on_navigation='not callable')
        with pytest.raises(AssertionError):
            pp.PdfColumnContent(lambda row: b'x')


class TestPrettyTypes:

    class CustomFoldable(pp.PrettyFoldable, pd.String):

        def __init__(self, **kwargs):
            super(TestPrettyTypes.CustomFoldable, self).__init__(tree_column_id='tree_order',
                                                                 subcount_column_id='tree_nsub',
                                                                 **kwargs)

    def test_instance(self):
        t = TestPrettyTypes.CustomFoldable(maxlen=5)
        assert t.maxlen() == 5
        assert t.tree_column_id() == 'tree_order'


class TestMergeMenus:

    class Handler(pp.CommandHandler):

        @classmethod
        def command_handler_instance(cls):
            return None

        @pp.Command.define
        def run(self, name=None):
            pass

    def _item(self, title, name):
        return pp.MenuItem(title, pp.Command(self.Handler.run, name=name))

    def _dump(self, items):
        return [(i.title, self._dump(i.items)) if isinstance(i, pp.Menu)
                else (i.title, i.command.args['name']) if isinstance(i, pp.MenuItem)
                else '-' for i in items]

    def test_merge(self):
        a = (pp.Menu('&Files', (self._item('Open', 'a'), pp.MenuSeparator(),
                                self._item('Close', 'b'))),
             pp.Menu('Help', (self._item('Guide', 'g'),)))
        b = (pp.Menu('Files', (self._item('Open', 'a'), pp.MenuSeparator(),
                               self._item('Open', 'x'), pp.MenuSeparator(),
                               pp.Menu('Sub', (self._item('S', 's'),)))),
             pp.Menu('Tools', (pp.MenuSeparator(), self._item('T', 't'), pp.MenuSeparator())))
        assert self._dump(pp.merge_menus(a, b)) == [
            ('&Files', [('Open', 'a'), '-', ('Close', 'b'), '-', ('Open', 'x'), '-',
                        ('Sub', [('S', 's')])]),
            ('Help', [('Guide', 'g')]),
            ('Tools', [('T', 't')]),
        ]

    def test_single(self):
        a = (pp.Menu('Files', (self._item('Open', 'a'),)),)
        assert self._dump(pp.merge_menus(a)) == [('Files', [('Open', 'a')])]
        assert pp.merge_menus() == ()



class TestHelp:

    def test_computer_descr(self):
        def f(row, a):
            """The sum
            of a."""
            return a

        @pp.help('Translatable help.')
        def g(row):
            """Developer documentation."""

        assert pp.computer(f).descr() == 'The sum\nof a.'
        assert pp.computer(g).descr() == 'Translatable help.'
        assert pp.computer(f, descr='Explicit.').descr() == 'Explicit.'
        assert pp.computer(validate=True, descr='Decorated.')(f).descr() == 'Decorated.'
        assert pp.computer(lambda row: None).descr() is None
        assert pp.Computer(f, depends=('a',)).descr() is None  # Only explicit.

    def test_method_descr(self):
        class Spec(object):
            @pp.help('Method help.')
            def _a(self, row, b):
                return b

            def _b(self, row):
                """Docstring help."""

        spec = Spec()
        assert pp.computer(spec._a).descr() == 'Method help.'
        assert pp.computer(spec._a).depends() == ('b',)
        assert pp.computer(spec._b).descr() == 'Docstring help.'

    def test_help_of_shared_functions(self):
        class Spec(object):
            def _a(self, row, b):
                """Docstring help."""
                return b

        def f(row, c):
            """Function help."""
            return c

        spec = Spec()
        a = pp.help('Field help.', spec._a)
        assert pp.computer(a).descr() == 'Field help.'
        assert pp.computer(a).depends() == ('b',)
        assert a(None, 3) == 3
        # The described function is not modified.
        assert pp.computer(spec._a).descr() == 'Docstring help.'
        g = pp.help('Wrapped.', f)
        assert g is not f and g(None, 2) == 2
        assert pp.computer(g).descr() == 'Wrapped.'
        assert pp.computer(g).depends() == ('c',)
        assert pp.computer(f).descr() == 'Function help.'
        # The decorator wraps bound methods too.
        assert pp.computer(pp.help('Decorated.')(spec._a)).descr() == 'Decorated.'

    def test_help_of_conditions(self):
        condition = pd.EQ('a', pd.ival(1))
        described = pp.help('Condition help.', condition)
        assert described is not condition and described == condition
        assert hash(described) == hash(condition)
        assert pp.help('Decorated.')(condition) == condition
        from pytis.presentation.spec import function_help
        assert function_help(described) == 'Condition help.'
        assert function_help(pp.help('Decorated.')(condition)) == 'Decorated.'
        assert function_help(condition) is None

    def test_help_of_values(self):
        from pytis.presentation.spec import function_help
        for value in (pd.sval('x'), pd.sval(None), pd.ival(1), pd.dtval(pd.DateTime.now().value())):
            described = pp.help('the value', value)
            assert described is not value and described == value
            assert hash(described) == hash(value)
            assert described.value() == value.value()
            assert described.export() == value.export()
            assert pd.EQ('a', described) == pd.EQ('a', value)
            assert function_help(described) == 'the value'
            assert function_help(value) is None
        assert function_help(pp.help('the value')(pd.ival(1))) == 'the value'

    def test_field_wraps_functions(self):
        def f(row, b):
            """Help."""
            return b
        field = pp.Field('a', computer=f, editable=f, visible=f, runtime_filter=f,
                         runtime_arguments=f, check=f)
        for computer in (field.computer(), field.editable(), field.visible(),
                         field.runtime_filter(), field.runtime_arguments(), field.check()):
            assert isinstance(computer, pp.Computer)
            assert computer.depends() == ('b',)
            assert computer.descr() == 'Help.'
        assert pp.Field('a', editable=pp.Editable.NEVER).editable() is False
        assert pp.Field('a', editable=pp.Editable.ONCE).editable().function() is pp.once
        assert pp.Field('a', visible=False).visible() is False

    def test_action_descr(self):
        def handler(row):
            """Docstring help."""

        @pp.help('Decorator help.')
        def handler2(row):
            """Developer documentation."""

        assert pp.Action('a', 'A', handler).descr() == 'Docstring help.'
        assert pp.Action('a', 'A', handler2).descr() == 'Decorator help.'
        assert pp.Action('a', 'A', handler, descr='Explicit.').descr() == 'Explicit.'
        assert pp.Action('a', 'A', lambda row: None).descr() is None
        assert pp.Action('a', 'A').descr() is None

    def test_specification_help(self):
        class Base(pp.Specification):
            """Docstring help."""
            fields = (pp.Field('a'),)

        @pp.help('Decorator help.')
        class Decorated(Base):
            """Developer documentation."""
            help = 'Attribute help.'

        class Derived(Decorated):
            pass

        class Attribute(Base):
            help = 'Attribute help.'

        assert Base().view_spec().help() == 'Docstring help.'
        assert Decorated().view_spec().help() == 'Decorator help.'
        assert Derived().view_spec().help() == 'Attribute help.'
        assert Attribute().view_spec().help() == 'Attribute help.'

    def test_specification_description(self):
        # The deprecated attribute 'description' is the first paragraph of the help.
        class Described(pp.Specification):
            """Docstring help."""
            description = 'Description.'
            fields = (pp.Field('a'),)

        class OnlyDescribed(pp.Specification):
            description = 'Description.'
            fields = (pp.Field('a'),)

        assert Described().view_spec().help() == 'Description.\n\nDocstring help.'
        assert OnlyDescribed().view_spec().help() == 'Description.'
        assert not hasattr(Described().view_spec(), 'description')


def test_formatted_text_lists():
    # TODO NOPY2: Remove, the lists are tested by test_formatted_text() in
    # pytis/help/test.py, which is skipped under Python 2.
    pytest.importorskip('lcg')
    from pytis.presentation.descriptions import HelpText, formatted_text
    text, complete = formatted_text(HelpText('  * first\n  * second\n'), width=40)
    assert 'first' in text and 'second' in text
    assert complete is True


class TestStyle:

    def test_colors(self):
        with pytest.raises(TypeError):
            pp.Style(background=20)
        with pytest.raises(TypeError):
            pp.Style(background={})
        with pytest.raises(TypeError):
            pp.Style(background=('a', 10, 20))
        with pytest.raises(ValueError):
            pp.Style(background='#1g2h3i')
        with pytest.raises(ValueError):
            pp.Style(background='fff')
        with pytest.raises(ValueError):
            pp.Style(background=(300, 10, 20))
        assert pp.Style(background='#fff') == pp.Style(background='#FFFFFF')
        assert pp.Style(background='#fff') == pp.Style(background=(255, 255, 255))
        assert pp.Style(background='#fff') == pp.Style(background=pp.Color.WHITE)
        assert pp.Style(background='#002e6a') == pp.Style(background=[0, 46, 106])
        assert pp.Style(background='#e00020') == pp.Style(background=(0xe0, 0x00, 0x20))

    def test_equality(self):
        assert pp.Style() == pp.Style()
        assert pp.Style(slanted=True) == pp.Style(slanted=True)
        assert (pp.Style(slanted=True, foreground='#fff') ==
                pp.Style(slanted=True, foreground='#FFF'))
        assert pp.Style(slanted=False) == pp.Style()
        assert pp.Style() != pp.Orientation()
        assert pp.Orientation() != pp.Style()
        assert pp.Style(slanted=True) != pp.Style(foreground='#fff')

    def test_label_and_descr(self):
        style = pp.Style(bold=True, label='Inactive', descr='Not valid.')
        assert style.label() == 'Inactive'
        assert style.descr() == 'Not valid.'
        # The label and the description don't affect the look.
        assert style == pp.Style(bold=True)
        assert hash(style) == hash(pp.Style(bold=True))
        assert (style + pp.Style(slanted=True)).label() is None

    def test_rules(self):
        class Row(dict):
            def __getitem__(self, key):
                return pd.Value(pd.Type(), dict.__getitem__(self, key))

        red = pp.Style(foreground=pp.Color.RED)
        gray = pp.Style(background=pp.Color.GRAY10)
        bold = pp.Style(bold=True)
        rules = (red.when(pd.LT('x', pd.ival(0))),
                 pp.StyleRule(gray, lambda row, y: y),
                 pp.StyleRule(bold))
        assert rules[0].style() is red
        field = pp.Field('a', style=rules)
        assert field.style_rules() == rules
        style = field.style()
        assert style(Row(x=-1, y=False)) == red
        assert style(Row(x=1, y=True)) == gray
        assert style(Row(x=1, y=False)) == bold
        assert pp.Field('a', style=rules[:2]).style()(Row(x=1, y=False)) is None
        assert pp.Field('a', style=red).style_rules() is None

        class Spec(pp.Specification):
            fields = (pp.Field('x'), pp.Field('y'))

            def row_styles(self):
                return rules
        view_spec = Spec().view_spec()
        assert view_spec.row_styles() == rules
        assert view_spec.row_style()(Row(x=-1, y=False)) == red
        assert pp.ViewSpec('V', (pp.Field('x'),)).row_styles() is None
        # The conditions which can't be evaluated fail immediately.
        with pytest.raises(pd.Data.UnsupportedOperation):
            red.when(pd.LTreeMatch('x', 'a'))

    def test_row_style_conflict(self):
        class Rules(pp.Specification):
            fields = (pp.Field('x'),)

            def row_styles(self):
                return (pp.Style(bold=True).when(None),)

        class Function(Rules):
            def row_style(self, row):
                return None

        class Derived(Function):
            pass

        class Disabled(Function):
            row_styles = None

        with pytest.raises(AssertionError) as e:
            Derived().view_spec()
        message = str(e.value)
        assert "Derived: Both 'row_style' (defined by " in message
        assert ".Function) and 'row_styles' (defined by " in message
        assert ".Rules) given." in message
        assert Disabled().view_spec().row_styles() is None

    def test_add(self):
        assert pp.Style() == pp.Style() + pp.Style()
        assert pp.Style() == pp.Style() + None
        assert pp.Style() == (None + pp.Style())
        assert pp.Style(bold=True) == (None + pp.Style(bold=True))
        assert (pp.Style(slanted=True, overstrike=True, foreground='#F00') ==
                pp.Style(slanted=True) + pp.Style(overstrike=True, foreground='#F00'))
        assert pp.Style(slanted=True) == pp.Style(slanted=True) + pp.Style(slanted=False)
        assert pp.Style(slanted=False) == pp.Style(slanted=False) + pp.Style(slanted=True)
        assert (pp.Style(overstrike=True, foreground='#000') ==
                pp.Style(foreground='#000') + pp.Style(overstrike=True, foreground='#F00'))

    def test_hash(self):
        cache = {
            pp.Style(): 'default',
            pp.Style(background='#ff4'): 'yellow bg',
            pp.Style(foreground='#f00', overstrike=True): 'red overstrike',
            pp.Style(foreground='#00f', slanted=True): 'blue slanted',
        }
        assert cache[pp.Style()] == 'default'
        assert cache[pp.Style(slanted=False)] == 'default'
        assert cache[pp.Style(slanted=False, overstrike=False)] == 'default'
        assert cache[pp.Style(background='#FF4')] == 'yellow bg'
        assert cache[pp.Style(foreground='#F00', overstrike=True)] == 'red overstrike'
        assert cache[pp.Style(foreground='#00F', slanted=True)] == 'blue slanted'
