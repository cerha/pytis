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

from __future__ import unicode_literals

import re

import pytest

import pytis
import pytis.data as pd
import pytis.output
import pytis.presentation as pp
import pytis.specifications

from pytis.specifications import Specifications, check_specification, dump_specification

RED = pp.Style(foreground=pp.Color.RED)


class Invoices(pp.Specification):
    public = True
    data_cls = pd.MemData
    title = "Invoices"
    fields = (
        pp.Field('id', "ID", type=pd.Integer()),
        pp.Field('price', "Price", type=pd.Integer(), width=8, descr="The total price."),
        pp.Field('note', "Note", type=pd.String(), editable=False,
                 computer=pp.computer(lambda r, price: str(price))),
    )
    columns = ('id', 'price')
    condition = pd.AND(pd.GT('price', pd.ival(0)), pd.NE('note', pd.sval("x")))
    cb = pp.CodebookSpec(display='note')

    def layout(self):
        return pp.VGroup('id', pp.HGroup('price', 'note', label="Details"))

    def row_styles(self):
        return (RED.when(lambda r, price: price > 5),)

    def actions(self):
        return (pp.Action('pay', "Pay", self._pay, visible=False),)

    def _pay(self, row):
        pass


class UnknownStyleField(Invoices):
    def _customize_fields(self, fields):
        fields.modify('price', style=(RED.when(pd.NOT(pd.EQ('missing', pd.ival(1)))),))

    def row_styles(self):
        return (RED.when(lambda r, price, paid: paid),)


class InvalidLayout(Invoices):
    def layout(self):
        return pp.VGroup('id', 'missing')


class _Base(Invoices):
    pass


class Private(Invoices):
    public = False


CLASSES = (Invoices, UnknownStyleField, InvalidLayout, _Base, Private)


class Resolver(object):
    def walk(self):
        return [('app.defs.Sales.' + cls.__name__, cls) for cls in CLASSES]

    def specification(self, name):
        return dict(self.walk())[name]()


@pytest.fixture
def resolver():
    # The command line sets also other options than the resolver.  They can't be
    # restored by 'monkeypatch', as it deletes the attributes not present in the
    # '__dict__' of the object (depending on the version of pytest).
    options = [(option, getattr(pytis.config, option))
               for option in ('resolver', 'dblisten', 'log_exclude')]
    pytis.config.resolver = Resolver()
    yield
    for option, value in options:
        setattr(pytis.config, option, value)


def test_names(resolver):
    def names(*args, **kwargs):
        return [name.split('.')[-1] for name in Specifications(*args, **kwargs).names()]
    assert names() == ['InvalidLayout', 'Invoices', 'UnknownStyleField']
    assert names(['Sales.Invoices']) == ['Invoices']
    assert names(['app.defs'], exclude=['InvalidLayout']) == ['Invoices', 'UnknownStyleField']
    assert names(['Sales']) == names()
    # Only whole components are matched.
    assert names(['Inv', 'ales.Invoices']) == []


def test_check():
    assert check_specification(Invoices()) == []
    assert check_specification(Invoices(), select=True) == []
    assert check_specification(UnknownStyleField(), database=False) == [
        "Unknown field 'paid' in the condition of the row style",
        "Unknown field 'missing' in the condition of the style of 'price'",
    ]
    with pytest.raises(AssertionError):
        check_specification(InvalidLayout())


def test_check_print(tmpdir):
    class Prints(Invoices):
        prints = (("Invoice", 'output.Sales.Invoice'),
                  ("List", 'output.Sales.List'),
                  ("Another list", 'output.Sales.List'),
                  ("Broken", 'output.Broken.List'),
                  pp.PrintAction('custom', "Custom", 'output.Sales.Unused',
                                 handler=lambda row: None))

    tmpdir.mkdir('output').join('__init__.py').write('')
    tmpdir.join('output', 'Sales.py').write('class Invoice(object):\n    pass\n')
    tmpdir.join('output', 'Broken.py').write('1 / 0\n')
    resolver = pytis.output.OutputResolver(str(tmpdir), pytis.config.resolver)
    errors = check_specification(Prints(), output_resolver=resolver)
    assert len(errors) == 2
    assert errors[0].startswith("Can't load the print specification 'output.Broken.List': "
                                "ZeroDivisionError: ")
    assert errors[1].startswith("Can't load the print specification 'output.Sales.List': ")
    # The print specifications are not checked without the resolver.
    assert check_specification(Prints()) == []


def test_dump():
    lines = dump_specification('Invoices', Invoices())
    assert all(line.startswith('Invoices ') for line in lines)
    lines = [line[len('Invoices '):] for line in lines]
    for line in (
            'title: "Invoices"',
            'columns: ["id", "price"]',
            'condition: AND(GT("price", 0), NE("note", "x"))',
            'row_styles: [StyleRule(style=Style(foreground=[255, 0, 0]), '
            'condition=Computer(<lambda>, depends=["price"]))]',
            'layout: VGroup',
            'layout:   HGroup "Details"',
            'layout:     "note"',
            'field price type: <Integer>',
            'field price width: 8',
            'field note editable: False',
            'field note computer: Computer(<lambda>, depends=["price"])',
            'action pay handler: _pay',
            'action pay visible: False',
    ):
        assert line in lines
    assert [line for line in lines if line.startswith('codebook: CodebookSpec(')]
    text = '\n'.join(lines)
    # Help texts and derived values are not included.
    assert 'total price' not in text
    assert 'dbcolumn' not in text
    assert 'column_label' not in text
    # The output doesn't depend on the process.
    assert not re.search('0x[0-9a-f]{4}', text)
    assert lines == [line[len('Invoices '):]
                     for line in dump_specification('Invoices', Invoices())]


def test_commands(resolver, monkeypatch, capsys):
    monkeypatch.setattr(pytis.config, 'add_command_line_options', lambda argv: None)

    def run(*args):
        status = pytis.specifications.cli.main(('--config', 'x') + args)
        out, err = capsys.readouterr()
        return status, out, err
    status, out, err = run('check', '--no-database', 'Invoices')
    assert (status, out) == (0, '')
    assert '1 specifications processed, 0 with errors.' in err
    status, out, err = run('check', '--no-database')
    assert (status, out) == (1, '')
    assert 'app.defs.Sales.InvalidLayout: AssertionError: ' in err
    assert "app.defs.Sales.UnknownStyleField: Unknown field 'paid' in" in err
    assert '3 specifications processed, 2 with errors.' in err
    status, out, err = run('dump', '--no-database', '--exclude', 'InvalidLayout')
    assert status == 0
    assert 'app.defs.Sales.Invoices title: "Invoices"\n' in out
    with pytest.raises(SystemExit):
        run('check', '--no-database', 'Missing')
    with pytest.raises(SystemExit):
        run('check', '--no-database', '--select')
