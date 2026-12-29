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

import io
import json
import os
import pytest
import re
import subprocess
import sys

lcg = pytest.importorskip('lcg')
help = pytest.importorskip('pytis.help.help')

# The Markdown export requires LCG with Markdown export (Python 3 only).
# TODO NOPY2: Remove the skipping and import pytis.help.markdown at the top.
requires_markdown = pytest.mark.skipif(not hasattr(lcg, 'MarkdownExporter'),
                                       reason="LCG without MarkdownExporter")


def markdown_exporter():
    import pytis.help.markdown
    return pytis.help.markdown.MarkdownExporter


@pytest.mark.parametrize(('uri', 'filename'), (
    ('help:application', 'index.md'),
    ('help:menu', 'index.md'),
    ('help:menu/demo/dialogs', 'index.md'),
    ('help:pytis', 'pytis/index.md'),
    ('help:pytis/filtering', 'pytis/filtering.md'),
    ('help:spec/cb.Countries', 'spec/cb.Countries.md'),
    ('help:spec/cb.Countries#fields', 'spec/cb.Countries.md'),
    ('help:topic/invoicing', 'topic/invoicing.md'),
))
@requires_markdown
def test_markdown_filename(uri, filename):
    assert markdown_exporter().filename(uri) == filename


@requires_markdown
def test_markdown_links():
    node = lcg.ContentNode('help:spec/misc.Customers', title='Customers', content=lcg.p(
        lcg.link('help:spec/cb.Countries', 'Countries'), ' ',
        lcg.link('help:pytis/filtering#x', 'filtering'), ' ',
        lcg.link('help:application', 'index'), ' ',
        lcg.link('http://www.example.com', 'web'),
    ))
    exporter = markdown_exporter()()
    assert exporter.export(exporter.context(node, None)) == (
        '# Customers\n\n'
        '[Countries](cb.Countries.md) [filtering](../pytis/filtering.md#x) '
        '[index](../index.md) [web](http://www.example.com)\n'
    )


@requires_markdown
def test_markdown_images(tmp_path):
    (tmp_path / 'filter-dialog.png').write_bytes(b'')
    provider = lcg.ResourceProvider(dirs=[str(tmp_path)])
    node = lcg.ContentNode('help:pytis/filtering', title='Filtering', resource_provider=provider,
                           content=lcg.p(lcg.InlineImage('filter-dialog.png', title='Dialog')))
    exporter = markdown_exporter()()
    assert exporter.export(exporter.context(node, None)) == (
        '# Filtering\n\n'
        '![Dialog](../img/filter-dialog.png)\n'
    )


@pytest.mark.parametrize(('uri', 'filename'), (
    ('help:application', 'index.html'),
    ('help:menu', 'menu.html'),
    ('help:menu/demo/dialogs', 'menu/demo/dialogs.html'),
    ('help:pytis', 'pytis.html'),
    ('help:pytis/filtering', 'pytis/filtering.html'),
    ('help:spec/cb.Countries#fields', 'spec/cb.Countries.html'),
    ('help:topic/invoicing', 'topic/invoicing.html'),
))
def test_static_filename(uri, filename):
    import pytis.help.static
    assert pytis.help.static.StaticHelpExporter.filename(uri) == filename


def test_static_links(tmp_path):
    import pytis.help.static
    (tmp_path / 'filter-dialog.png').write_bytes(b'')
    provider = lcg.ResourceProvider(dirs=[str(tmp_path)])
    node = lcg.ContentNode('help:spec/misc.Customers', title='Customers',
                           resource_provider=provider, content=lcg.p(
                               lcg.link('help:spec/cb.Countries#field-x', 'Countries'), ' ',
                               lcg.link('help:spec/misc.Invoices', 'Invoices'), ' ',
                               lcg.link('help:pytis/filtering', 'filtering'), ' ',
                               lcg.link('form:misc.Invoices', 'open'), ' ',
                               lcg.link('http://www.example.com', 'web'), ' ',
                               lcg.InlineImage('filter-dialog.png'),
                           ))
    # Invoices are displayed within a menu item.
    exporter = pytis.help.static.StaticHelpExporter(
        lambda uri: 'help:application/3' if uri == 'help:spec/misc.Invoices' else uri.split('#')[0]
    )
    html = exporter.export(exporter.context(node, None))
    for link in ('<a href="cb.Countries.html#field-x">Countries</a>',
                 '<a href="../application/3.html">Invoices</a>',
                 '<a href="../pytis/filtering.html">filtering</a>',
                 '<a>open</a>',
                 '<a href="http://www.example.com">web</a>',
                 'src="../_resources/images/filter-dialog.png"'):
        assert link in html
    assert exporter.targets() == ['help:spec/cb.Countries', 'help:application/3',
                                  'help:pytis/filtering']
    assert exporter.targets() == []
    assert '_resources/images/filter-dialog.png' in dict(exporter.resources())


@pytest.mark.skipif(sys.version_info[0] < 3, reason="Not supported by LCG for Python 2")
def test_section_links():
    import pytis.help.static

    def uris(exporter, uri='help:topic/x'):
        node = lcg.ContentNode(uri, title='X', content=lcg.Container((
            lcg.Section('First', lcg.p('x')),
            lcg.Section('Second', lcg.p('x'), id='second'),
        ) if uri == 'help:topic/x' else ()), resource_provider=lcg.ResourceProvider())
        context = exporter.context(node, 'en')
        html = context.localize(exporter.export(context))
        assert '>X</h1>' in html
        return re.findall('<button[^>]* data-uri="([^"]+)"', html)
    # The help browser copies the addresses of the help pages, the exported
    # files are referred to relatively to the current page.
    exporter = help.HelpExporter(resource_base_uri='')
    assert uris(exporter) == ['help:topic/x', 'help:topic/x#sec-first', 'help:topic/x#second']
    assert uris(exporter, 'help:search?q=a') == ['help:search?q=a']
    assert uris(exporter, 'NotFound') == []
    static_exporter = pytis.help.static.StaticHelpExporter(lambda uri: uri.split('#')[0])
    assert uris(static_exporter) == ['x.html', 'x.html#sec-first', 'x.html#second']
    # The exported pages don't include themselves among the linked pages.
    assert static_exporter.targets() == []
    assert uris(static_exporter, static_exporter.SEARCH_URI) == []


def test_spec_page_not_duplicated(monkeypatch):
    # A page outside the menu is only created once when displayed repeatedly.
    generated = []

    class Generator(help.HelpGenerator):

        def _application_help_nodes(self):
            return []

        def _spec_help_content(self, spec_name):
            generated.append(spec_name)
            return spec_name, lcg.p('Help of ' + spec_name)

    generator = Generator()
    page = generator.help_page('help:spec/misc.Invoices')
    nodes = [node.id() for node in page.root().linear()]
    assert nodes.count('help:spec/misc.Invoices') == 1
    assert generator.help_page('help:spec/misc.Invoices#field-date') is page
    assert [node.id() for node in page.root().linear()] == nodes
    assert generator.help_page('help:spec/misc.Customers') is not page
    assert generated == ['misc.Invoices', 'misc.Customers']


@pytest.mark.parametrize('uri', (
    'help:x', 'help:topic/x', 'help:pytis/x#y', 'help:spec/', 'help:spec/misc.X',
    # Not names of specifications, loading them would raise an exception.
    'help:spec/misc..Invoices', 'help:spec/.Invoices', 'help:spec/a/../b', 'help:spec/a%20b.C',
    'help:spec/misc.Invoices?x=1',
))
def test_unknown_page(uri):
    # The address may be entered by the user.

    class Generator(help.HelpGenerator):

        def _application_help_nodes(self):
            return []

        def _spec_help_content(self, spec_name):
            if spec_name != 'misc.X':
                raise ImportError(spec_name)
            return None, None

    page = Generator().help_page(uri)
    assert page.id() == 'NotFound'
    assert uri.split('#')[0] in plain_text(page.content())


def test_menu_item_help(monkeypatch):
    pp = pytest.importorskip('pytis.presentation')
    form = pytest.importorskip('pytis.form')
    import pytis.util

    def described():
        """Closes the *accounting* period."""

    def undescribed():
        pass

    def get_object(spec_name, name):
        if spec_name != 'misc.Procedures':
            raise pytis.util.ResolverError(spec_name)
        return described

    Application = form.Application
    menu = [pp.MenuItem('Item', pp.Command(*args), help=text) for args, text in (
        ((Application.call, described), 'The help of the item.'),
        ((Application.call, described), None),
        ((Application.call, undescribed), None),
        ((Application.run_procedure, 'misc.Procedures', 'close'), None),
        ((Application.run_procedure, 'misc.Unknown', 'close'), None),
        ((Application.exit,), None),
    )]

    class Generator(help.SpecHelpGenerator):

        def _menu(self):
            return menu

        def _styles(self):
            return ()

    monkeypatch.setattr(pytis.config.resolver, 'get_object', get_object)
    generator = Generator()
    root = generator.help_page('help:application').root()
    assert [plain_text(generator.help_page(node.id()).content())
            for node in root.find_node('help:menu').children()] == [
        'The help of the item.',
        'Closes the accounting period.',
        'Description not available.',
        'Closes the accounting period.',
        'Description not available.',
        'Exits the application.',
    ]


def test_menu_uris(monkeypatch):
    pp = pytest.importorskip('pytis.presentation')
    form = pytest.importorskip('pytis.form')
    # Already translated, as in the wx application.
    translated = lcg.TranslatableText(u'V\xfdstupy', _orig_text='&Outputs', _domain='test')

    def view(title, name):
        return pp.MenuItem(title, pp.Command(form.Application.run_form, form.BrowseForm, name))

    def item(title):
        return pp.MenuItem(title, pp.Command(form.Application.exit))

    class Generator(help.SpecHelpGenerator):

        def _menu(self):
            return menu

        def _styles(self):
            return ()

        def _spec_help_content(self, spec_name):
            return spec_name, lcg.p('Help of ' + spec_name)

    menu = [
        pp.Menu(u'&\xda\u010dty / banka', [
            view('Invoices', 'misc.Invoices'), pp.MenuSeparator(),
            item('E&xit'), item('Exit...'), item('?'),
            pp.Menu(translated, [item('Print - all')]),
        ]),
        view('Unpaid invoices', 'misc.Invoices'),
        item('Exit'),
    ]
    generator = Generator()
    node = generator.help_page('help:menu')
    assert [n.id() for n in node.linear()] == [
        'help:menu', 'help:menu/ucty-banka', 'help:spec/misc.Invoices',
        'help:menu/ucty-banka/exit', 'help:menu/ucty-banka/exit-2', 'help:menu/ucty-banka/item',
        'help:menu/ucty-banka/outputs', 'help:menu/ucty-banka/outputs/print-all',
        'help:spec/misc.Invoices', 'help:menu/exit',
    ]
    page = generator.help_page('help:spec/misc.Invoices#field-x')
    assert page is node.children()[0].children()[0]
    assert plain_text(page.content()) == 'Help of misc.Invoices'
    # Other items don't change the URIs of the remaining ones (access rights).
    del menu[0]
    assert [n.id() for n in Generator().help_page('help:menu').children()] == [
        'help:spec/misc.Invoices', 'help:menu/exit']


def test_search_data_menu(monkeypatch):
    # The views contained in the menu are only searched once.
    requested = []
    monkeypatch.setattr(help, 'index_items',
                        lambda names, *args, **kwargs: requested.extend(names) or [])

    class Generator(help.HelpGenerator):

        def _application_help_nodes(self):
            return [self.ContentNode('help:spec/' + name, title=name, content=lcg.p(name),
                                     globals=dict(spec_name=name)) for name in ('A', 'B', 'A')]

        def _has_access(self, spec_name):
            return True

    items, menu = Generator().search_data(['help:spec/A', 'help:spec/B', 'help:spec/C'])
    assert menu == ['A', 'B']
    assert requested == ['A', 'B', 'C']


def test_dmp_help_texts(monkeypatch):
    pd = pytest.importorskip('pytis.data')
    tables = {
        'ev_pytis_user_help': [],
        'e_pytis_help_spec_items': [
            dict(kind='field', identifier='edited', content='Edited.', changed=True),
            dict(kind='field', identifier='copied', content='Old copy.', changed=False),
            dict(kind='action', identifier='edited', content='Edited action.', changed=True),
            dict(kind='action', identifier='erased', content=None, changed=True),
        ],
        # The flag of the texts of a view is not reliable.
        'e_pytis_help_spec': [dict(help='View help.', description=None, changed=False)],
    }

    class Data(object):
        def __init__(self, name, columns):
            self._rows = [
                {key: pd.bval(value) if key == 'changed' else pd.sval(value)
                 for key, value in row.items() if key in columns}
                for row in tables[name]
            ]

        def select(self, condition=None):
            return 1

        def close(self):
            pass

        def find_column(self, name):
            return pd.ColumnSpec(name, pd.String())

        def rows(self, condition=None):
            return self._rows

        def row(self, key):
            return self._rows[0]

    monkeypatch.setattr(pd, 'dbtable', Data)
    generator = help.DmpHelpGenerator()
    assert [generator._description(kind, 'misc.Invoices', identifier, 'Specification text.')
            for kind, identifier in (
                ('field', 'edited'), ('field', 'copied'), ('field', 'missing'),
                ('action', 'edited'), ('action', 'erased'), ('help', None),
                ('description', None))] == [
        'Edited.', 'Specification text.', 'Specification text.',
        'Edited action.', 'Specification text.', 'View help.',
        'Specification text.',
    ]


def test_application_help_dir(config, tmp_path):
    from pytis.help.help import application_help_dir
    config.config_file = None
    config.help_dir = None
    assert application_help_dir() is None
    config.config_file = str(tmp_path / 'config.py')
    assert application_help_dir() == str(tmp_path / 'help')
    config.help_dir = str(tmp_path / 'demo')
    assert application_help_dir() == str(tmp_path / 'demo')


def test_user_guide_dir(config, tmp_path):
    import pytis.util
    # The user guide doesn't depend on the help directory of the application.
    config.help_dir = str(tmp_path)
    directory = pytis.util.user_guide_dir()
    assert os.path.join(directory, 'img') in pytis.util.resource_dirs()
    if not os.path.isdir(directory):
        pytest.skip("Pytis assets not available.")
    assert 'intro' in help.HelpTopics(directory).children()
    assert os.path.isfile(os.path.join(directory, 'img', 'main-window.png'))


def test_access_rights_order(config):
    # The order of the roles is random, but it must not matter.
    import pytis.data as pd
    import pytis.presentation as pp

    class Resolver(object):
        def get(self, name, method):
            assert (name, method) == ('misc.Customers', 'access_spec')
            return pd.AccessRights(
                (None, (list('hgfedcba'), pd.Permission.VIEW)),
                ('name', (list('abcdefgh'), pd.Permission.VIEW)),
            )

    generator = help.SpecHelpGenerator()
    config.resolver = Resolver()
    spec = pp.ViewSpec('Customers', (pp.Field('name', 'Name'),))
    (label, content), = generator._access_rights('misc.Customers', spec)
    # The field has the same rights as the view, so there are no column restrictions.
    assert content == ['a, b, c, d, e, f, g, h']


def test_command_without_database(monkeypatch):
    # The command must not wait for an answer in a dialog of the application.
    import pytis.data as pd
    import pytis.help.__main__ as main

    def transaction(**kwargs):
        raise pd.DBSystemException("Can't connect", Exception('Connection refused'))

    monkeypatch.setattr(pd, 'transaction', transaction)
    with pytest.raises(SystemExit) as info:
        with main.application():
            pass
    assert info.value.code == 'Database not available: Connection refused'


class TestIndexCommand:

    @pytest.fixture
    def main(self, config):
        # The command sets the configuration options.
        import pytis.help.__main__ as main
        return main

    def test_without_config(self, main, config, monkeypatch, tmp_path):
        def create_index(lang):
            assert config.resolver.get('misc.Customers', 'view_spec').title()
            return ('%s %s %s' % (config.application_name, config.help_dir, lang),
                    len(config.search_modules), {})

        def application():
            raise AssertionError("The application must not run.")

        monkeypatch.setattr(main, 'create_index', create_index)
        monkeypatch.setattr(main, 'application', application)
        output = []
        monkeypatch.setattr(main, 'print', output.append, raising=False)
        assert main.cli.main(['index', '--module', 'pytis.demo', '--module', 'pytis.defs',
                              '--help-dir', str(tmp_path), '--title', 'Demo',
                              '--lang', 'cs']) == 0
        assert output == ['Demo %s cs: 2 items' % tmp_path]

    @pytest.mark.parametrize('args', (
        ['index'],
        ['index', '--module', 'pytis.demo'],
        ['index', '--help-dir', 'help'],
        ['--config', 'config.py', 'index', '--module', 'pytis.demo'],
    ))
    def test_invalid_arguments(self, main, args):
        with pytest.raises(SystemExit) as info:
            main.cli.main(args)
        assert '--config' in info.value.code

    @pytest.mark.parametrize('allowed, status, errors', (
        ((), 1, ["a.A: Specification not available: LookupError: x",
                 "b.B: Specification not available: ValueError: y"]),
        (('a.A',), 1, ["b.B: Specification not available: ValueError: y"]),
        (('a.A', 'b.B'), 0, []),
        # The list must not contain specifications which are not missing.
        (('a.A', 'b.B', 'c.C'), 1, ["c.C: Unused --allow-missing, the specification is "
                                    "available or doesn't exist"]),
    ))
    def test_missing_specifications(self, main, monkeypatch, capsys, allowed, status, errors):
        monkeypatch.setattr(main, 'create_index', lambda lang: (
            'index.json', 3, {'b.B': ValueError('y'), 'a.A': LookupError('x')}))
        args = ['index', '--module', 'pytis.demo', '--help-dir', 'help']
        for name in allowed:
            args.extend(('--allow-missing', name))
        assert main.cli.main(args) == status
        out, err = capsys.readouterr()
        assert out == 'index.json: 3 items\n'
        assert err.splitlines() == errors

    def test_config_required(self, main, capsys):
        with pytest.raises(SystemExit):
            main.cli.main(['dump', 'x.json'])
        assert '--config is required' in capsys.readouterr().err


def test_create_index(config, monkeypatch, tmp_path):
    # The index is created without a running application and a database.
    import pytis
    from pytis.help.search import HelpIndex
    tmp_path.joinpath('payments.txt').write_text('= Payments =\n\nText.\n', encoding='utf-8')
    config.help_dir = str(tmp_path)
    config.search_modules = ()
    config.resolver = pytis.util.Resolver()
    monkeypatch.setattr(help.HelpGenerator, 'user_guide', lambda self: lcg.ContentNode(
        'help:pytis', title='Guide', content=lcg.p('Guide text.')))
    filename, count, errors = help.create_index('en')
    assert (os.path.dirname(filename), count, errors) == (str(tmp_path), 2, {})
    index = HelpIndex.load(str(tmp_path), lang='en')
    assert sorted(r.title for r in index.search('text', lambda name: True)) == [
        'Guide', 'Payments']


def test_create_index_missing_specifications(config, monkeypatch, tmp_path):
    # The specifications which can't be loaded are returned and the others are indexed.
    import pytis
    import pytis.presentation as pp
    from pytis.help.search import HelpIndex

    def spec(name, **kwargs):
        return type(str(name), (pp.Specification,), dict(
            dict(public=True, _spec_name=classmethod(lambda cls: 'app.' + name)), **kwargs))

    class Resolver(pytis.util.Resolver):
        def walk(self, cls=None):
            return [('defs.app.' + cls.__name__, cls) for cls in (
                spec('Valid'), spec('Broken'), spec('_Private'), spec('Internal', public=False))]

        def get(self, name, method_name, **kwargs):
            if name != 'app.Valid':
                raise KeyError(name)
            return pp.ViewSpec('Valid view', (pp.Field('name', 'Name'),))

    config.help_dir = str(tmp_path)
    config.search_modules = ()
    config.resolver = Resolver()
    monkeypatch.setattr(help.HelpGenerator, 'user_guide', lambda self: lcg.ContentNode(
        'help:pytis', title='Guide', content=lcg.p('Guide text.')))
    filename, count, errors = help.create_index('en')
    assert [(name, repr(e)) for name, e in errors.items()] == [
        ('app.Broken', repr(KeyError('app.Broken')))]
    assert [r.title for r in HelpIndex.load(str(tmp_path), lang='en').search(
        'valid', lambda name: True)] == ['Valid view']


def test_guide_topics():
    directory = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
        os.path.abspath(__file__)))), 'help', 'pytis')
    if not os.path.isdir(directory):
        pytest.skip("Help sources not available.")
    topics = help.HelpTopics(directory, uri='help:pytis/')
    # Each page has a title and is referred from the index of its directory.
    assert topics.title()
    assert [name for name in topics.names() if topics.title(name) == name] == []
    assert topics.unindexed() == []
    assert [r.source for filename, r in topics.references() if r.error] == []
    uris = ['help:pytis', 'help:pytis/field-labels'] + [topics.uri(n) for n in topics.names()]
    links = set()
    for name in topics.names():
        links.update(re.findall(r'\[(help:pytis[^\]\s#]*)', topics.text(name)))
    assert links and sorted(links - set(uris)) == []


def test_guide_section_anchors():
    # Section anchors equal to the ids of the parts of the help page (such as
    # 'menu') break its layout and the links to the section.
    import io
    import os
    srcdir = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
        os.path.abspath(__file__)))), 'help', 'pytis')
    if not os.path.isdir(srcdir):
        pytest.skip("Help sources not available.")

    def part_ids(parts):
        for part in parts:
            yield part.id
            if part.content:
                for id in part_ids(part.content):
                    yield id
    reserved = set(part_ids(help.HelpExporter._PAGE_STRUCTURE))
    assert 'menu' in reserved
    errors = []
    for directory, subdirs, files in os.walk(srcdir):
        for filename in files:
            if filename.endswith('.txt'):
                with io.open(os.path.join(directory, filename), encoding='utf-8') as f:
                    for anchor in re.findall(r'^=+ .* =+ +(\S+) *$', f.read(), re.MULTILINE):
                        if anchor in reserved:
                            errors.append((filename, anchor))
    assert errors == []


def test_screenshot_recipes(tmp_path):
    screenshots = pytest.importorskip('pytis.help.screenshots')
    filename = tmp_path / 'screenshots.py'
    filename.write_text(
        'from pytis.help.screenshots import screenshot\n'
        '@screenshot("a.png")\n'
        'def a(camera):\n'
        '    """First line.\n\n    More.\n    """\n'
        '@screenshot("b.png", size=(500, 400))\n'
        'def b(camera):\n'
        '    pass\n'
    )
    recipes = screenshots.load_recipes(str(filename))
    assert [(r.name, r.size, r.descr.splitlines()[0] if r.descr else None) for r in recipes] == [
        ('a.png', (screenshots.WIDTH, 600), 'First line.'),
        ('b.png', (500, 400), None),
    ]
    # Loading the same file again doesn't duplicate the recipes.
    assert len(screenshots.load_recipes(str(filename))) == 2


def plain_text(content):
    """Return help content (or a tuple of contents) as plain text without wrapping."""
    from pytis.presentation.descriptions import formatted_text
    if isinstance(content, tuple):
        return tuple(plain_text(x) for x in content)
    return content and formatted_text(content, width=1000)[0]


def sorted_attributes(html):
    """Return HTML with the attributes of tags in alphabetical order."""
    # TODO NOPY2: The order is not defined under Python 2.
    return re.sub(r'<(\w+)((?: [\w-]+="[^"]*")+)>', lambda m: '<%s %s>' % (
        m.group(1), ' '.join(sorted(re.findall(r'[\w-]+="[^"]*"', m.group(2))))
    ), html)


class TestReferences(object):

    @pytest.fixture
    def references(self, config):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        import pytis.util
        from pytis.presentation.references import References
        specs = {
            'misc.Invoices': pp.ViewSpec(
                'Invoices',
                (pp.Field('date', 'Date'),
                 pp.Field('actions', 'Actions'),
                 pp.Field('customer', 'Customer', codebook='misc.Customers'),
                 pp.Field('customer_name', 'Customer name',
                          computer=pp.CbComputer('customer', 'name')),
                 pp.Field('customer_city', 'Customer city',
                          computer=pp.CbComputer('customer', 'city'))),
                actions=(pp.Action('pay', 'Pay invoice', lambda r: None),
                         pp.Action('send-reminder', 'Send reminder', lambda r: None)),
                profiles=(pp.Profile('unpaid', 'Unpaid', filter=pd.EQ('date', pd.dval(None))),
                          pp.Profile('paid-late', 'Paid late')),
                bindings=(pp.Binding('items', 'Invoice items', 'misc.InvoiceItems', 'invoice'),
                          pp.Binding('customer-items', 'Customer items', 'misc.InvoiceItems',
                                     'invoice')),
            ),
            'misc.InvoiceItems': pp.ViewSpec('Invoice items', (
                pp.Field('price', 'Price'),
                pp.Field('invoice', 'Invoice', codebook='misc.Invoices'),
                pp.Field('invoice_date', 'Invoice date', codebook='misc.Invoices',
                         value_column='date'),
            )),
            'misc.Customers': pp.ViewSpec('Customers', (pp.Field('name', 'Name'),)),
        }

        class Resolver(object):
            def get(self, name, method):
                try:
                    return specs[name]
                except KeyError:
                    raise pytis.util.ResolverError(name)

            def specification(self, name):
                raise pytis.util.ResolverError(name)

            def walk(self):
                return []
        config.resolver = Resolver()
        return References()

    @pytest.mark.parametrize(('source', 'spec_name', 'result'), (
        ('misc.Invoices', None, ('misc.Invoices', 'view', None, 'Invoices')),
        ('misc.Invoices', 'misc.InvoiceItems', ('misc.Invoices', 'view', None, 'Invoices')),
        ('date', 'misc.Invoices', ('misc.Invoices', 'field', 'date', 'Date')),
        ('misc.Invoices.date', None, ('misc.Invoices', 'field', 'date', 'Date')),
        ('actions', 'misc.Invoices', ('misc.Invoices', 'field', 'actions', 'Actions')),
        ('actions.pay', 'misc.Invoices', ('misc.Invoices', 'action', 'pay', 'Pay invoice')),
        ('misc.Invoices.actions.pay', None, ('misc.Invoices', 'action', 'pay', 'Pay invoice')),
        ('profiles.unpaid', 'misc.Invoices', ('misc.Invoices', 'profile', 'unpaid', 'Unpaid')),
        ('bindings.items', 'misc.Invoices',
         ('misc.Invoices', 'binding', 'items', 'Invoice items')),
        ('price', 'misc.InvoiceItems', ('misc.InvoiceItems', 'field', 'price', 'Price')),
        # Identifiers with a hyphen.
        ('actions.send-reminder', 'misc.Invoices',
         ('misc.Invoices', 'action', 'send-reminder', 'Send reminder')),
        ('profiles.paid-late', 'misc.Invoices',
         ('misc.Invoices', 'profile', 'paid-late', 'Paid late')),
        ('misc.Invoices.bindings.customer-items', None,
         ('misc.Invoices', 'binding', 'customer-items', 'Customer items')),
    ))
    def test_resolve(self, references, source, spec_name, result):
        r = references.resolve(source, spec_name)
        assert r.error is None
        assert (r.spec_name, r.kind, r.identifier, r.title) == result

    @pytest.mark.parametrize(('source', 'spec_name', 'error'), (
        ('date', None, "Unknown target"),
        ('price', 'misc.Invoices', "Unknown target"),
        ('misc.Unknown', None, "Unknown target"),
        ('misc.Invoices.unknown', None, "Unknown target"),
        ('misc.Invoices.actions.unknown', None, "Unknown target"),
        ('misc.Invoices.items.pay', None, "Unknown target"),
        ('actions.send-unknown', 'misc.Invoices', "Unknown target"),
        ('--spec', None, "Invalid reference"),
    ))
    def test_resolve_errors(self, references, source, spec_name, error):
        assert references.resolve(source, spec_name).error == error

    def test_custom_text(self, references):
        r = references.resolve('misc.Invoices  in the invoices ', None)
        assert (r.target, r.text, r.title, r.label()) == (
            'misc.Invoices', 'in the invoices', 'Invoices', 'in the invoices')

    def test_lcg_text(self, references):
        assert references.lcg_text(
            'See `misc.Invoices`, `date the date`, `actions.pay` and `unknown`.',
            'misc.Invoices',
        ) == ('See [help:spec/misc.Invoices Invoices], [help:spec/misc.Invoices#field-date '
              'the date], [help:spec/misc.Invoices#action-pay Pay invoice] and unknown.')

    def test_lcg_text_hyphen(self, references):
        assert references.lcg_text(
            'See `bindings.customer-items items of the customer`, `profiles.paid-late` '
            'and `misc.Invoices.actions.send-reminder`, not `--spec` nor `-x`.',
            'misc.Invoices',
        ) == ('See [help:spec/misc.Invoices#binding-customer-items items of the customer], '
              '[help:spec/misc.Invoices#profile-paid-late Paid late] and '
              '[help:spec/misc.Invoices#action-send-reminder Send reminder], '
              'not `--spec` nor `-x`.')

    def test_plain_text(self, references):
        assert references.plain_text('See `misc.Invoices` and `date the date`.',
                                     'misc.Invoices') == 'See “Invoices” and the date.'

    def test_topic_references(self, references):
        from pytis.presentation.references import References
        references = References(topics={'invoicing': 'Invoicing'})
        r = references.resolve('invoicing')
        assert (r.spec_name, r.kind, r.identifier, r.title, r.uri()) == (
            None, 'topic', 'invoicing', 'Invoicing', 'help:topic/invoicing')
        # Topics are only referred from the texts outside specifications.
        assert references.resolve('invoicing', 'misc.Invoices').error == "Unknown target"

    def test_topics(self, references, tmp_path):
        def write(name, text):
            tmp_path.joinpath(name).write_text(text, encoding='utf-8')
        write('index.txt', '= Topics =\n\nSee `payments` and `invoicing`.\n')
        write('invoicing.txt', '= Invoicing =\n\n  * `misc.Invoices`\n  * `misc.InvoiceItems`\n\n'
              'The field `misc.Customers.name` and the topic `payments`.\n')
        write('payments.txt', 'Paying `misc.Invoices`.\n')
        write('archive.txt', '== Archive ==\n\nNothing.\n')
        write('_draft.txt', 'Ignored.')
        write('screenshots.py', '')
        topics = help.HelpTopics(str(tmp_path))
        assert topics.names() == ['payments', 'invoicing', 'archive']
        assert topics.unindexed() == ['archive']
        assert [topics.title(name) for name in topics.names()] == [
            'payments', 'Invoicing', 'Archive'
        ]
        assert topics.spec_names('invoicing') == ['misc.Invoices', 'misc.InvoiceItems']
        assert topics.topics('misc.Invoices') == ['payments', 'invoicing']
        assert topics.topics('misc.Customers') == []
        assert [(filename, r.source, r.kind) for filename, r in topics.references()] == [
            ('help/index.txt', 'payments', 'topic'),
            ('help/index.txt', 'invoicing', 'topic'),
            ('help/payments.txt', 'misc.Invoices', 'view'),
            ('help/invoicing.txt', 'misc.Invoices', 'view'),
            ('help/invoicing.txt', 'misc.InvoiceItems', 'view'),
            ('help/invoicing.txt', 'misc.Customers.name', 'field'),
            ('help/invoicing.txt', 'payments', 'topic'),
        ]
        assert [(filename, r.source) for filename, r in topics.references(['payments'])] == [
            ('help/payments.txt', 'misc.Invoices'),
        ]
        exporter = lcg.HtmlExporter()
        node = lcg.ContentNode('test', content=topics.content('invoicing'))
        html = exporter.export(exporter.context(node, 'en'))
        assert 'Invoicing' not in html  # The heading is the title, not a part of the content.
        assert '<a href="help:topic/payments">payments</a>' in html
        assert help.HelpTopics(str(tmp_path / 'none')).names() == []

    def test_topic_with_hyphen(self, references, tmp_path):
        tmp_path.joinpath('index.txt').write_text('See `bank-statements statements`.\n',
                                                  encoding='utf-8')
        tmp_path.joinpath('bank-statements.txt').write_text(
            '= Bank statements =\n\n  * `misc.Invoices`\n', encoding='utf-8')
        topics = help.HelpTopics(str(tmp_path))
        assert topics.names() == ['bank-statements']
        assert topics.unindexed() == []
        assert topics.topics('misc.Invoices') == ['bank-statements']
        exporter = lcg.HtmlExporter()
        node = lcg.ContentNode('test', content=topics.index_content())
        html = exporter.export(exporter.context(node, 'en'))
        assert '<a href="help:topic/bank-statements">statements</a>' in html

    def test_subtopics(self, references, tmp_path):
        def write(filename, text):
            path = tmp_path.joinpath(*filename.split('/'))
            path.parent.mkdir(exist_ok=True)
            path.write_text(text, encoding='utf-8')
        write('index.txt', '# Copyright\n\n= Guide =\n\n  * `forms`\n  * `intro`\n')
        write('intro.txt', '= Introduction =\n\nSee `edit`.\n')
        write('forms/index.txt', '# Comment\n= Forms =\n\n  * `edit`\n  * `browse`\n')
        write('forms/browse.txt', '= Browse form =\n')
        write('forms/edit.txt', '= Edit form =\n\nSee `misc.Invoices`.\n')
        write('forms/other.txt', '= Other form =\n')
        # Other files and directories are ignored.
        write('README', 'x')
        write('img/notes.txt', 'x')
        write('_draft.txt', 'x')
        topics = help.HelpTopics(str(tmp_path), uri='help:x/')
        assert topics.title() == 'Guide'
        assert topics.names() == ['forms', 'edit', 'browse', 'other', 'intro']
        assert topics.children() == ['forms', 'intro']
        assert topics.children('forms') == ['edit', 'browse', 'other']
        assert topics.children('intro') == []
        assert topics.unindexed() == ['other']
        assert topics.title('forms') == 'Forms'
        assert topics.filename('forms') == 'forms/index.txt'
        assert topics.filename('edit') == 'forms/edit.txt'
        assert topics.spec_names('edit') == ['misc.Invoices']
        assert ('help/intro.txt', 'help:x/edit') in [
            (filename, r.uri()) for filename, r in topics.references() if r.kind == 'topic']
        exporter = lcg.HtmlExporter()
        node = lcg.ContentNode('test', content=topics.content('forms'))
        html = exporter.export(exporter.context(node, 'en'))
        assert '<a href="help:x/edit">Edit form</a>' in html

    def test_topics_without_index(self, references, tmp_path):
        tmp_path.joinpath('b.txt').write_text('B', encoding='utf-8')
        tmp_path.joinpath('a.txt').write_text('A', encoding='utf-8')
        topics = help.HelpTopics(str(tmp_path))
        assert topics.names() == ['a', 'b']
        assert topics.unindexed() == []
        assert topics.index_content() is None

    def test_help_texts(self, references):
        import pytis.help.review
        texts = pytis.help.review.help_texts(spec_names=['misc.Invoices', 'misc.Customers',
                                                         'misc.Invoices'], lang='en')
        assert [(x['source'], x['kind'], x['id'], x['title']) for x in texts] == [
            ('misc.Invoices', 'view', None, 'Invoices'),
            ('misc.Invoices', 'field', 'date', 'Date'),
            ('misc.Invoices', 'field', 'actions', 'Actions'),
            ('misc.Invoices', 'field', 'customer', 'Customer'),
            ('misc.Invoices', 'field', 'customer_name', 'Customer name'),
            ('misc.Invoices', 'field', 'customer_city', 'Customer city'),
            ('misc.Invoices', 'checks', None, None),
            ('misc.Invoices', 'row-styles', None, None),
            ('misc.Invoices', 'profile', 'unpaid', 'Unpaid'),
            ('misc.Invoices', 'profile', 'paid-late', 'Paid late'),
            ('misc.Invoices', 'action', 'pay', 'Pay invoice'),
            ('misc.Invoices', 'action', 'send-reminder', 'Send reminder'),
            ('misc.Invoices', 'binding', 'items', 'Invoice items'),
            ('misc.Invoices', 'binding', 'customer-items', 'Customer items'),
            ('misc.Customers', 'view', None, 'Customers'),
            ('misc.Customers', 'field', 'name', 'Name'),
            ('misc.Customers', 'checks', None, None),
            ('misc.Customers', 'row-styles', None, None),
        ]
        # The references are not resolved.
        assert texts[4]['text'] == (
            '*Source:* The value is taken from the column `misc.Customers.name` of the '
            'record of the view `misc.Customers` selected in the field `customer`.'
        )
        assert texts[1]['text'] == ''
        assert texts[1]['column_label'] is None

    def test_help_texts_topics(self, references, tmp_path, monkeypatch):
        import pytis.help.review
        monkeypatch.setattr(pytis.help.review, 'application_help_dir', lambda: str(tmp_path))
        tmp_path.joinpath('index.txt').write_text('See `invoicing`.\n', encoding='utf-8')
        tmp_path.joinpath('invoicing.txt').write_text(
            '= Invoicing =\n\n  * `misc.Invoices the _invoices_`\n', encoding='utf-8')
        assert [(x['source'], x['kind'], x['title'], x['text'])
                for x in pytis.help.review.help_texts(lang='en')] == [
            ('help/index.txt', 'topic', None, 'See `invoicing`.\n'),
            ('Application', 'styles', None, ''),
            ('help/invoicing.txt', 'topic', 'Invoicing',
             '\n  * `misc.Invoices the _invoices_`\n'),
        ]

    @pytest.fixture
    def balances(self, references, monkeypatch):
        """Specification with query fields available as 'misc.Balances'."""
        pp = pytest.importorskip('pytis.presentation')
        import pytis.data as pd
        import pytis.util

        def total(row, date, customer):
            return None

        def view_spec(**kwargs):
            query_fields = pp.QueryFields((
                pp.Field('hidden', 'Hidden', visible=False),
                pp.Field('date', 'To date', type=pd.Date(not_null=True),
                         descr=('The balances to this day, see `date` and '
                                '`query_fields.customer`.')),
                pp.Field('customer', 'Customer', codebook='misc.Customers'),
                pp.Field('name', 'Customer name', computer=pp.CbComputer('customer', 'name')),
                pp.Field('total', computer=pp.computer(total)),
            ), layout=('customer', 'date', 'name', 'total'), **kwargs)
            specs['misc.Balances'] = pp.ViewSpec(
                'Balances', (pp.Field('date', 'Last change'),), query_fields=query_fields)
            return specs['misc.Balances']

        specs = {}
        get = pytis.config.resolver.get
        monkeypatch.setattr(pytis.config.resolver, 'get', lambda name, method: (
            specs[name] if name in specs else get(name, method)))
        view_spec()
        return view_spec

    def test_query_field_references(self, references, balances):
        r = references.resolve('query_fields.date', 'misc.Balances')
        assert (r.kind, r.identifier, r.title) == ('query-field', 'date', 'To date')
        assert r.uri() == 'help:spec/misc.Balances#query-field-date'
        assert references.resolve('misc.Balances.query_fields.date').uri() == r.uri()
        # A single name is a form field.
        assert references.resolve('date', 'misc.Balances').title == 'Last change'
        for source in ('query_fields.hidden', 'query_fields.unknown'):
            assert references.resolve(source, 'misc.Balances').error == "Unknown target"
        assert references.resolve('query_fields.date', 'misc.Invoices').error == "Unknown target"

    @pytest.mark.parametrize('layout', (
        ('b', 'a'),
        lambda: ('b', 'a'),
        lambda: pytest.importorskip('pytis.presentation').VGroup('b', 'a'),
    ))
    def test_displayed_query_fields(self, layout):
        pp = pytest.importorskip('pytis.presentation')
        from pytis.presentation.references import displayed_query_fields
        fields = (pp.Field('a'), pp.Field('b'), pp.Field('c', visible=False))
        view_spec = pp.ViewSpec('X', (pp.Field('x'),),
                                query_fields=pp.QueryFields(fields, layout=layout))
        assert [f.id() for f in displayed_query_fields(view_spec)] == ['b', 'a']
        assert displayed_query_fields(pp.ViewSpec('X', (pp.Field('x'),))) == []

    def test_query_panel(self, references, balances):
        pp = pytest.importorskip('pytis.presentation')
        from pytis.presentation.descriptions import Descriptions

        def panel(view_spec):
            return plain_text(Descriptions(references).query_panel(view_spec))

        intro = ("The fields in the panel above the table determine which data are displayed, "
                 "see Query Fields. ")
        assert panel(balances()) == (
            intro + "The changed values are applied by the button \u201cApply\u201d.")
        assert panel(balances(autoapply=True)) == (
            intro + "The changes of the values are applied immediately.")
        assert panel(balances(materialized_view=True)).startswith(
            intro + "The data are calculated in advance.")
        # The panel only contains the button.
        assert panel(pp.ViewSpec('X', (pp.Field('a'),), query_fields=pp.QueryFields(
            materialized_view=True))) == (
            "The data are calculated in advance and updated by the button "
            "\u201cRefresh view\u201d. See also Query Fields.")
        assert Descriptions(references).query_panel(
            pp.ViewSpec('X', (pp.Field('a'),))) is None

    def test_query_fields_page(self, references, balances, monkeypatch):
        generator = help.CompleteHelpGenerator()
        monkeypatch.setattr(generator, '_topics', lambda: help.HelpTopics(None))
        monkeypatch.setattr(generator, '_column_types', lambda spec_name: {})
        monkeypatch.setattr(generator, '_access_rights', lambda spec_name, view_spec: None)
        title, content = generator._spec_help_content('misc.Balances')
        sections = [x for x in content.content() if isinstance(x, lcg.Section)]
        assert [x.title() for x in sections[:2]] == ['Query fields', 'Form fields']
        # In the order of the panel.
        assert [x.id() for x in sections[0].content() if isinstance(x, lcg.Section)] == [
            'query-field-customer', 'query-field-date', 'query-field-name', 'query-field-total']
        title, content = generator._spec_help_content('misc.Customers')
        assert 'Query fields' not in [x.title() for x in content.content()
                                      if isinstance(x, lcg.Section)]
        assert help.related_spec_names('misc.Balances') == ['misc.Customers']

    def test_query_fields_texts(self, references, balances):
        import pytis.help.review
        texts = {x['id']: x['text'] for x in pytis.help.review.help_texts(
            spec_names=['misc.Balances'], lang='en') if x['kind'] == 'query-field'}
        assert sorted(texts) == ['customer', 'date', 'name', 'total']
        assert texts['date'] == (
            'The balances to this day, see `date` and `query_fields.customer`.')
        # The generated texts refer to the query fields.
        assert 'selected in the field `query_fields.customer`' in texts['name']
        assert texts['total'] == (
            '*Computation:* Depends on the fields `query_fields.date`, `query_fields.customer`.')
        items = pytis.help.review.described_items(spec_names=['misc.Balances'])
        assert [x[1:] for x in items if x[1] == 'query-field'] == [
            ('query-field', 'customer', False), ('query-field', 'date', True),
            ('query-field', 'name', False)]

    def test_query_fields_search(self, references, balances):
        from pytis.help.search import HelpIndex, RESULT_KINDS, index_items
        guide = lcg.ContentNode('help:pytis', title='Guide', content=lcg.p("Guide text."))
        items = index_items(['misc.Balances'], help.HelpTopics(None), guide, lang='en')
        # The field 'total' has no label.
        assert [x['id'] for x in items if x['kind'] == 'query-field'] == [
            'customer', 'date', 'name']
        assert set(x['kind'] for x in items) <= set(RESULT_KINDS)
        results = HelpIndex(items).search('balances to date', lambda name: True)
        assert [x.uri() for x in results] == ['help:spec/misc.Balances#query-field-date']

    def test_described_items(self, references, monkeypatch):
        pp = pytest.importorskip('pytis.presentation')
        import pytis.help.review
        spec = pp.ViewSpec(
            'Orders',
            (pp.Field('id'),
             pp.Field('date', 'Date', descr='Date of the order.'),
             # The generated details are not considered a description.
             pp.Field('customer', 'Customer', codebook='misc.Customers'),
             pp.Field('note', column_label='Note')),
            help='The orders.',
            actions=(pp.ActionGroup(
                'Send',
                pp.Action('mail', 'Mail', lambda r: None, descr='Sends the order.'),
                pp.Action('print', 'Print', lambda r: None),
            ),),
            bindings=(pp.Binding('items', 'Items', 'misc.InvoiceItems', 'invoice'),),
        )
        get = pytis.config.resolver.get
        monkeypatch.setattr(pytis.config.resolver, 'get', lambda name, method: (
            spec if name == 'misc.Orders' else get(name, method)))
        items = pytis.help.review.described_items(
            spec_names=['misc.Orders', 'misc.Customers', 'misc.Orders', 'misc.Unknown'])
        assert items == [
            ('misc.Orders', 'view', None, True),
            ('misc.Orders', 'field', 'date', True),
            ('misc.Orders', 'field', 'customer', False),
            ('misc.Orders', 'field', 'note', False),
            ('misc.Orders', 'action', 'mail', True),
            ('misc.Orders', 'action', 'print', False),
            ('misc.Orders', 'binding', 'items', False),
            ('misc.Customers', 'view', None, False),
            ('misc.Customers', 'field', 'name', False),
        ]
        report = [
            '               total  missing  covered',
            'view               2        1      50%',
            'field              4        3      25%',
            'action             2        1      50%',
            'binding            1        1       0%',
            '',
            '     4  misc.Orders',
            '     2  misc.Customers',
        ]
        assert pytis.help.review.coverage_report(items) == report
        assert pytis.help.review.coverage_report(items, details=True) == report[:7] + [
            '        field customer',
            '        field note',
            '        action print',
            '        binding items',
            '     2  misc.Customers',
            '        view',
            '        field name',
        ]
        assert pytis.help.review.coverage_report(items[:2])[1:] == [
            'view               1        0     100%',
            'field              1        0     100%',
        ]

    def test_source_text(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions, source_text

        def text(field):
            return tuple(source_text(x, 'en')
                         for x in Descriptions().field(field, 'misc.Invoices') if x)

        # The texts written in the specification are literal.
        descr = 'See `date the _date_`:\n\n  * *one*\n  * [http://www.example.com two]\n\nEnd.'
        assert text(pp.Field('a', descr=descr)) == (descr,)
        assert text(pp.Field(
            'a', editable=pp.Computer(lambda r: True, depends=(),
                                      descr='Only for `misc.Customers`.'),
            codebook='misc.Customers', validity_condition=pd.OR(
                pd.EQ('name', pd.sval('x_y')),
                pd.AND(pd.NE('name', pd.sval('1.')), pd.NE('name', pd.sval('*')),
                       pd.NE('name', pd.sval(None))),
            ),
            style=(pp.StyleRule(pp.Style(foreground=pp.Color.RED), pp.Computer(
                lambda r: True, depends=(), descr='Unpaid `date`.')),),
        )) == (
            '*Availability:* Only for `misc.Customers`.\n\n'
            '*Selection restriction:* Only the records where at least one of the following '
            'conditions holds are offered:\n\n'
            '  * the field `misc.Customers.name` has the value x_y\n'
            '  * all of the following conditions hold:\n'
            '      * the field `misc.Customers.name` doesn\'t have the value 1.\n'
            '      * the field `misc.Customers.name` doesn\'t have the value *\n'
            '      * the field `misc.Customers.name` is not empty\n\n'
            '*Highlighting:*\n\n'
            '  * red text (#ff0000): Unpaid `date`.\n\n'
            '*Related views:*\n\n'
            '  * The value is selected from the view `misc.Customers`.',
        )

    def test_index_items(self, references, tmp_path):
        from pytis.help.search import index_items
        (tmp_path / 'topic.txt').write_text(u'= Topic =\n\nSee *the* `misc.Invoices`.')
        guide = lcg.ContentNode('help:pytis', title='Guide', content=lcg.p("Guide text."))
        spec_names = ('misc.Invoices', 'misc.InvoiceItems', 'misc.Unknown')
        items = index_items(spec_names, help.HelpTopics(str(tmp_path)), guide, lang='en')
        assert items[:2] == [
            dict(kind='topic', uri='help:topic/topic', title='Topic',
                 text='See the Invoices.'),
            dict(kind='guide', uri='help:pytis', title='Guide', text='Guide text.'),
        ]
        found = dict(((x['kind'], x['id'], x['specs'][0]), x['title']) for x in items[2:])
        assert found[('view', None, 'misc.Invoices')] == 'Invoices'
        assert found[('field', 'price', 'misc.InvoiceItems')] == 'Price'
        assert found[('action', 'pay', 'misc.Invoices')] == 'Pay invoice'
        assert found[('profile', 'unpaid', 'misc.Invoices')] == 'Unpaid'
        assert found[('binding', 'items', 'misc.Invoices')] == 'Invoice items'
        # Items inherited by more views are present once.
        items = index_items(['misc.Customers', 'misc.Customers'], help.HelpTopics(None), guide)
        assert [x['specs'] for x in items if x['kind'] == 'field'] == [['misc.Customers'] * 2]

    def test_references(self, references):
        references.lcg_text('`date` and `unknown`', 'misc.Invoices')
        assert [(spec_name, r.source, r.error) for spec_name, r in references.references()] == [
            ('misc.Invoices', 'date', None),
            ('misc.Invoices', 'unknown', "Unknown target"),
        ]

    def test_field_constraints(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions

        def text(field, data_type=None):
            return plain_text(Descriptions().field(field, data_type=data_type)[1])

        assert text(pp.Field('a', type=pd.String(maxlen=20))) == (
            'Constraints: At most 20 characters.'
        )
        assert text(pp.Field('a', type=pd.String(maxlen=1))) == (
            'Constraints: At most 1 character.'
        )
        assert text(pp.Field('a', type=pd.String(minlen=3, maxlen=20, unique=True))) == (
            'Constraints: Length 3 to 20 characters. The value must be unique within '
            'the whole view (it can\'t repeat in another record).'
        )
        assert text(pp.Field('a', type=pd.String(minlen=2, maxlen=2))) == (
            'Constraints: Length 2 characters.'
        )
        assert text(pp.Field('a', type=pd.Integer(minimum=0, maximum=100))) == (
            'Constraints: The value is from 0 to 100.'
        )
        assert text(pp.Field('a', type=pd.Float(minimum=0.0, precision=3))) == (
            'Constraints: The value is at least 0. Decimal places: 3.'
        )
        # The type of the data column is used when the specification gives none
        # and the type arguments of the specification take precedence.
        assert text(pp.Field('a'), pd.String(maxlen=20)) == 'Constraints: At most 20 characters.'
        assert text(pp.Field('a', maxlen=10), pd.String(maxlen=20)) == (
            'Constraints: At most 10 characters.'
        )
        # Amounts have obvious decimal places, the values which are not entered
        # by the user have no constraints.
        assert text(pp.Field('a', type=pd.Monetary(precision=2))) is None
        assert text(pp.Field('a', type=pd.String(maxlen=20), editable=False)) == (
            'Availability: The value can not be changed.'
        )
        assert text(pp.Field('a', type=pd.String(maxlen=20), codebook='misc.Customers')) == (
            'Related views:\n\n• The value is selected from the view “Customers”.'
        )
        assert text(pp.Field('a', type=pd.String(maxlen=1), enumerator=('a', 'b'))) == (
            'Values:\n\n• a\n• b'
        )

    def test_field_type_constraints(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions

        def text(field, data_type=None):
            return plain_text(Descriptions().field(field, 'misc.Invoices',
                                                   data_type=data_type)[1])

        def percentage(value):
            """The value must be between 0 and 100."""

        def undescribed(value):
            return None

        even = pp.help("Only even numbers, see `date`.", undescribed)
        assert text(pp.Field('a', constraints=(percentage,))) == (
            'Constraints: The value must be between 0 and 100.'
        )
        assert text(pp.Field('a', type=pd.Integer(constraints=(percentage, undescribed, even)),
                             post_process=pp.help("Spaces are removed.", undescribed))) == (
            'Constraints: The value must be between 0 and 100. Only even numbers, see “Date”. '
            'Spaces are removed.'
        )
        assert text(pp.Field('a', filter=pp.TextFilter.NUMERIC, constraints=(percentage,))) == (
            'Constraints: Only digits can be entered. The value must be between 0 and 100.'
        )
        # The constraints of the data column.
        assert text(pp.Field('a'), pd.Integer(constraints=(percentage,))) == (
            'Constraints: The value must be between 0 and 100.'
        )
        assert text(pp.Field('a', constraints=(undescribed,))) is None
        assert text(pp.Field('a', constraints=(percentage,), editable=False)) == (
            'Availability: The value can not be changed.'
        )

    def test_file_constraints(self, references):
        pytest.importorskip('magic')
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        import pytis.extensions
        from pytis.presentation.descriptions import Descriptions

        def text(field):
            return plain_text(Descriptions().field(field)[1])

        assert text(pp.Field('a', type=pd.Binary(maxlen=5 * 1024 * 1024),
                             filename_extensions=('pdf', 'xml'))) == (
            'Constraints: Files offered for selection: PDF, XML. The maximal file size is 5 MB.'
        )
        assert text(pp.Field('a', type=pd.Binary, constraints=(
            pytis.extensions.mime_type_constraint('application/pdf', 'text/xml'),
        ))) == 'Constraints: Allowed file types: application/pdf, text/xml.'

    def test_nested_rows(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions, source_text

        def text(nested_rows, **kwargs):
            field = pp.Field('items', 'Items', nested_rows=nested_rows, **kwargs)
            return source_text(Descriptions().field(field, 'misc.Invoices')[1], 'en')

        view = pp.NestedRows(name='misc.InvoiceItems', binding_column='invoice')
        assert text(view) == '*Rows:* Records of the view `misc.InvoiceItems`.'
        assert text(view, minlen=1, maxlen=5) == (
            '*Rows:* Records of the view `misc.InvoiceItems`.\n\n'
            '*Constraints:* At least 1 row is required. At most 5 rows are allowed.'
        )
        fields = (
            pp.Field('id', type=pd.Integer()),
            pp.Field('price', 'Unit price', column_label='Price', type=pd.Float(),
                     descr='The price on the `date`.'),
            pp.Field('note', 'Note'),
            # The details of the nested fields are not displayed.
            pp.Field('total', 'Total', type=pd.Float(), editable=False, computer=pp.computer(
                lambda r, price: price)),
        )
        assert text(pp.NestedRows(fields=fields)) == (
            '*Columns:*\n\n'
            '  * *Price*: The price on the `date`.\n'
            '  * *Note*\n'
            '  * *Total*'
        )
        assert text(pp.NestedRows(fields=fields, columns=('note', 'price')), minlen=2) == (
            '*Columns:*\n\n'
            '  * *Note*\n'
            '  * *Price*: The price on the `date`.\n\n'
            '*Constraints:* At least 2 rows are required.'
        )
        # The number of rows doesn't concern a field which can't be edited.
        assert text(view, minlen=1, editable=False) == (
            '*Availability:* The value can not be changed.\n\n'
            '*Rows:* Records of the view `misc.InvoiceItems`.'
        )

    def test_email_constraints(self):
        pp = pytest.importorskip('pytis.presentation')
        import pytis.extensions
        from pytis.presentation.descriptions import Descriptions

        # The docstrings of these functions are developer documentation.
        assert [plain_text(Descriptions().field(pp.Field('a', constraints=(f,)))[1])
                for f in (pytis.extensions.constraints_email,
                          pytis.extensions.constraints_email_many)] == [
            'Constraints: The value must be a valid e-mail address.',
            'Constraints: The value must be a list of valid e-mail addresses separated by commas.',
        ]

    def test_field_input_help(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions

        def text(field):
            return plain_text(Descriptions().field(field, 'misc.InvoiceItems')[1])

        def normalize(value):
            """Remove the spaces around the value."""
            return value.strip()

        def undescribed(value):
            return value.strip()

        assert text(pp.Field('a', filter=pp.TextFilter.NUMERIC)) == (
            'Constraints: Only digits can be entered.'
        )
        assert text(pp.Field('a', filter=pp.TextFilter.INCLUDE_LIST,
                             filter_list=('a', 'b', 'c'))) == (
            'Constraints: Only the following characters can be entered: a b c'
        )
        assert text(pp.Field('a', post_process=pp.PostProcess.UPPER)) == (
            'Constraints: Letters are converted to uppercase.'
        )
        assert text(pp.Field('a', post_process=normalize)) == (
            'Constraints: Remove the spaces around the value.'
        )
        assert text(pp.Field('a', filter=pp.TextFilter.NUMERIC, post_process=normalize)) == (
            'Constraints: Only digits can be entered. Remove the spaces around the value.'
        )
        assert text(pp.Field('a', post_process=pp.help("Spaces are removed.", undescribed))) == (
            'Constraints: Spaces are removed.'
        )
        assert text(pp.Field('a', post_process=undescribed)) is None
        assert text(pp.Field('a', filter=pp.TextFilter.NUMERIC, editable=False)) == (
            'Availability: The value can not be changed.'
        )
        # Default values.
        assert text(pp.Field('a', default=5)) == 'Default value: 5'
        assert text(pp.Field('a', default='')) is None
        assert text(pp.Field('a', type=pd.Boolean, default=True)) == 'Default value: checked'
        assert text(pp.Field('a', type=pd.Boolean, default=False)) is None
        assert text(pp.Field('a', default=undescribed)) is None
        # The docstrings of the data layer are not user help.
        assert text(pp.Field('a', default=pd.ival(5).value)) is None
        assert text(pp.Field('a', default=pp.help("Today.", undescribed))) == (
            'Default value: Today.'
        )
        assert text(pp.Field('a', enumerator=('x', 'y'), default='y',
                             display=lambda v: v.upper())) == (
            'Default value: Y\n\nValues:\n\n• X\n• Y'
        )
        assert text(pp.Field('a', default=5, editable=False)) == (
            'Availability: The value can not be changed.'
        )
        # Copy of the record.
        assert text(pp.Field('a', nocopy=True)) == (
            'Copy of the record: The value is not taken over to a copy of the record.'
        )
        assert text(pp.Field('a', nocopy=True, computer=pp.CbComputer('b', 'c'))) == (
            'Source: The value is taken from the record selected in the field b.'
        )

    def test_style_help(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions, style_look
        descriptions = Descriptions()

        def text(style, spec_name=None):
            return plain_text(descriptions.styles(style, spec_name))

        inactive = pp.Style(background=pp.Color.GRAY10, label='Inactive',
                            descr='The record is not valid.')
        red = pp.Style(foreground=pp.Color.RED, bold=True)
        assert style_look(red) == 'red text, bold'
        assert style_look(red, color_codes=True) == 'red text (#ff0000), bold'
        unnamed = pp.Style(foreground=(1, 2, 3), background=(4, 5, 6))
        assert style_look(unnamed, color_codes=True) == 'text #010203, background #040506'
        assert style_look(unnamed) == 'colored text, colored background'
        assert style_look(pp.Style()) is None

        def date_style(row):
            """Old invoices are gray."""

        assert text(date_style) == 'Old invoices are gray.'
        assert text(red) is None
        assert text(inactive) == (
            '• Inactive (light gray background): The record is not valid.'
        )
        rules = (
            inactive.when(pd.EQ('date', pd.dval(None))),
            red.when(pd.EQ('customer', pd.ival(1)), descr='The main customer.'),
            red.when(pd.GT('customer', pd.ival(5))),
            red.when(pp.help('Late invoices.', pd.LT('date', pd.dval(None)))),
            pp.StyleRule(red, lambda row, date: date),
            pp.StyleRule(pp.Style(slanted=True)),
        )
        assert text(rules, 'misc.Invoices') == (
            '• Inactive (light gray background): Records where the field “Date” is empty.\n'
            '• red text, bold: The main customer.\n'
            '• red text, bold: Records where the field “Customer” is greater than 5.\n'
            '• red text, bold: Late invoices.'
        )
        # The description of the style is used when the condition has none.
        assert text((pp.StyleRule(inactive, lambda row, date: date),)) == (
            '• Inactive (light gray background): The record is not valid.'
        )
        assert text((inactive, red)) == (
            '• Inactive (light gray background): The record is not valid.'
        )
        details = descriptions.field(pp.Field('a', style=rules[1:2]), 'misc.Invoices')[1]
        assert plain_text(details) == (
            'Highlighting:\n\n• red text, bold: The main customer.'
        )
        details = descriptions.field(pp.Field('a', style=date_style), 'misc.Invoices')[1]
        assert plain_text(details) == 'Highlighting: Old invoices are gray.'

    def test_profile_help(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions

        def text(profile):
            return plain_text(Descriptions().profile(profile, 'misc.Invoices'))

        assert text(pp.Profile('a', 'A')) == (None, None)
        assert text(pp.Profile('a', 'A', descr='Unpaid.',
                               filter=pd.EQ('date', pd.dval(None)))) == (
            'Unpaid.', 'Filter: Shows the records where the field “Date” is empty.'
        )
        assert text(pp.Profile('a', 'A', filter=pd.AND(pd.NE('date', pd.dval(None)),
                                                       pd.GE('customer', pd.ival(3))))) == (
            None, 'Filter: Shows the records where the field “Date” is not empty '
            'and the field “Customer” is at least 3.'
        )
        assert text(pp.Profile('a', 'A', filter=pp.help(
            'Paid invoices.', pd.NE('date', pd.dval(None))))) == (
            None, 'Filter: Paid invoices.'
        )
        # The description of a value is used instead of the value.
        for value in (pd.ival(3), pd.ival(None)):
            assert text(pp.Profile('a', 'A', filter=pd.AND(
                pd.EQ('customer', pp.help('the current user', value)),
                pd.NE('date', pp.help('the current date', pd.dval(None))),
            ))) == (None, (
                'Filter: Shows the records where the field “Customer” has the value '
                'the current user and the field “Date” doesn\'t have the value '
                'the current date.'
            ))
        # More than two operands and nested AND/OR operators are listed.
        assert text(pp.Profile('a', 'A', filter=pd.AND(
            pd.EQ('date', pd.dval(None)),
            pd.OR(pd.EQ('customer', pd.ival(1)), pd.EQ('customer', pd.ival(2)),
                  pd.AND(pd.GT('customer', pd.ival(5)), pd.LT('customer', pd.ival(9)))),
        ))) == (None, (
            'Filter: Shows the records where all of the following conditions hold:\n\n'
            '• the field “Date” is empty\n'
            '• at least one of the following conditions holds:\n'
            '  • the field “Customer” has the value 1\n'
            '  • the field “Customer” has the value 2\n'
            '  • the field “Customer” is greater than 5 and the field “Customer” '
            'is less than 9'
        ))
        assert text(pp.Profile('a', 'A', filter=pd.AND(
            pd.EQ('date', pd.dval(None)),
            pd.OR(pd.EQ('customer', pd.ival(1)), pd.EQ('customer', pd.ival(2))),
        ))) == (None, (
            'Filter: Shows the records where all of the following conditions hold:\n\n'
            '• the field “Date” is empty\n'
            '• the field “Customer” has the value 1 or the field “Customer” has the value 2'
        ))
        # Nested operands of the same operator are merged.
        assert text(pp.Profile('a', 'A', filter=pd.AND(
            pd.EQ('date', pd.dval(None)),
            pd.AND(pd.GT('customer', pd.ival(5)), pd.LT('customer', pd.ival(9))),
        ))) == (None, (
            'Filter: Shows the records where all of the following conditions hold:\n\n'
            '• the field “Date” is empty\n'
            '• the field “Customer” is greater than 5\n'
            '• the field “Customer” is less than 9'
        ))
        # Conditions which can not be described automatically.
        assert text(pp.Profile('a', 'A', filter=pd.EQ('unknown', pd.ival(1)))) == (None, None)
        assert text(pp.Profile('a', 'A', filter=pd.GE('date', 'customer'))) == (None, None)

    def test_field_validity_help(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions

        def text(**kwargs):
            field = pp.Field('a', codebook='misc.Invoices', **kwargs)
            return plain_text(Descriptions().field(field, 'misc.InvoiceItems')[1])

        related = '\n\nRelated views:\n\n• The value is selected from the view “Invoices”.'
        assert text(validity_condition=pd.EQ('date', pd.dval(None))) == (
            'Selection restriction: Only the records where the field “Date” is empty '
            'are offered.' + related
        )
        assert text(validity_column='actions') == (
            'Selection restriction: Only the records where the field “Actions” is checked '
            'are offered.' + related
        )
        assert text(validity_condition=pd.AND(pd.NE('date', pd.dval(None)),
                                              pd.EQ('customer', pd.ival(5)))) == (
            'Selection restriction: Only the records where the field “Date” is not empty '
            'and the field “Customer” has the value 5 are offered.' + related
        )
        # Conditions which can not be described automatically.
        assert text(validity_condition=pd.EQ('unknown', pd.ival(1))) == related.strip()
        assert text(validity_condition=pd.GT('date', pd.dval(None))) == related.strip()
        # The help of the condition takes precedence.
        condition = pd.EQ('date', pd.dval(None))
        assert text(validity_condition=pp.help("Only unpaid invoices.", condition)) == (
            'Selection restriction: Only unpaid invoices.' + related
        )
        assert text(validity_condition=pp.help("Only unpaid invoices.")(condition)) == (
            'Selection restriction: Only unpaid invoices.' + related
        )

    def test_field_help(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        import pytis
        from pytis.presentation.descriptions import Descriptions
        view_spec = pytis.config.resolver.get('misc.Invoices', 'view_spec')

        def text(field, spec_name='misc.Invoices'):
            # Return the details of the field help as plain text.
            return plain_text(Descriptions().field(field, spec_name)[1])

        def field_help(field, **kwargs):
            return plain_text(Descriptions().field(field, **kwargs))

        @pp.help('Only the dates after `date`.')
        def date_filter(row, date):
            return None

        def check(row, price):
            """The price must be positive."""

        assert field_help(pp.Field('a')) == (None, None)
        assert field_help(pp.Field('a', descr='The field.')) == ('The field.', None)
        assert field_help(pp.Field('a', descr='The field.', type=pd.String(not_null=True))) == (
            'The field.\n\nThe field is mandatory.', None
        )
        assert field_help(pp.Field('a', type=pd.String, not_null=True)) == (
            'The field is mandatory.', None
        )
        assert field_help(pp.Field('a', type=pd.Boolean(not_null=True))) == (None, None)
        assert text(pp.Field('a', type=pd.String(not_null=True), editable=False)) == (
            'Availability: The value can not be changed.'
        )
        assert text(pp.Field('a', editable=pp.once)) == (
            'Availability: The value can only be entered when the record is inserted.'
        )
        # The properties displayed separately (see field_properties()) are left out.
        assert field_help(pp.Field('a', descr='The field.', type=pd.String(not_null=True)),
                          properties=False) == ('The field.', None)
        assert field_help(pp.Field('a', editable=False), properties=False) == (None, None)
        assert field_help(pp.Field('a', editable=pp.once), properties=False) == (None, None)
        assert text(pp.Field('a', editable=lambda row: True), None) is None
        assert text(pp.Field('a', computer=lambda row: 1, visible=lambda row, date: True,
                             runtime_filter=date_filter, runtime_arguments=lambda row: {},
                             check=check)) == (
            'Visibility: Depends on the field “Date”.\n\n'
            'Selection restriction: Only the dates after “Date”.\n\n'
            'Check: The price must be positive.'
        )
        # The fields the undescribed computers depend on (the field itself left out).
        assert text(pp.Field('price', computer=lambda row, date, customer: 1,
                             editable=lambda row, date: True,
                             check=lambda row, price: None)) == (
            'Computation: Depends on the fields “Date”, “Customer”.\n\n'
            'Availability: Depends on the field “Date”.'
        )

        class Status(pp.Enumeration):
            enumeration = (('o', 'Open'), ('c', 'Closed'))

        # The values of fixed enumerations (labels where possible).
        assert text(pp.Field('a', enumerator=Status)) == (
            'Values:\n\n• Open\n• Closed'
        )
        assert text(pp.Field('a', enumerator=(1, 2), display=lambda row: 'x')) == (
            'Values:\n\n• 1\n• 2'
        )
        assert text(pp.Field('a', type=pd.Boolean)) is None
        assert text(view_spec.field('customer_name')) == (
            'Source: The value is taken from the column “Name” of the record '
            'of the view “Customers” selected in the field “Customer”.'
        )
        # The column 'city' is not in the codebook view.
        assert text(view_spec.field('customer_city')) == (
            'Source: The value is taken from the record of the view “Customers” '
            'selected in the field “Customer”.'
        )
        assert text(view_spec.field('customer_name'), None) == (
            'Source: The value is taken from the record selected in the field '
            'customer.'
        )
        assert text(view_spec.field('customer')) == (
            'Related views:\n\n'
            '• The value is selected from the view “Customers”.'
        )
        # The column 'city' is not in the linked view.
        assert text(pp.Field('a', link=(pp.Link('misc.Customers', 'name', descr='The buyer.'),
                                        pp.Link('misc.Customers', 'city')))) == (
            'Related views:\n\n'
            '• The context menu of the field opens the record of the view “Customers” '
            'whose field “Name” matches the value of this field. The buyer.\n'
            '• The context menu of the field opens the related record of the view '
            '“Customers”.'
        )

    def test_field_properties(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import field_properties

        def labels(*args):
            return [plain_text(label) for label in field_properties(*args)]

        assert labels(pp.Field('a')) == []
        assert labels(pp.Field('a', type=pd.String(not_null=True))) == [
            'text', 'mandatory'
        ]
        assert labels(pp.Field('a', type=pd.Boolean(not_null=True))) == ['yes/no']
        # The type of the data column is used when the specification gives none.
        assert labels(pp.Field('a'), pd.Date(not_null=True)) == ['date', 'mandatory']
        assert labels(pp.Field('a', not_null=False), pd.Date(not_null=True)) == [
            'date'
        ]
        assert labels(pp.Field('a', type=pd.Integer), pd.String()) == ['number']
        assert labels(pp.Field('a', editable=False)) == ['read-only']
        assert labels(pp.Field('a', editable=pp.once)) == ['insert only']
        assert labels(pp.Field('a', type=pd.String(not_null=True),
                               codebook='misc.Customers')) == ['codebook', 'mandatory']
        assert labels(pp.Field('a', computer=lambda row: 1, editable=False)) == [
            'read-only', 'computed'
        ]
        assert [label.property_name() for label in field_properties(
            pp.Field('a', type=pd.String(not_null=True), editable=pp.once)
        )] == ['text', 'mandatory', 'insert-only']

    @pytest.mark.parametrize(('areas', 'tooltip', 'area'), (
        ({'access': 'Access data'}, 'Access data (access)', '“Access data” (access)'),
        ({'access': None}, 'access', '“access”'),
        ({}, 'access', '“access”'),
    ))
    def test_encrypted_field(self, references, monkeypatch, areas, tooltip, area):
        pp = pytest.importorskip('pytis.presentation')
        import pytis.presentation.descriptions as descriptions
        reads = []
        crypto_areas = descriptions._CryptoAreas()
        monkeypatch.setattr(crypto_areas, '_read', lambda: reads.append(1) or areas)
        monkeypatch.setattr(descriptions, '_crypto_areas', crypto_areas)
        field = pp.Field('a', crypto_name='access')
        label, = descriptions.field_properties(field)
        exporter = lcg.HtmlExporter()
        context = exporter.context(lcg.ContentNode('test', content=label), 'en')
        assert sorted_attributes(label.export(context)) == (
            '<span class="section-label property-label property-encrypted" '
            'title="The value is stored encrypted, only users with access to its encryption area '
            'can display it. Encryption area: %s">encrypted</span>' % tooltip
        )
        for editable, text in ((None, 'display and edit it'), (False, 'display it')):
            field = pp.Field('a', crypto_name='access', editable=editable)
            details = descriptions.Descriptions().field(field, properties=False)[1]
            assert plain_text(details) == (
                'Encryption: The value is stored encrypted in the area %s. '
                'Only users with access to this area can %s.' % (area, text)
            )
        assert len(reads) == 1

    def test_encryption_areas_not_available(self, monkeypatch):
        util = pytest.importorskip('pytis.util')
        import pytis.presentation.descriptions as descriptions

        def data_object(name, quiet=False):
            assert quiet
            raise util.ProgramError("Unable to create data object:", name)

        monkeypatch.setattr(util, 'data_object', data_object)
        assert descriptions._CryptoAreas().title('access') == 'access'

    @pytest.mark.parametrize(('ftype', 'label'), (
        ('Boolean', 'yes/no'),
        ('Monetary', 'amount'),
        ('Float', 'number'),
        ('Serial', 'number'),
        ('DateRange', 'period'),
        ('IntegerRange', 'range'),
        ('Date', 'date'),
        ('Time', 'time'),
        ('DateTime', 'date and time'),
        ('Iban', 'IBAN'),
        ('Image', 'image'),
        ('Binary', 'file'),
        ('String', 'text'),
        ('JSON', None),
    ))
    def test_field_type_label(self, references, ftype, label):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import field_type_label
        assert field_type_label(pp.Field('a', type=getattr(pd, ftype))) == label
        assert field_type_label(pp.Field('a'), getattr(pd, ftype)()) == label

    def test_property_label(self):
        from pytis.presentation.descriptions import PropertyLabel
        label = PropertyLabel('mandatory', 'povinné')
        exporter = lcg.HtmlExporter()
        context = exporter.context(lcg.ContentNode('test', content=label), 'en')
        assert label.export(context) == (
            '<span class="section-label property-label property-mandatory">povinné</span>'
        )

    def test_property_tooltip(self):
        pp = pytest.importorskip('pytis.presentation')
        from pytis.presentation.descriptions import field_properties
        label, = field_properties(pp.Field('a', editable=pp.once))
        exporter = lcg.HtmlExporter()
        context = exporter.context(lcg.ContentNode('test', content=label), 'en')
        assert sorted_attributes(label.export(context)) == (
            '<span class="section-label property-label property-insert-only" '
            'title="The value can only be entered when a new record is inserted.">'
            'insert only</span>'
        )

    def test_property_icons(self):
        # Each property has an icon in the style sheet.
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import field_properties
        fields = [pp.Field('a', type=getattr(pd, name)) for name in (
            'Boolean', 'DateRange', 'IntegerRange', 'Monetary', 'Integer', 'Date', 'Time',
            'DateTime', 'TimeInterval', 'Iban', 'Email', 'Color', 'Password', 'Image',
            'Binary', 'String',
        )] + [
            pp.Field('a', type=pd.String, enumerator=pd.FixedEnumerator(('x', 'y'))),
            pp.Field('a', type=pd.String(not_null=True), codebook='misc.Customers',
                     editable=pp.once, crypto_name='access'),
            pp.Field('a', computer=lambda row: 1, editable=False),
        ]
        names = set(label.property_name() for field in fields for label in field_properties(field))
        assert len(names) == 23
        # All of them are explained by the legend.
        from pytis.presentation.descriptions import property_legend
        legend = property_legend()
        exporter = lcg.HtmlExporter()
        html = legend.export(exporter.context(lcg.ContentNode('test', content=legend), 'en'))
        assert sorted(re.findall(r'property-label property-([a-z-]+)', html)) == sorted(names)
        assert 'The value must be filled in.' in html
        filename = os.path.join(os.path.dirname(help.__file__), '..', '..', 'resources', 'css',
                                'pytis-help.css')
        with io.open(filename, encoding='utf-8') as f:
            styles = f.read()
        rules = re.findall(r'((?:\.property-[a-z-]+,?\s+)+)\{\s+--property-icon: url\(', styles)
        assert names == set(re.findall(r'\.property-([a-z-]+)', ' '.join(rules)))

    def test_field_type_label_special(self, references):
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import field_type_label
        assert field_type_label(pp.Field('a')) is None
        assert field_type_label(pp.Field('a', type=pd.String, codebook='misc.Customers')) is None
        assert field_type_label(pp.Field('a', type=pd.String,
                                         enumerator=pd.FixedEnumerator(('x', 'y')))) == 'selection'
        assert field_type_label(pp.Field('a', type=pd.Boolean,
                                         enumerator=pd.FixedEnumerator((True, False)))) == 'yes/no'

    def test_binding_help(self, references):
        pp = pytest.importorskip('pytis.presentation')
        from pytis.presentation.descriptions import Descriptions

        def binding_help(binding, spec_name=None):
            return plain_text(Descriptions().binding(binding, spec_name))

        def text(binding):
            # Return the details of the binding help as plain text.
            return binding_help(binding, 'misc.Invoices')[1]

        @pp.help('Only the unpaid items.')
        def condition(row):
            """Developer documentation."""

        def prefill(row):
            """The price is prefilled."""

        assert binding_help(pp.Binding('b', 'B', 'misc.InvoiceItems',
                                       condition=lambda row: None, descr='Items.')) == (
            'Items.', None
        )
        assert text(pp.Binding('b', 'B', 'misc.InvoiceItems', 'invoice', condition=condition,
                               prefill=prefill, enabled=lambda row: True)) == (
            'Form content: Records of the view “Invoice items” '
            'whose field “Invoice” refers to the current record.\n\n'
            'Only the unpaid items.\n\n'
            'Prefill: The price is prefilled.'
        )
        assert binding_help(pp.Binding('b', 'B', 'misc.InvoiceItems', condition=condition,
                                       enabled=pp.computer(lambda row, paid: True))) == (
            None, 'Form content: Only the unpaid items.\n\n'
            'Availability: Depends on the field paid.'
        )
        assert text(pp.Binding('b', 'B', 'misc.InvoiceItems', 'invoice_date')) == (
            'Form content: Records of the view “Invoice items” '
            'whose field “Invoice date” refers to the field “Date” of the current record.'
        )
        assert text(pp.Binding('b', 'B', 'misc.InvoiceItems', 'unknown')) == (
            'Form content: Records of the view “Invoice items” '
            'related to the current record.'
        )
        assert text(pp.Binding('b', 'B', 'misc.Customers', 'customer', single=True)) == (
            'Form content: The record of the view “Customers” '
            'selected in the field “Customer” of the current record.'
        )

    def test_action_help(self):
        pp = pytest.importorskip('pytis.presentation')
        from pytis.presentation.descriptions import Descriptions

        def action_help(action):
            return plain_text(Descriptions().action(action))

        def handler(row):
            """Prints the invoice."""

        @pp.help('Only for unpaid invoices.')
        def enabled(row):
            """Developer documentation."""

        assert action_help(pp.Action('a', 'A', handler)) == ('Prints the invoice.', None)
        assert action_help(pp.Action('a', 'A', handler, enabled=False)) == (
            'Prints the invoice.', None
        )
        assert action_help(pp.Action('a', 'A', enabled=lambda row: True)) == (None, None)
        assert action_help(pp.Action('a', 'A', handler, enabled=enabled)) == (
            'Prints the invoice.', 'Availability: Only for unpaid invoices.'
        )
        assert action_help(pp.Action('a', 'A', enabled=pp.computer(
            lambda row, paid: not paid, descr='Only for unpaid invoices.'
        ))) == (None, 'Availability: Only for unpaid invoices.')
        assert action_help(pp.Action('a', 'A', enabled=pp.computer(
            lambda row, paid, total: not paid and total
        ))) == (None, 'Availability: Depends on the fields paid, total.')

    def test_record_check_help(self):
        pp = pytest.importorskip('pytis.presentation')
        from pytis.presentation.descriptions import Descriptions

        def record_check_help(view_spec):
            return [plain_text(x) for x in Descriptions().record_checks(view_spec)]

        def check1(row, start, end):
            """The end must not precede the start."""

        @pp.help('The total must be positive.')
        def check2(row, total):
            """Developer documentation."""

        fields = (pp.Field('start'), pp.Field('end'), pp.Field('total'))
        assert record_check_help(pp.ViewSpec('T', fields)) == []
        assert record_check_help(pp.ViewSpec('T', fields, check=check1)) == [
            'The end must not precede the start.'
        ]
        assert record_check_help(pp.ViewSpec('T', fields, check=(
            check1, lambda row, total: None, check2,
        ))) == ['The end must not precede the start.', 'The total must be positive.']

    def _generator(self, cls):
        # The constructor needs the application specification (for resource dirs).
        return cls.__new__(cls)

    @pytest.mark.skipif(sys.version_info[0] < 3,  # TODO NOPY2
                        reason="LCG for Python 2 doesn't support section labels")
    def test_item(self, references):
        section = self._generator(help.SpecHelpGenerator)._item(
            'binding-a', 'A', lcg.p('Text.'), ('mandatory',), spec_name='misc.InvoiceItems')
        assert section.id() == 'binding-a'
        assert section.title() == 'A'
        exporter = lcg.HtmlExporter()
        context = exporter.context(lcg.ContentNode('test', content=section), 'en')
        link, label = section.labels()
        assert link.export(context) == (
            '<a href="help:spec/misc.InvoiceItems" title="Help of the view Invoice items">'
            '<span class="icon open-link-icon"></span></a>'
        )
        assert label == 'mandatory'

    def test_complete_generator(self, monkeypatch):
        import pytis.form
        menu = ['item']

        class App(object):
            help_menu = menu
        monkeypatch.setattr(pytis.form, 'app', App())
        generator = self._generator(help.CompleteHelpGenerator)
        assert generator._menu() is menu
        assert generator._has_access('misc.Invoices') is True

    def test_styles_node(self, monkeypatch):
        pp = pytest.importorskip('pytis.presentation')
        styles = (pp.Style(bold=True, label='Important', descr='Needs attention.'),)
        monkeypatch.setattr(help.CompleteHelpGenerator, '_styles', lambda self: styles)
        node = help.CompleteHelpGenerator()._styles_node()
        assert node.id() == 'help:styles'
        assert node.title() == 'Highlighting'
        monkeypatch.setattr(help.CompleteHelpGenerator, '_styles', lambda self: ())
        assert help.CompleteHelpGenerator()._styles_node() is None

    def test_style_samples(self, monkeypatch):
        pp = pytest.importorskip('pytis.presentation')
        styles = (
            pp.Style(background=pp.Color.GRAY10, label='Inactive', descr='Not valid.'),
            pp.Style(foreground=(1, 2, 3), bold=True, slanted=True, overstrike=True,
                     underline=True, descr='Other.'),
            pp.Style(label='Plain', descr='No visible property.'),
        )
        monkeypatch.setattr(help.CompleteHelpGenerator, '_styles', lambda self: styles)
        node = help.CompleteHelpGenerator()._styles_node()
        exporter = lcg.HtmlExporter()
        html = node.content().export(exporter.context(node, None))
        assert re.findall(r'<li[^>]*>(.*?)</li>', sorted_attributes(html)) == [
            '<span class="style-sample" style="background-color: #e1e1e1" '
            'title="light gray background (#e1e1e1)">Inactive</span> '
            '(light gray background): Not valid.',
            '<span class="style-sample" style="color: #010203; font-weight: bold; '
            'font-style: italic; text-decoration: line-through underline" '
            'title="text #010203, bold, italics, struck through, underlined">colored text, '
            'bold, italics, struck through, underlined</span>: Other.',
            'Plain: No visible property.',
        ]

    @requires_markdown
    def test_markdown_style_look(self, monkeypatch):
        import pytis.help.markdown
        pp = pytest.importorskip('pytis.presentation')
        styles = (
            pp.Style(background=pp.Color.GRAY10, label='Inactive', descr='Not valid.'),
            pp.Style(foreground=(1, 2, 3), descr='Other.'),
        )
        generator_class = pytis.help.markdown.MarkdownHelpGenerator
        monkeypatch.setattr(generator_class, '_styles', lambda self: styles)
        node = generator_class()._styles_node()
        exporter = markdown_exporter()()
        text = exporter.export(exporter.context(node, None))
        assert '- Inactive (light gray background (#e1e1e1)): Not valid.\n' in text
        assert '- text #010203: Other.\n' in text

    def test_complete_generator_data_object_errors(self, monkeypatch):
        import pytis.util
        # Skip the initialization of the base class needing the application specification.
        monkeypatch.setattr(help.HelpGenerator, '__init__', lambda self, lang=None: None)
        generator = help.CompleteHelpGenerator()

        def data_object(spec_name, quiet=False):
            raise pytis.util.ResolverError("No table")
        monkeypatch.setattr(pytis.util, 'data_object', data_object)
        assert generator._column_types('misc.Invoices') == {}
        assert generator._column_types('misc.Customers') == {}
        assert [(name, str(e)) for name, e in generator.data_object_errors()] == [
            ('misc.Customers', 'No table'), ('misc.Invoices', 'No table'),
        ]

    @requires_markdown
    def test_item_markdown(self, references):
        import pytis.help.markdown
        generator = self._generator(pytis.help.markdown.MarkdownHelpGenerator)
        section = generator._item('binding-a', 'A', lcg.p('Text.'), ('mandatory',),
                                  spec_name='misc.InvoiceItems')
        assert section.labels() == ()
        link = section.heading().content()[0]
        assert isinstance(link, lcg.Link)
        assert link.target(None).uri() == 'help:spec/misc.InvoiceItems'

    def test_generated_markup(self, references):
        """The values are not interpreted as markup in the generated descriptions."""
        pp = pytest.importorskip('pytis.presentation')
        pd = pytest.importorskip('pytis.data')
        from pytis.presentation.descriptions import Descriptions
        field = pp.Field('a', enumerator=('#1', '*a*', '[b]', '`date`', '<i>'), default='*a*')
        profile = pp.Profile('a', 'A', filter=pd.EQ('customer', pd.sval('*x* [y z]')))
        content = lcg.coerce((Descriptions().field(field, 'misc.Invoices')[1],
                              Descriptions().profile(profile, 'misc.Invoices')[1]))
        exporter = lcg.HtmlExporter()
        html = exporter.export(exporter.context(lcg.ContentNode('test', content=content), 'en'))
        assert re.findall(r'<li[^>]*>(.*?)</li>', html) == [
            '#1', '*a*', '[b]', '`date`', '&lt;i&gt;'
        ]
        assert '<strong>Default value:</strong> *a*</p>' in html
        assert ('the field <a href="help:spec/misc.Invoices#field-customer">Customer</a> '
                'has the value *x* [y z].</p>') in html

    def test_translated_sentence(self, references):
        """The links are at their places in the translated sentence."""
        pytest.importorskip('pytis.presentation')
        from pytis.presentation.descriptions import Sentence
        exporter = lcg.HtmlExporter()
        node = lcg.ContentNode('test', content=lcg.Content())
        sentence = Sentence('100%% of %(b)s & %(a)s, %(b)s', a=lcg.strong('A'), b='<B>')
        assert sentence.export(exporter.context(node, 'en')) == (
            '100% of &lt;B&gt; &amp; <strong>A</strong>, &lt;B&gt;'
        )

    def test_formatted_text_language(self, references, monkeypatch):
        """The generated texts are translated to the environment language."""
        import os
        import pytis.util
        pp = pytest.importorskip('pytis.presentation')
        if not any(os.path.exists(os.path.join(path, 'cs', 'LC_MESSAGES', 'pytis-data.mo'))
                   for path in pytis.util.translation_path()):
            pytest.skip("Translations not compiled")
        from pytis.presentation.descriptions import Descriptions
        monkeypatch.setattr(pytis.util, 'environment_language', lambda *args, **kwargs: 'cs')
        assert plain_text(Descriptions().field(pp.Field('a', editable=False)))[1] == (
            'Dostupnost: Hodnotu nelze měnit.'
        )

    @pytest.fixture
    def translated(self, references, config, monkeypatch):
        """Specification with titles translated to Czech in an English environment."""
        import pytis.util
        import pytis.presentation as pp
        from pytis.presentation.references import References

        def _(text, translation):
            return lcg.SelfTranslatableText(text, translations={'cs': translation})
        spec = pp.ViewSpec(_('Customers', 'Zákazníci'), (
            pp.Field('city', _('City', 'Obec'), descr="See `name` and `misc.Customers`."),
            pp.Field('name', _('Name', 'Jméno'), column_label=_('N.', 'J.')),
        ), help="See `name`, `misc.Customers` and `name the custom text`.")

        class Resolver(object):
            def get(self, name, method):
                if name != 'misc.Customers':
                    raise pytis.util.ResolverError(name)
                return () if method == 'binding_spec' else spec

            def specification(self, name):
                raise pytis.util.ResolverError(name)
        monkeypatch.setattr(pytis.util, 'environment_language', lambda *args, **kwargs: 'en')
        config.resolver = Resolver()
        return References()

    @pytest.mark.parametrize(('lang', 'title', 'name'), (
        ('en', 'Customers', 'Name'),
        ('cs', 'Zákazníci', 'Jméno'),
    ))
    def test_reference_titles_language(self, translated, lang, title, name):
        """The titles in links are translated to the output language."""
        from pytis.presentation.descriptions import HelpText, formatted_text
        exporter = lcg.HtmlExporter()
        content = HelpText("See `name`, `misc.Customers` and `name my text`.",
                           'misc.Customers', translated)
        context = exporter.context(lcg.ContentNode('test', content=lcg.Content()), lang)
        html = context.localize(content.export(context))
        assert [re.sub('<[^>]*>', '', x) for x in re.findall('<a .*?</a>', html)] == [
            name, title, 'my text',
        ]
        assert re.sub('[„“”]', '"', formatted_text(content, lang=lang)[0]) == (
            'See "%s", "%s" and my text.' % (name, title)
        )

    @pytest.mark.parametrize(('lang', 'fields'), (
        (None, ['city', 'name']),  # City, N. (Name)
        ('en', ['city', 'name']),
        ('cs', ['name', 'city']),  # J. (Jméno), Obec
    ))
    def test_field_order_language(self, translated, monkeypatch, lang, fields):
        """The fields are sorted by their labels in the output language."""
        help = pytest.importorskip('pytis.help.help')
        generator = help.CompleteHelpGenerator(lang=lang)
        monkeypatch.setattr(generator, '_column_types', lambda spec_name: {})
        monkeypatch.setattr(generator, '_access_rights', lambda spec_name, view_spec: None)
        title, content = generator._spec_help_content('misc.Customers')
        exporter = lcg.HtmlExporter()
        context = exporter.context(lcg.ContentNode('test', content=content), lang)
        html = context.localize(content.export(context))
        assert re.findall('id="field-([a-z]+)"', html) == fields

    def test_field_label_language(self, translated):
        """The label and the column label are compared in the output language."""
        import pytis.presentation as pp
        from pytis.presentation.descriptions import field_label
        field = pp.Field('max', lcg.SelfTranslatableText('Max', translations={'cs': 'Nejvýše'}),
                         column_label=lcg.SelfTranslatableText('Max', translations={'cs': 'Max'}))
        for lang, label in (('en', 'Max'), ('cs', 'Max (Nejvýše)')):
            localize = lcg.Localizer(lang).localize
            assert localize(field_label(field, localize)) == label

    def test_encryption_area_language(self, translated, monkeypatch):
        """The quotation marks of the encryption area remain translatable."""
        from pytis.presentation import descriptions
        monkeypatch.setattr(descriptions, '_', lambda text, *args: lcg.SelfTranslatableText(
            text, *args, translations={'cs': text.replace('“%s”', '„%s“')}))
        areas = descriptions._CryptoAreas()
        monkeypatch.setattr(areas, '_read', lambda: {'a': 'Area'})
        assert [lcg.Localizer(lang).localize(areas.title('a', quote=True))
                for lang in ('en', 'cs')] == ['“Area” (a)', '„Area“ (a)']

    def test_application_title_language(self, translated, tmp_path, monkeypatch):
        """The title containing the name of the application remains translatable."""
        help = pytest.importorskip('pytis.help.help')
        (tmp_path / 'index.txt').write_text(u'= Index =\n\nSee `misc.Customers`.')
        from pytis.help.search import index_items
        items = index_items([], help.HelpTopics(str(tmp_path)),
                            lcg.ContentNode('guide', content=lcg.Content()), lang='cs')
        assert 'Zákazníci' in items[0]['text']
        generator = help.CompleteHelpGenerator(lang='cs')
        monkeypatch.setattr(generator, '_application_help_nodes', lambda: ())
        monkeypatch.setattr(generator, 'user_guide', lambda: lcg.ContentNode(
            'help:pytis', content=lcg.Content()))
        assert isinstance(generator.help_page('help:application').title(), lcg.TranslatableText)

    def test_help_text(self, references):
        """The text is parsed, the references are links and the prefix is in the paragraph."""
        from pytis.presentation.descriptions import HelpText
        exporter = lcg.HtmlExporter()
        node = lcg.ContentNode('test', content=lcg.Content())

        def export(*args, **kwargs):
            return HelpText(*args, **kwargs).export(exporter.context(node, 'en'))
        link = '<a href="help:spec/misc.Invoices#field-date">Date</a>'
        assert export('*The* `date`.', 'misc.Invoices', inline=True) == (
            '<strong>The</strong> ' + link + '.'
        )
        assert export('The `date`.\n\nMore.', 'misc.Invoices',
                      prefix=(lcg.TextContent('A: '),)) == (
            '<p>A: The ' + link + '.</p><p>More.</p>'
        )
        assert export('  * item', prefix=(lcg.TextContent('A:'),)).startswith('<p>A:</p><ul')

    @pytest.mark.skipif(sys.version_info[0] < 3,  # TODO NOPY2
                        reason="LCG for Python 2 doesn't support formatting")
    def test_formatted_text(self, references):
        from pytis.presentation import descriptions

        def formatted_text(text, spec_name=None, **kwargs):
            return descriptions.formatted_text(descriptions.HelpText(text, spec_name), **kwargs)
        text = ('The `date` of payment.\n\n'
                '>> .tip\nPay in time.\n<<\n\n'
                '  * first item which is long enough to be wrapped onto the next line\n'
                '  * second\n')
        result, complete = formatted_text(text, 'misc.Invoices', width=40)
        assert result == ('The “Date” of payment.\n'
                          '\n'
                          'Tip: Pay in time.\n'
                          '\n'
                          '• first item which is long enough to be\n'
                          '  wrapped onto the next line\n'
                          '• second')
        assert complete is False  # Contains a reference.
        assert formatted_text('Plain text.', width=40) == ('Plain text.', True)
        assert formatted_text('[http://www.example.com Link] text.') == ('Link text.', False)
        assert formatted_text(text, 'misc.Invoices', width=40, max_lines=3) == (
            'The “Date” of payment.\n\nTip: Pay in time. …', False)


class TestSearch(object):

    ITEMS = [
        dict(kind='topic', uri='help:topic/invoicing', title='Invoicing',
             text='How to create an invoice for a customer.'),
        dict(kind='view', id=None, title='Invoices', text='', specs=['Invoices']),
        dict(kind='view', id=None, title='Orders', text='', specs=['Orders']),
        dict(kind='view', id=None, title='Secret', text='', specs=['Secret']),
        dict(kind='field', id='date', title='Date', text='When it happened.',
             specs=['Orders', 'Invoices', 'Secret']),
        dict(kind='field', id='code', title='K\xf3d', text='The code of the p\u0159\xedjemce.',
             specs=['Secret']),
        dict(kind='action', id='pay', title='Pay invoice', text='', specs=['Invoices']),
    ]

    def _search(self, query, denied=('Secret',), **kwargs):
        from pytis.help.search import HelpIndex
        return HelpIndex(self.ITEMS).search(query, lambda name: name not in denied, **kwargs)

    def test_fold(self):
        from pytis.help.search import fold
        assert fold('P\u0159\xedli\u0161\n \u017dLU\u0164OU\u010cK\xdd ') == 'prilis zlutoucky'

    @pytest.mark.parametrize('query, titles', (
        # The pages precede the parts of the views, the titles precede the texts.
        ('INVOIC', ['Invoicing', 'Invoices', 'Pay invoice']),
        ('invoice', ['Invoices', 'Pay invoice', 'Invoicing']),
        ('invoice customer', ['Invoicing']),
        ('date', ['Date']),
        # The words with the same beginning follow the exact matches.
        ('invoices', ['Invoices', 'Invoicing', 'Pay invoice']),
        ('invoiced', ['Invoicing', 'Invoices', 'Pay invoice']),
        ('payment invoiced', []),
        ('customers created', ['Invoicing']),
        ('dates', ['Date']),
        ('dating', []),
        # The title of the field and the title of its view.
        ('date order', ['Date']),
        ('kod', []),
        ('unknown', []),
        ('', []),
    ))
    def test_search(self, query, titles):
        assert [r.title for r in self._search(query)] == titles

    def test_search_views(self):
        result, = self._search('date')
        assert result.specs == [('Orders', 'Orders'), ('Invoices', 'Invoices')]
        assert not result.more
        assert result.uri() == 'help:spec/Orders#field-date'
        assert result.uri('Invoices') == 'help:spec/Invoices#field-date'
        result, = self._search('date', preferred=('Invoices',))
        assert result.uri() == 'help:spec/Invoices#field-date'
        result, = self._search('date order')
        assert result.specs == [('Orders', 'Orders')]
        assert self._search('invoicing')[0].uri() == 'help:topic/invoicing'

    def test_search_limit(self):
        # The access rights are not checked more than necessary.
        from pytis.help.search import HelpIndex
        checked = []
        items = [dict(kind='field', id='f%d' % i, title='Field %d' % i, text='',
                      specs=['A%d' % i]) for i in range(9)]
        results = HelpIndex(items).search('field', lambda name: checked.append(name) or True,
                                          limit=3)
        assert [r.title for r in results] == ['Field 0', 'Field 1', 'Field 2']
        assert checked == ['A0', 'A1', 'A2']

    def test_excerpt(self):
        result, = self._search('prijemce', denied=())
        assert result.excerpt() == [('The code of the ', False), ('p\u0159\xedjemce', True),
                                    ('.', False)]
        text = 'word ' * 100 + 'needle ' + 'word ' * 100
        from pytis.help.search import HelpResult
        parts = HelpResult(dict(kind='topic', uri='x', title='', text=text), ['needle']).excerpt(60)
        assert parts[0] == ('\u2026 ', False) and parts[-1] == (' \u2026', False)
        assert ('needle', True) in parts
        assert len(''.join(x for x, found in parts)) <= 65

    def test_excerpt_prefixes(self):
        # The whole word is marked when only its beginning matches.
        result, = self._search('customers created')
        assert [text for text, found in result.excerpt() if found] == ['create', 'customer']
        result, = self._search('customer')
        assert [text for text, found in result.excerpt() if found] == ['customer']

    @pytest.mark.parametrize('query', (
        'invoices', 'invoiced', 'customers created', 'dates orders', 'needles', 'word needling',
        'p\u0159\xedjemc\u016f k\xf3dy', '(a+b)*c [x',
        'INVOIC', 'invoice', 'invoice customer', 'date', 'date order', 'k\xd3d', 'needle', '(a+b',
        'pay  pay', 'unknown', 'e', '',
    ))
    def test_static_script(self, query):
        # The script of the static HTML export must find the same items in the
        # same order and display the same excerpts as the application.
        import pytis.help.search as search
        try:
            subprocess.check_output(['node', '--version'])
        except (EnvironmentError, subprocess.CalledProcessError):
            pytest.skip("Node.js not available")
        items = self.ITEMS + [
            dict(kind='guide', uri='help:pytis/x', title='X',
                 text='word ' * 100 + 'n\xe9edle (A+B) p\u0159\xedjemce ' + 'word ' * 100),
            dict(kind='field', id='shared', title='Shared date', text='',
                 specs=['A', 'B', 'Invoices', 'C']),
        ]
        menu = ['Invoices']
        script = os.path.join(os.path.dirname(__file__), '..', '..', 'javascript',
                              'pytis-help-search.js')
        if not os.path.exists(script):
            pytest.skip("JavaScript sources not available")
        with io.open(script, encoding='utf-8') as f:
            code = f.read()
        index = dict(items=[dict(item, page=item.get('uri')) for item in items], menu=menu,
                     pages=dict((name, 'help:spec/' + name)
                                for item in items for name in item.get('specs', ())))
        output = subprocess.check_output(['node', '-e', 'globalThis.window = {}\n' + code + """
            let [index, query] = %s
            let search = window.pytis_help_search
            console.log(JSON.stringify(search.search(index, query, 50).map(x => [
                search.uri(index, x.item, x.specs[0]), x.item.title, x.specs, x.more,
                search.excerpt(x.item.text, query, 200, x.prefixes),
            ])))
        """ % json.dumps([index, query])])
        assert json.loads(output.decode('utf-8')) == [
            [result.uri(), result.title, [name for name, title in result.specs], result.more,
             [list(part) for part in result.excerpt()]]
            for result in search.HelpIndex(items).search(query, lambda name: True, preferred=menu)
        ]

    def test_static_export(self, tmp_path, monkeypatch):
        import pytis.help.help
        import pytis.help.static

        def index_items(spec_names, topics, guide, lang=None):
            requested.extend(spec_names)
            return [item for item in self.ITEMS + [
                dict(kind='guide', uri='help:pytis/hidden', title='Hidden', text='')
            ] if 'uri' in item or set(item['specs']) & set(spec_names)]

        class Generator(help.HelpGenerator):

            def _application_help_nodes(self):
                return [self.ContentNode('help:application/1', title='Orders', content=lcg.p(
                    lcg.link('help:spec/Invoices', 'Invoices'), lcg.link('help:spec/Secret', 'S'),
                ), globals=dict(spec_name='Orders'))]

            def _has_access(self, spec_name):
                return spec_name != 'Secret'

            def _spec_help_content(self, spec_name):
                return spec_name, lcg.p('Help')

            def _topics(self):
                return Topics()

            def user_guide(self):
                return self.ContentNode('help:pytis', title='Guide', content=lcg.p('Guide'))

        class Topics(object):
            def index_content(self):
                return lcg.p('Index')

        requested = []
        monkeypatch.setattr(pytis.help.help, 'index_items', index_items)
        directory = str(tmp_path)
        assert pytis.help.static.export_html(directory, lang='en', generator=Generator()) == []
        assert requested == ['Orders', 'Invoices']

        def read(*path):
            with io.open(os.path.join(directory, *path), encoding='utf-8') as f:
                return f.read()
        page = read('spec', 'Invoices.html')
        assert 'action="../search.html"' in page and 'role="search"' in page
        page = read('search.html')
        assert 'src="_resources/scripts/pytis-help-search.js"' in page
        assert 'src="_resources/scripts/search-index.js"' in page
        script = read('_resources', 'scripts', 'search-index.js')
        prefix = 'window.pytis_help_index = '
        assert script.startswith(prefix)
        data = json.loads(script[len(prefix):].rstrip(';\n'))
        assert data['menu'] == ['Orders']
        assert data['pages']['Orders'] == 'application/1.html'
        assert data['pages']['Invoices'] == 'spec/Invoices.html'
        assert data['texts']['all'] == 'Results for \u201c%(query)s\u201d: %(count)s'
        # Only the exported pages are searched.
        assert not [item for item in data['items'] if item.get('uri')]

    def test_load(self, tmp_path, monkeypatch):
        from pytis.help import search
        source = tmp_path / 'source.py'
        source.write_text('a')
        directory = tmp_path / 'help'
        monkeypatch.setattr(search, '_sources', lambda: [str(source)])
        assert search.HelpIndex.load(None) is None
        assert search.HelpIndex.load(str(directory), lang='en') is None
        search.HelpIndex(self.ITEMS).save(str(directory), lang='en')
        index = search.HelpIndex.load(str(directory), lang='en')
        assert [r.title for r in index.search('pay', lambda name: True)] == ['Pay invoice']
        assert search.HelpIndex.load(str(directory), lang='cs') is None
        # The index is not used after a change of the application or the topics.
        source.write_text('b')
        assert search.HelpIndex.load(str(directory), lang='en') is None
        search.HelpIndex(self.ITEMS).save(str(directory), lang='en')
        (directory / 'topic.txt').write_text('= Topic =')
        assert search.HelpIndex.load(str(directory), lang='en') is None

    def test_sources(self):
        import pytis
        from pytis.help import search
        directory = os.path.dirname(os.path.abspath(pytis.__file__))
        names = [os.path.relpath(name, directory).replace(os.sep, '/')
                 for name in search._sources()]
        assert 'help/search.py' in names
        assert 'presentation/spec.py' in names
        # Changes of the user interface and tests don't invalidate the index.
        assert not [name for name in names if name.startswith('form/')]
        assert 'help/test.py' not in names
        assert 'demo/test_app.py' not in names

    def test_results_page(self, monkeypatch):
        from pytis.help.search import HelpIndex
        node_cls = help.HelpGenerator.ContentNode
        generator = help.HelpGenerator.__new__(help.HelpGenerator)
        generator._search_index = HelpIndex(self.ITEMS)
        generator._resource_provider = None
        generator._root_node = root = node_cls('help:', title='', content=lcg.Content())
        monkeypatch.setattr(generator, '_has_access', lambda name: name != 'Secret')
        uri = generator.search_uri('d\xe1te #2')
        assert uri == 'help:search?q=d%C3%A1te%20%202'
        assert generator.search_available()

        def html(query):
            node = generator.help_page(generator.search_uri(query))
            assert node.root() is root and not root.children()
            exporter = lcg.HtmlExporter()
            context = exporter.context(node, 'en')
            return context.localize(node.content().export(context))
        page = html('d\xe1te')
        assert 'Results for \u201cd\xe1te\u201d: 1' in page
        assert '<h2><a href="help:spec/Orders#field-date">Date</a></h2>' in page, page
        assert '<a href="help:spec/Invoices#field-date">Invoices</a>' in page
        assert 'Nothing found for \u201c&lt;x&gt;\u201d' in html('<x>')
        generator._search_index = False
        assert not generator.search_available()
        assert 'not available' in html('date')


def test_diff_html():
    import pytis.help.review

    def item(source, kind, identifier, text, title=None, column_label=None):
        return dict(source=source, kind=kind, id=identifier, title=title or identifier,
                    column_label=column_label, text=text)
    old = [
        item('a.Base', 'field', 'x', 'The old <text>.'),
        item('a.Derived', 'field', 'x', 'The old <text>.'),
        item('a.Base', 'field', 'y', 'Unchanged.'),
        item('a.Base', 'field', 'w', 'Unchanged.', title='Old label', column_label='Old'),
        item('a.Base', 'action', 'gone', 'Removed.'),
        item('a.Base', 'field', 'z', ''),
        item('a.Base', 'checks', None, 'Old check.', title=None),
    ]
    new = [
        item('a.Base', 'field', 'x', 'The new <text>.'),
        item('a.Derived', 'field', 'x', 'The new <text>.'),
        item('a.Base', 'field', 'y', 'Unchanged.'),
        item('a.Base', 'field', 'w', 'Unchanged.', title='New label', column_label='New'),
        item('a.Base', 'field', 'z', 'Added.'),
        item('help/topic.txt', 'topic', None, 'New topic.'),
        item('a.Base', 'checks', None, 'New check.', title=None),
    ]
    html = pytis.help.review.diff_html(old, new, lang='en')
    rows = html.split('<tbody>')[1].split('</tbody>')[0].strip().split('\n')
    assert rows == [
        '<tr class="changed"><td class="source"><div class="title">x</div>'
        '<div class="reference">a.Base.x<br>a.Derived.x</div></td>'
        '<td class="text old">The <del>old</del> &lt;text&gt;.</td>'
        '<td class="text new">The <ins>new</ins> &lt;text&gt;.</td></tr>',
        # Only the labels changed.
        '<tr class="changed"><td class="source"><div class="title">'
        '<del>Old</del><ins>New</ins> label<br>'
        '<span class="column-label">Column: <del>Old</del><ins>New</ins></span></div>'
        '<div class="reference">a.Base.w</div></td>'
        '<td class="text old">Unchanged.</td><td class="text new">Unchanged.</td></tr>',
        '<tr class="added"><td class="source"><div class="title">z</div>'
        '<div class="reference">a.Base.z</div></td>'
        '<td class="text old"></td><td class="text new"><ins>Added.</ins></td></tr>',
        '<tr class="added"><td class="source"><div class="title"></div>'
        '<div class="reference">help/topic.txt</div></td>'
        '<td class="text old"></td><td class="text new"><ins>New topic.</ins></td></tr>',
        '<tr class="changed"><td class="source"><div class="title">Record checks</div>'
        '<div class="reference">a.Base</div></td>'
        '<td class="text old"><del>Old</del> check.</td>'
        '<td class="text new"><ins>New</ins> check.</td></tr>',
        '<tr class="removed"><td class="source"><div class="title"><del>gone</del></div>'
        '<div class="reference">a.Base.actions.gone</div></td>'
        '<td class="text old"><del>Removed.</del></td><td class="text new"></td></tr>',
    ]
