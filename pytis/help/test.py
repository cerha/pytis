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

import pytest

lcg = pytest.importorskip('lcg')
help = pytest.importorskip('pytis.help.help')


@pytest.mark.parametrize(('uri', 'filename'), (
    ('help:application', 'index.md'),
    ('help:application/menu', 'index.md'),
    ('help:pytis', 'pytis/index.md'),
    ('help:pytis/filtering', 'pytis/filtering.md'),
    ('help:spec/cb.Countries', 'spec/cb.Countries.md'),
    ('help:spec/cb.Countries#fields', 'spec/cb.Countries.md'),
))
def test_markdown_filename(uri, filename):
    assert help.MarkdownExporter.filename(uri) == filename


def test_markdown_links():
    node = lcg.ContentNode('help:spec/misc.Customers', title='Customers', content=lcg.p(
        lcg.link('help:spec/cb.Countries', 'Countries'), ' ',
        lcg.link('help:pytis/filtering#x', 'filtering'), ' ',
        lcg.link('help:application', 'index'), ' ',
        lcg.link('http://www.example.com', 'web'),
    ))
    exporter = help.MarkdownExporter()
    assert exporter.export(exporter.context(node, None)) == (
        '# Customers\n\n'
        '[Countries](cb.Countries.md) [filtering](../pytis/filtering.md#x) '
        '[index](../index.md) [web](http://www.example.com)\n'
    )


def test_markdown_images(tmp_path):
    (tmp_path / 'filter-dialog.png').write_bytes(b'')
    provider = lcg.ResourceProvider(dirs=[str(tmp_path)])
    node = lcg.ContentNode('help:pytis/filtering', title='Filtering', resource_provider=provider,
                           content=lcg.p(lcg.InlineImage('filter-dialog.png', title='Dialog')))
    exporter = help.MarkdownExporter()
    assert exporter.export(exporter.context(node, None)) == (
        '# Filtering\n\n'
        '![Dialog](../img/filter-dialog.png)\n'
    )


def test_guide_section_anchors():
    # Section anchors equal to the ids of the parts of the help page (such as
    # 'menu') break its layout and the links to the section.
    import io
    import os
    import re
    srcdir = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
        os.path.abspath(__file__)))), 'help', 'src')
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
