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
