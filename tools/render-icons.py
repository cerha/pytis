#!/usr/bin/env python3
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

"""Render the PNG icons from their SVG sources.

The SVG sources of icons live in 'icons/src', the rendered PNG files in
'icons', both in the same subdirectories by size (the sources in 'icons/src'
are drawn for 16x16 pixels, those in 'icons/src/22x22' for 22x22 pixels and
so on).  Each source is rendered into a PNG file of its size and a double
resolution variant with '@2x' appended to its name (see 'get_icon()' in
'pytis/form/screen.py').

Only some icons have SVG sources, the PNG files of the others are the sources
themselves.  The rendered PNG files are committed together with the changed
sources, so that running Pytis doesn't depend on this tool.

Usage: tools/render-icons.py [name ...]

Without arguments, all the sources are rendered.  Otherwise only the icons of
given names (without extension, in all the sizes).  Requires 'rsvg-convert'
(librsvg).

"""

import os
import subprocess
import sys

ICONS = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), 'icons')
SRC = os.path.join(ICONS, 'src')


def main(names):
    for directory, dirs, files in os.walk(SRC):
        target = os.path.join(ICONS, os.path.relpath(directory, SRC))
        for filename in sorted(files):
            name, ext = os.path.splitext(filename)
            if ext != '.svg' or names and name not in names:
                continue
            for zoom, suffix in ((1, ''), (2, '@2x')):
                output = os.path.join(target, name + suffix + '.png')
                subprocess.check_call(('rsvg-convert', '--zoom', str(zoom), '--output', output,
                                       os.path.join(directory, filename)))
                print(os.path.relpath(output, os.path.dirname(ICONS)))


if __name__ == '__main__':
    main(sys.argv[1:])
