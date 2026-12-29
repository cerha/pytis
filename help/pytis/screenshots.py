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

"""Screenshots of the Pytis user guide taken in the Pytis Demo application.

Regenerate them on Linux in a virtual X server by:

    xvfb-run -a -s '-screen 0 1600x1200x24' \
        python -m pytis.run --config=config.py --help-dir=help/pytis --screenshots=all

with the light GTK theme (GTK_THEME=Adwaita:light).

See `pytis.help.screenshots` for the description of the recipes.

"""

import wx

import pytis.data as pd
import pytis.form
from pytis.api import app
from pytis.presentation import Command
from pytis.help.screenshots import screenshot, WIDTH

EUROPE = pd.EQ('continent', pd.sval('EU'))


@screenshot('main-window.png', size=(WIDTH, 700))
def main_window(camera):
    """Main application window with the invoices and the items of the current invoice.

    The customers are open in another tab to show the tabs of the main forms.

    """
    app.run_form('misc.Customers', multi=False)
    camera.wait(1)
    app.run_form('misc.Invoices', binding='items', select_row={'number': pd.sval('2026-003')})
    camera.wait(1)
    # The height of the side form is otherwise taken from the saved form settings.
    splitter = [w for w in camera.form().GetChildren() if isinstance(w, wx.SplitterWindow)][0]
    splitter.SetSashPosition(splitter.GetSize().height * 55 // 100)
    camera.wait(1)
    camera.capture()


@screenshot('browse-form.png')
def browse_form(camera):
    """Browse form sorted by two columns and filtered."""
    app.run_form('cb.Countries', multi=False, filter=EUROPE,
                 sorting=(('continent', pd.ASCENDENT), ('name', pd.ASCENDENT)))
    camera.wait(1)
    camera.capture(camera.form())


@screenshot('filter-dialog.png')
def filter_dialog(camera):
    """Filter dialog with two conditions joined by AND."""
    app.run_form('cb.Countries', multi=False,
                 filter=pd.AND(EUROPE, pd.WM('name', pd.WMValue(pd.String(), '*ia'))))
    camera.wait(1)
    # The width of the dialog is given by its content (it can't be narrowed).
    camera.dialog(Command(pytis.form.LookupForm.select_filter).invoke)


@screenshot('sorting-dialog.png')
def sorting_dialog(camera):
    """Sorting dialog with primary and secondary sorting."""
    app.run_form('cb.Countries', multi=False,
                 sorting=(('continent', pd.ASCENDENT), ('name', pd.DESCENDANT)))
    camera.wait(1)
    camera.dialog(Command(pytis.form.LookupForm.sort).invoke)


@screenshot('edit-form.png')
def edit_form(camera):
    """Edit form of a record."""
    app.run_form('cb.Countries', multi=False, select_row=pd.sval('CZ'))
    camera.wait(1)
    camera.dialog(Command(pytis.form.RecordForm.edit_record).invoke)


@screenshot('incremental-search.png')
def incremental_search(camera):
    """Browse form with the incremental search panel."""
    app.run_form('cb.Countries', multi=False)
    camera.wait(1)
    camera.command(Command(pytis.form.ListForm.incremental_search, prefill='CZ'), wait=1)
    camera.capture(camera.form())
