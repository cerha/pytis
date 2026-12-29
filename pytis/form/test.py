#!/usr/bin/env python
# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2001-2005 OUI Technology Ltd.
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
from __future__ import division
from builtins import range

import copy
import functools
import io
import json
import os
import pytest
import sys
import tempfile
import threading
import time

import rpyc
from rpyc.utils.server import ThreadedServer

import pytis.api
import pytis.form as pf
import pytis.form.grid as grid
import pytis.presentation as pp
import pytis.data as pd
import pytis.data.gensqlalchemy as sql
import pytis.remote
import pytis.util
import pytis

from pytis.api import app
from pytis.data.test import DBTest, connector, dbconnection, execute
from pytis.remote.remote import RPCInfo
from pytis.remote.test_integration import MockClientUIBackend, _TestRPyCService, _find_free_port

connection_data = {'database': 'test'}
"""Tests of pytis.form.

Run in local mode:

  pytest pytis/form/test.py -v --disable-warnings

or in remote mode through a Pytis2Go terminal.

TestDataTable (grid) and TestAppDB run headlessly (DB only, no display).
TestAppFileIO and TestAppWriteSelectedFile test file I/O through both local
and RPyC (mocked) paths without a display.
Tests requiring a live wx application live in pytis/demo/test_app.py and
are invoked via 'python -m pytis.run --run-tests'.

"""


class TestListFormSelection:

    @pytest.fixture
    def selection(self):
        from pytis.form.list import ListForm
        try:
            import unittest.mock as mock
        except ImportError:
            import mock
        block = mock.Mock(GetTopRow=mock.Mock(return_value=0),
                          GetBottomRow=mock.Mock(return_value=2))
        grid = mock.Mock(GetSelectedRowBlocks=mock.Mock(return_value=[block]))
        data = mock.Mock(selection_id=42)
        table = mock.Mock(record=lambda n: n)
        return ListForm.Selection(form=None, data=data, grid=grid, table=table)

    def test_len(self, selection):
        assert len(selection) == 3

    def test_iterates_all_rows(self, selection):
        assert list(selection) == [0, 1, 2]

    def test_processed_increments(self, selection):
        assert selection.processed == 0
        for n, row in enumerate(selection, 1):
            assert selection.processed == n

    def test_processed_resets_on_new_iteration(self, selection):
        list(selection)
        assert selection.processed == 3
        list(selection)
        assert selection.processed == 3

    def test_not_invalidated_on_normal_iteration(self, selection):
        list(selection)
        assert not selection.invalidated

    def test_invalidated_on_cursor_change(self, selection, monkeypatch):
        # Simulate cursor ID changing mid-iteration (e.g. DB reconnect).
        it = iter(selection)
        next(it)
        selection._data.selection_id = 99  # cursor changed
        next(it)  # continues despite cursor change (interruption temporarily disabled)
        assert selection.invalidated
        assert selection.processed == 2

    def test_copy_does_not_exhaust_original(self, selection):
        # Regression: copy.copy() shared the iterator so the pre-scan consumed it.
        for row in copy.copy(selection):
            break  # pre-scan, exits early
        assert list(selection) == [0, 1, 2]

    def test_each_for_loop_starts_fresh(self, selection):
        assert list(selection) == [0, 1, 2]
        assert list(selection) == [0, 1, 2]

    @pytest.fixture
    def empty_selection(self):
        # Nothing is selected in the grid, so 'fallback_to_current_row' applies.
        # GridTable.data_position() deliberately returns another row than the
        # grid cursor -- it holds the row of the last GridTable.record() call,
        # which may be the row under the mouse pointer or the last painted row.
        from pytis.form.list import ListForm
        try:
            import unittest.mock as mock
        except ImportError:
            import mock

        def make(cursor_row):
            grid = mock.Mock(GetSelectedRowBlocks=mock.Mock(return_value=[]),
                             GetGridCursorRow=mock.Mock(return_value=cursor_row))
            table = mock.Mock(record=lambda n: n,
                              data_position=mock.Mock(return_value=17))
            return ListForm.Selection(form=None, data=mock.Mock(selection_id=42),
                                      grid=grid, table=table, fallback_to_current_row=True)
        return make

    def test_fallback_uses_the_grid_cursor(self, empty_selection):
        # Regression: the row was taken from GridTable.data_position(), so the
        # action was invoked on a different row than the one highlighted.
        selection = empty_selection(5)
        assert len(selection) == 1
        assert list(selection) == [5]

    def test_fallback_without_grid_cursor(self, empty_selection):
        selection = empty_selection(-1)
        assert len(selection) == 0
        assert list(selection) == []


class TestListFormCurrentRow:
    """Tests of the places where the row the user works with is determined.

    The methods are called unbound with a mock instance, so that no wx
    application nor database is needed.  The mock table deliberately reports a
    different data position than the grid cursor, which is the situation
    arising whenever a tooltip was displayed for another row than the selected
    one.

    """

    @pytest.fixture
    def mock(self):
        try:
            import unittest.mock as mock
        except ImportError:
            import mock  # TODO NOPY2: remove
        return mock

    @pytest.fixture
    def method(self):
        from pytis.form.list import ListForm

        def get(name):
            # TODO NOPY2: Return getattr(ListForm, name) directly.  Python 2
            # unbound methods refuse anything but a ListForm instance as
            # 'self', so the underlying function must be used there.
            method = getattr(ListForm, name)
            return getattr(method, '__func__', method)
        return get

    @pytest.fixture
    def form(self, mock):
        from pytis.form.list import ListForm

        def make(cursor_row, selection=False, global_menu=()):
            return mock.Mock(
                _grid=mock.Mock(IsSelection=mock.Mock(return_value=selection),
                                GetGridCursorRow=mock.Mock(return_value=cursor_row)),
                _table=mock.Mock(data_position=mock.Mock(return_value=17)),
                _global_context_menu=mock.Mock(return_value=global_menu),
                CALL_SELECTION=ListForm.CALL_SELECTION,
            )
        return make

    def test_context_menu_enabled_on_grid_cursor(self, form, method):
        assert method('_can_context_menu')(form(5))

    def test_context_menu_disabled_without_grid_cursor(self, form, method):
        # Regression: enabled through the data pointer even with no cursor.
        assert not method('_can_context_menu')(form(-1))

    def test_context_menu_enabled_on_selection(self, form, method):
        assert method('_can_context_menu')(form(-1, selection=True))

    def test_context_menu_enabled_with_global_actions(self, form, method):
        assert method('_can_context_menu')(form(-1, global_menu=('ITEM',)))

    def test_incremental_search_reports_the_current_row(self, form, method):
        # Regression: the record was fetched for the data pointer position.
        from pytis.form.list import ListForm
        f = form(5)
        f.current_row.return_value = 'RECORD'
        method('_exit_incremental_search')(f, rollback=False)
        f._run_callback.assert_called_once_with(ListForm.CALL_SELECTION, 'RECORD')
        assert not f._table.record.called

    def test_incremental_search_without_current_row(self, form, method):
        f = form(-1)
        f.current_row.return_value = None
        method('_exit_incremental_search')(f, rollback=False)
        assert not f._run_callback.called


class TestEditFormDynamicText:
    """Tests of dynamic texts (`pytis.presentation.Text` with a computer) in edit forms.

    The methods are called unbound with a mock instance and fake widgets, so
    that no wx application is needed.

    """

    class Widget(object):

        def __init__(self, panel):
            self.Parent = panel
            self.label = ''
            self.shown = True

        def GetLabel(self):
            return self.label

        def SetLabel(self, label):
            self.label = label

        def Show(self, show):
            self.shown = show

    @pytest.fixture
    def mock(self):
        try:
            import unittest.mock as mock
        except ImportError:
            import mock  # TODO NOPY2: remove
        return mock

    @pytest.fixture
    def form(self, mock):
        fields = (pp.Field('id', type=pd.Integer()), pp.Field('a', type=pd.String()))
        data = pd.Data([pd.ColumnSpec(f.id(), f.type()) for f in fields],
                       pd.ColumnSpec('id', pd.Integer()))
        return mock.Mock(_row=pp.PresentedRow(fields, data, None, new=True, prefill={'a': 'x'}))

    def _update(self, form, text, widgets, initial=False):
        # TODO NOPY2: Use EditForm._update_dynamic_text directly (see TestListFormCurrentRow).
        method = pf.EditForm._update_dynamic_text
        getattr(method, '__func__', method)(form, text, widgets, initial=initial)

    def test_update(self, form, mock):
        text = pp.Text(lambda row, a: a and 'A: ' + a)
        form._row.register_computed(text, text.text())
        panel = mock.Mock()
        widgets = [self.Widget(panel), self.Widget(panel)]
        self._update(form, text, widgets, initial=True)
        assert (widgets[0].label, widgets[0].shown, widgets[1].shown) == ('A: x', True, True)
        assert not panel.Layout.called
        form._row['a'] = pd.sval('y')
        self._update(form, text, widgets)
        assert widgets[0].label == 'A: y'
        panel.Layout.assert_called_once_with()
        panel.FitInside.assert_called_once_with()
        # Unchanged text doesn't update the layout.
        panel.reset_mock()
        self._update(form, text, widgets)
        assert not panel.Layout.called
        # Empty text is hidden including its label in the aligned pack.
        form._row['a'] = pd.sval(None)
        self._update(form, text, widgets)
        assert (widgets[0].label, widgets[0].shown, widgets[1].shown) == ('', False, False)
        panel.Layout.assert_called_once_with()


class TestStructuredTextField:

    @pytest.mark.parametrize('storage', (None, object()))
    def test_toolbar_commands(self, storage):
        import pytis.form.inputfield as inputfield
        field = inputfield.StructuredTextField.__new__(inputfield.StructuredTextField)
        field._storage = storage
        titles = [c.title() for group in field._toolbar_commands() for c in group]
        assert all(title in titles for title in ('Hypertext link', 'Itemized list',
                                                 'Numbered list', 'Preformatted text',
                                                 'Line break'))
        assert ('Image' in titles) == (storage is not None)
        assert ('Attachment' in titles) == (storage is not None)


def test_wx_key():
    import wx
    import pytis.form.screen as screen
    event = wx.KeyEvent(wx.wxEVT_CHAR)
    event.SetKeyCode(7)
    event.SetControlDown(True)
    key = screen.WxKey()
    assert key.is_event_of_key(event, 'Ctrl-g')
    assert not key.is_event_of_key(event, 'Ctrl-h')
    assert not key.is_event_of_key(event, 'g')


class TestBrowser:

    def test_local_anchor(self):
        import pytis.form.screen as screen

        class WebView:
            def GetCurrentURL(self):
                return 'help:spec/misc.Invoices'

        browser = screen.Browser.__new__(screen.Browser)
        browser._webview = WebView()
        assert browser._local_anchor('#field-a') == 'field-a'
        assert browser._local_anchor('help:spec/misc.Invoices#field-a') == 'field-a'
        assert browser._local_anchor('help:spec/misc.Invoices%23field-a') == 'field-a'
        assert browser._local_anchor('help:spec/misc.Invoices') is None
        assert browser._local_anchor('help:spec/misc.InvoiceItems#field-a') is None

    @pytest.mark.parametrize('escape', (False, True))
    @pytest.mark.parametrize('timeout', (0, 60))
    def test_load_uri_with_anchor(self, monkeypatch, escape, timeout):
        # The page of a 'help:' URI with an anchor must be really displayed and
        # further navigation to its anchors must only scroll it.  The browser
        # may escape the '#' and report the new document late.
        import pytis.form.screen as screen

        class Event:
            def __init__(self, uri):
                self._uri = uri
                self.vetoed = False

            def GetURL(self):
                return self._uri

            def Veto(self):
                self.vetoed = True

            def Skip(self):
                pass

        class WebView:
            uri = ''
            scripts = []

            def GetCurrentURL(self):
                return self.uri

            def LoadURL(self, uri):
                self.uri = uri.replace('#', '%23') if escape else uri

            def SetPage(self, html, base_uri):
                self.LoadURL(base_uri)

            def RunScript(self, script):
                self.scripts.append(script)

        class ResourceServer:
            def load_resources(self, provider):
                pass

        def navigate(uri):
            event = Event(uri)
            browser._on_navigating(event)
            return not event.vetoed

        def help_handler(uri, path):
            pages.append(uri)
            browser.load_html('<html></html>', base_uri=uri)

        pages = []
        monkeypatch.setattr(screen.wx, 'CallAfter', lambda function, *args: function(*args))
        browser = screen.Browser.__new__(screen.Browser)
        browser._webview = webview = WebView()
        browser._resource_server = ResourceServer()
        browser._custom_scheme_handlers = {'help': help_handler}
        for anchor in ('field-a', 'field-b'):
            # The second URI is loaded with the same page already displayed.
            uri = 'help:spec/misc.Invoices#' + anchor
            browser._navigation_timeout = 0
            browser.load_uri(uri)
            assert not navigate(webview.uri)
            assert pages.pop() == uri
            browser._navigation_timeout = time.time() + timeout - 1
            assert navigate(webview.uri)
            assert not pages and not webview.scripts
        assert not navigate(webview.uri.replace('field-b', 'field-c'))
        assert not pages and 'field-c' in webview.scripts.pop()

    def test_history(self, monkeypatch):
        import pytis.form.screen as screen

        class Event:
            def __init__(self, uri):
                self._uri = uri

            def GetURL(self):
                return self._uri

        def load_uri(self, uri):
            loaded.append(uri)
            if uri.startswith('help:'):
                self._help_handler(uri, uri[5:])
            else:
                self._on_navigated(Event(uri))

        loaded = []
        monkeypatch.setattr(screen.Browser, 'load_uri', load_uri)
        monkeypatch.setattr(screen.Browser, 'load_content',
                            lambda self, content, base_uri, **kwargs:
                            self._on_navigated(Event(base_uri.replace('#', '%23'))))
        monkeypatch.setattr(screen.Browser, '_run_callback', lambda self, *args: None)
        monkeypatch.setattr('pytis.help.help_page', lambda uri: uri)
        browser = screen.Browser.__new__(screen.Browser)
        browser._custom_scheme_handlers = {'help': None}
        browser._history, browser._history_position = [], -1

        def state():
            return browser._can_go_back(), browser._can_go_forward()
        browser._on_navigated(Event('about:blank'))
        assert state() == (False, False)
        a, b, c = 'help:a', 'help:b#x', 'http://localhost/c'
        for uri in (a, b, b, c):  # The page 'b' is reloaded.
            browser.load_uri(uri)
        assert state() == (True, False)
        del loaded[:]
        browser.go_back()
        browser.go_back()
        assert loaded == [b, a]
        assert state() == (False, True)
        browser.go_forward()
        assert loaded.pop() == b
        assert state() == (True, True)
        # Another page replaces the pages which follow in the history.
        browser.load_uri('help:d')
        assert state() == (True, False)
        browser.go_back()
        assert loaded.pop() == b

    def test_text_browser_help_link(self, monkeypatch):
        # Links to help within a dialog open the help browser and the content
        # of the dialog stays displayed.
        import pytis.form.screen as screen

        class Event:
            vetoed = False

            def GetURL(self):
                return 'help:spec/misc.Invoices#field-a'

            def Veto(self):
                self.vetoed = True

        class WebView:
            def GetCurrentURL(self):
                return 'about:blank'

        class App:
            def help(self, uri):
                opened.append(uri)

        opened = []
        monkeypatch.setattr(pf, 'app', App())
        monkeypatch.setattr(screen.wx, 'CallAfter', lambda function, *args: function(*args))
        browser = screen.TextBrowser.__new__(screen.TextBrowser)
        browser._webview = WebView()
        browser._loading = False
        browser._requested_uri = browser._document_uri = None
        browser._navigation_timeout = 0
        browser._custom_scheme_handlers = {'help': browser._help_handler}
        event = Event()
        browser._on_navigating(event)
        assert event.vetoed
        assert opened == ['help:spec/misc.Invoices#field-a']

    @pytest.fixture
    def help_browser(self, monkeypatch):
        """Browser with an editable location field recording the loaded pages."""
        import pytis.form.screen as screen

        class LocationBar:
            def SetFocus(self):
                browser.focused.append('location')

            def SelectAll(self):
                browser.focused.append('all')

        class WebView:
            def SetFocus(self):
                browser.focused.append('page')

        class App:
            def run_dialog(self, dialog):
                browser.errors.append(dialog._message)

        monkeypatch.setattr(pf, 'app', App())
        monkeypatch.setattr(screen.Browser, 'GetTopLevelParent', lambda self: None)
        monkeypatch.setattr(screen.Browser, 'load_content',
                            lambda self, content, base_uri, **kwargs:
                            self.pages.append((content, base_uri)))
        monkeypatch.setattr('pytis.help.help_page', lambda uri: uri)
        browser = screen.Browser.__new__(screen.Browser)
        browser._webview = WebView()
        browser._history, browser._history_position = [], -1
        browser._requested_uri = None
        browser._editable_location = True
        browser._location_bar = LocationBar()
        browser.pages, browser.errors, browser.focused = [], [], []
        return browser

    @pytest.mark.parametrize('text, uri', (
        ('help:topic/bankovni-vypisy', 'help:topic/bankovni-vypisy'),
        (' \t\nhelp:pytis \r\n', 'help:pytis'),
        ('help:topic/x#anchor', 'help:topic/x#anchor'),
        # As escaped by the web view on macOS.
        ('help:topic/x%23anchor', 'help:topic/x#anchor'),
        ('help:search?q=a%20b', 'help:search?q=a%20b'),
        # Escaped the same way as by the web view.
        (u'help:v\xfdpis x#\xfa', 'help:v%C3%BDpis%20x#%C3%BA'),
        ('help:100%#a#b', 'help:100%25#a%23b'),
    ))
    def test_enter_uri(self, help_browser, text, uri):
        help_browser.enter_uri(text)
        assert help_browser.pages == [(uri, uri)]
        assert help_browser._history == [uri]
        assert help_browser.focused == ['page']
        assert not help_browser.errors
        # The entered address must not be trusted as an argument of 'load_uri()'.
        assert help_browser._requested_uri is None

    @pytest.mark.parametrize('text', (
        '', 'topic/x', 'call:os.getcwd', 'form:misc.Invoices', ' call:help:x',
        'call:os.getcwd\nhelp:x', 'http://localhost/help:x', 'file:///etc/passwd',
        "javascript:alert('help:')",
    ))
    def test_enter_uri_refused(self, monkeypatch, help_browser, text):
        def load_uri(self, uri):
            raise AssertionError(uri)

        monkeypatch.setattr(type(help_browser), 'load_uri', load_uri)
        help_browser.enter_uri(text)
        assert not help_browser.pages and not help_browser._history
        assert len(help_browser.errors) == 1 and 'help:' in help_browser.errors[0]
        # The user may correct the address.
        assert help_browser.focused == ['location']

    def test_focus_location(self, help_browser):
        assert help_browser._can_focus_location() and help_browser._can_enter_uri()
        help_browser.focus_location()
        assert help_browser.focused == ['location', 'all']
        # Not available in other browsers.
        help_browser._location_bar = None
        help_browser._editable_location = False
        assert not help_browser._can_focus_location() and not help_browser._can_enter_uri()

    def test_displayed_uri(self, monkeypatch):
        # The displayed address may be copied, even when the '#' was escaped.
        import pytis.form.screen as screen

        class Event:
            def GetURL(self):
                return 'help:topic/x%23anchor'

        uris = []
        monkeypatch.setattr(screen.Browser, '_run_callback',
                            lambda self, kind, uri: uris.append((kind, uri)))
        browser = screen.Browser.__new__(screen.Browser)
        browser._custom_scheme_handlers = {'help': None}
        browser._on_navigated(Event())
        assert uris == [(browser.CALL_URI_CHANGED, 'help:topic/x#anchor')]

    def test_scroll_to_anchor(self):
        import pytis.form.screen as screen

        class WebView:
            def RunScript(self, script):
                scripts.append(script)

        scripts = []
        browser = screen.Browser.__new__(screen.Browser)
        browser._webview = WebView()
        # The anchor must not break out of the JavaScript string.
        browser._scroll_to_anchor("a');alert(\"x\")//")
        assert 'getElementById("a\');alert(\\"x\\")//")' in scripts.pop()
        browser._scroll_to_anchor('a%20b')
        assert 'getElementById("a b")' in scripts.pop()

    def test_help_uri_query(self, monkeypatch):
        # The query must not get mixed up with the arguments of the handler.
        import pytis.form.screen as screen

        class Event:
            def GetURL(self):
                return uri

            def Veto(self):
                pass

        class WebView:
            def GetCurrentURL(self):
                return 'help:pytis'

        uri = 'help:x?path=1&uri=2'
        pages = []
        browser = screen.Browser.__new__(screen.Browser)
        browser._webview = WebView()
        browser._loading = True
        browser._requested_uri = uri
        browser._document_uri = None
        browser._navigation_timeout = 0
        browser._custom_scheme_handlers = {'help': lambda uri, path, **kwargs: pages.append(uri)}
        browser._on_navigating(Event())
        assert pages == [uri]

    @pytest.mark.parametrize('result, expected', (
        ((True, '3/12'), (3, 12)),
        ('0/0', (0, 0)),
        ((False, ''), (0, 0)),
        (None, (0, 0)),
    ))
    def test_find_text(self, result, expected):
        import pytis.form.screen as screen

        class WebView:
            def RunScript(self, script):
                scripts.append(script)
                return result

        scripts = []
        browser = screen.Browser.__new__(screen.Browser)
        browser._webview = WebView()
        # The text must not break out of the JavaScript string.
        assert browser.find_text(u"'\u010d\"\\", 1) == expected
        assert '.find("\'\\u010d\\"\\\\", 1)' in scripts[0]

    @pytest.mark.parametrize('message, command', (
        ('find', ('find', {})),
        ('next', ('find_next', {})),
        ('previous', ('find_next', {'back': True})),
        # Not available when the panel is not displayed.
        ('close', None),
        ('location', ('focus_location', {})),
        ('go_back', None),
    ))
    def test_script_message(self, monkeypatch, message, command):
        import pytis.form.screen as screen

        class Event:
            def GetString(self):
                return message

        invoked = []
        monkeypatch.setattr(screen.wx, 'CallAfter', lambda function, *args: function(*args))
        monkeypatch.setattr(screen.Browser, 'invoke_command',
                            lambda self, c: invoked.append((c.method.__name__, c.args)))
        # An uninitialized wx object is false, unlike a real browser.
        cls = type('Browser', (screen.Browser,), {'__bool__': lambda self: True,
                                                  '__nonzero__': lambda self: True})
        browser = cls.__new__(cls)
        browser._searchable = True
        browser._find_panel = None
        browser._location_bar = True
        browser._on_script_message(Event())
        assert invoked == ([command] if command else [])
        # Pages of other browsers (such as web forms) can't invoke anything.
        browser._searchable = False
        browser._location_bar = None
        browser._on_script_message(Event())
        assert len(invoked) == (1 if command else 0)

    @pytest.mark.parametrize('message, copied', (
        ('help:topic/x#sec-a', True),
        ('help:', False),
        ('help:x y', False),
        ('help:x\nrm', False),
        ('help:x\n', False),
        ('http://www.example.com', False),
        ('rm help:x', False),
    ))
    def test_copy_link(self, monkeypatch, message, copied):
        import pytis.form.screen as screen

        class Event:
            def GetString(self):
                return message

        texts = []
        monkeypatch.setattr(screen.wx, 'CallAfter', lambda function, *args: function(*args))
        monkeypatch.setattr(screen, 'copy_to_clipboard', texts.append)
        screen.Browser.__new__(screen.Browser)._on_script_message(Event())
        assert texts == ([message] if copied else [])

    @pytest.mark.parametrize('uri, loaded', (
        ('help:topic/x', True),
        ('http://www.example.com', False),
    ))
    def test_copy_link_script(self, monkeypatch, uri, loaded):
        import pytis.form.screen as screen

        class App:
            def echo(self, message):
                pass

        class Event:
            def GetURL(self):
                return uri

        class WebView:
            def RunScript(self, script):
                scripts.append(script)

        scripts = []
        monkeypatch.setattr(screen, 'app', App())
        monkeypatch.setattr(screen, 'busy_cursor', lambda enable: None)
        browser = screen.Browser.__new__(screen.Browser)
        browser._webview = WebView()
        browser._searchable = False
        browser._on_loaded(Event())
        assert scripts == ([browser._COPY_LINK_SCRIPT] if loaded else [])

    def test_find_panel(self, monkeypatch):
        import pytis.form.screen as screen

        class Ctrl:
            value = 'a'

            def GetValue(self):
                return self.value

            def SetLabel(self, label):
                labels.append(label)

        class Browser:
            running = False

            def find_text(self, text, step):
                assert not self.running
                self.running = True
                calls.append((text, step))
                if text == 'a':
                    # The user types while the web view waits for the result.
                    panel._ctrl.value = 'ab'
                    panel.find()
                self.running = False
                return (2, 5) if text == 'a' else (0, 0)

        calls, labels, beeps, deferred = [], [], [], []
        monkeypatch.setattr(screen, 'beep', lambda: beeps.append(True))
        monkeypatch.setattr(screen.wx, 'CallAfter', deferred.append)
        monkeypatch.setattr(screen.FindPanel, '__bool__', lambda self: True)
        monkeypatch.setattr(screen.FindPanel, '__nonzero__', lambda self: True, raising=False)
        monkeypatch.setattr(screen.FindPanel, 'Layout', lambda self: None)
        panel = screen.FindPanel.__new__(screen.FindPanel)
        panel._pending = []
        panel._browser = Browser()
        panel._ctrl = panel._status = Ctrl()
        panel.find(1)
        # The search must wait until the current event is processed.
        assert not calls
        deferred.pop()()
        assert not deferred
        assert calls == [('a', 1), ('ab', 0)]
        assert labels == ['2 of 5', 'Not found'] and not beeps
        panel.find(1)
        deferred.pop()()
        assert labels[-1] == 'Not found' and beeps

    @pytest.mark.interactive
    @pytest.mark.parametrize('search', (False, True))
    def test_toolbar_layout(self, monkeypatch, search):
        import wx
        import pytis.form.screen as screen
        # The buttons and the keys of a searchable browser need the application.
        monkeypatch.setattr(screen, 'wx_toolbar',
                            lambda parent, items: wx.Panel(parent, size=(190, 40)))
        wx_app = wx.App()
        frame = wx.Frame(None)
        browser = screen.Browser(frame, search_uri=(lambda text: 'help:x') if search else None)
        toolbar = browser.toolbar(frame)

        def controls(width):
            toolbar.SetSize((width, 40))
            toolbar.Layout()
            return dict((cls, child.GetRect()) for child in toolbar.GetChildren()
                        for cls in (screen.LocationBar, screen.SearchBar)
                        if isinstance(child, cls))
        narrow, wide = controls(800), controls(1200)
        location = screen.LocationBar
        assert wide[location].width == narrow[location].width + 400
        assert (screen.SearchBar in wide) == search
        # The last control is aligned to the right edge.
        assert 1190 < max(rect.right for rect in wide.values()) < 1200
        if search:
            assert wide[location].right < wide[screen.SearchBar].left
        frame.Destroy()
        del wx_app

    @pytest.mark.interactive
    @pytest.mark.parametrize('editable', (False, True))
    def test_editable_location(self, monkeypatch, editable):
        import wx
        import pytis.form.screen as screen

        class App:
            keymap = screen.Keymap()

        monkeypatch.setattr(pf, 'app', App())
        monkeypatch.setattr(screen, 'wx_toolbar', lambda parent, items: wx.Panel(parent))
        wx_app = wx.App()
        frame = wx.Frame(None)
        browser = screen.Browser(frame, editable_location=editable)
        location, = [child for child in browser.toolbar(frame).GetChildren()
                     if isinstance(child, screen.LocationBar)]
        assert location.IsEditable() == editable
        assert browser._can_focus_location() == editable
        frame.Destroy()
        del wx_app

    @pytest.mark.interactive
    def test_find_script(self):
        # Search in a real web view.
        import wx
        import wx.html2

        def run(script):
            result = webview.RunScript(script)
            return result[1] if isinstance(result, tuple) else result

        def find(text, step=0):
            return run('pytis_find.find(%s, %d)' % (json.dumps(text), step))

        def on_loaded(event):
            if event.GetURL() != 'about:blank':  # The initial empty document.
                # Python crashes on exit when run right from the event (macOS).
                wx.CallLater(100, check)

        def check():
            try:
                run(script)
                results.extend((
                    find(u'castka'), find(u'castka', 1), run('String(getSelection())'),
                    find(u'castka', 1), find(u'\u010c\xc1STKA', -1),
                    # Text of several elements and lines, but not of several blocks.
                    find(u'cena celkem'), find(u'celkem druhy'),
                    find(u"it's"), find(u'menu'), find(u'neviditelny'), find(u' '),
                    # A match in a collapsed part expands it.
                    find(u'skryta'), run('document.querySelector(".collapsed") ? "1" : "0"'),
                    run('pytis_find.close(); document.activeElement.textContent'),
                ))
            finally:
                wx_app.ExitMainLoop()

        filename = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
            os.path.abspath(__file__)))), 'javascript', 'pytis-find.js')
        with io.open(filename, encoding='utf-8') as f:
            script = f.read()
        results = []
        wx_app = wx.App()
        frame = wx.Frame(None)
        webview = wx.html2.WebView.New(frame)
        webview.Bind(wx.html2.EVT_WEBVIEW_LOADED, on_loaded)
        frame.Show()
        webview.SetPage(u"""<html><body>
          <div id="menu">Menu \u010d\xe1stka</div>
          <div id="heading"><h1>\u010c\xe1stka</h1></div>
          <div id="content">
            <div class="table-of-contents">\u010c\xe1stka</div>
            <p><b>Cena</b>
               celkem, it's \u010d\xe1stka</p><p>Druh\xfd</p>
            <p style="display: none">Neviditeln\xfd</p>
            <div class="collapsible-pane-widget collapsed">
              <div class="pane-title"><a role="button" aria-expanded="false" onclick="
                document.querySelector('.collapsed').className = '';
                document.querySelector('.pane-content').style.display = 'block'
                ">Podrobnosti</a></div>
              <div class="pane-content" style="display: none"><p>Skryt\xe1</p></div>
            </div>
          </div></body></html>""", 'help:x')
        timer = wx.CallLater(15000, wx_app.ExitMainLoop)
        wx_app.MainLoop()
        timer.Stop()
        assert results == ['1/2', '2/2', u'\u010d\xe1stka', '1/2', '2/2',
                           '1/1', '0/0', '1/1', '0/0', '0/0', '0/0',
                           '1/1', '0', u'Skryt\xe1']


class TestIndependentFrame:

    class Frame(object):
        def __init__(self, parent):
            self.style = 0

        def GetExtraStyle(self):
            return self.style

        def SetExtraStyle(self, style):
            self.style = style

    def test_own_window_group(self, monkeypatch):
        # Modal windows must not block the frame (see 'wx_independent_frame()').
        import pytis.form.screen as screen

        class Function(object):
            # Allows setting 'argtypes' and 'restype' as for 'ctypes' functions.
            def __init__(self, function):
                self._function = function

            def __call__(self, *args):
                return self._function(*args)

        class Gtk(object):
            gtk_window_group_new = Function(lambda: 'group')
            gtk_window_group_add_window = Function(lambda *args: calls.append(args))
            g_object_unref = Function(lambda group: calls.append(group))

        calls, windows = [], [[1, 2], [1, 3, 2]]
        monkeypatch.setattr(screen.wx, 'Frame', self.Frame)
        monkeypatch.setattr(screen.wx, 'PlatformInfo', ('__WXGTK__', 'gtk3'))
        monkeypatch.setattr(screen.ctypes, 'CDLL', lambda name: Gtk())
        monkeypatch.setattr(screen, '_gtk_toplevel_windows', lambda gtk: windows.pop(0))
        frame = screen.wx_independent_frame()
        # Only the window of the new frame is moved to the new group.
        assert calls == [('group', 3), 'group']
        assert frame.style == 8

    def test_ordinary_frame(self, monkeypatch):
        import pytis.form.screen as screen

        def load(name):
            raise OSError(name)

        monkeypatch.setattr(screen.wx, 'Frame', self.Frame)
        monkeypatch.setattr(screen.ctypes, 'CDLL', load)
        for info in (('__WXMAC__',), ('__WXGTK__', 'gtk3')):
            monkeypatch.setattr(screen.wx, 'PlatformInfo', info)
            assert screen.wx_independent_frame().style == 0


class TestDialogHelp:

    def test_keymap(self):
        import pytis.form.defaults as defaults
        commands = [(c.definer, c.name) for key, c in defaults.DEFAULT_KEYMAP if key == 'F1']
        assert (pf.Dialog, 'Dialog.help') in commands

    def test_help_uris(self):
        # The help pages of dialogs must exist in the Pytis user guide.
        import pytis.form.search as search
        import pytis.form.dialog as dialog
        import pytis.help.help
        srcdir = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
            os.path.abspath(__file__)))), 'help', 'pytis')
        if not os.path.isdir(srcdir):
            pytest.skip("Help sources not available.")
        pages = pytis.help.help.HelpTopics(srcdir).names()
        for module in (dialog, search):
            for cls in vars(module).values():
                if isinstance(cls, type) and issubclass(cls, pf.Dialog):
                    assert cls._HELP_URI.startswith('help:pytis'), cls
                    page = cls._HELP_URI[len('help:pytis/'):]
                    assert not page or page in pages, cls


class TestDialogContent:

    @pytest.mark.parametrize(('source', 'height'), (
        ('Short *text*.', 8),
        ('\n\n'.join(['Paragraph.'] * 5), 16),
        ('  * item\n' * 10, 20),
        ('word ' * 200, 23),
        ('\n\n'.join(['Paragraph.'] * 50), 30),
        # The height is not known from the text.
        ('| a | b |', 30),
    ))
    def test_height(self, source, height):
        import pytis.form.dialog as dialog
        message = dialog.Message(None, None, content=pytis.util.content(source))
        assert message._content_height() == height

    def test_height_of_html(self):
        import lcg
        import pytis.form.dialog as dialog
        html = pytis.util.content('<p>Text</p>', format=pp.TextFormat.HTML)
        for content in (html, lcg.Container((lcg.p('Text'), html))):
            assert dialog.Message(None, None, content=content)._content_height() == 30

    def test_height_of_field_description(self):
        import lcg
        import pytis.form.dialog as dialog
        from pytis.presentation.descriptions import Descriptions
        field = pp.Field('x', style=(pp.StyleRule(pp.Style(bold=True), descr='Important.'),))
        content = lcg.coerce(Descriptions().field(field))
        assert dialog.FieldHelp(None, 'X', content)._content_height() == 9


class TestFieldHelp:

    def test_content_displayed_once(self, monkeypatch):
        import lcg
        import pytis.form.dialog as dialog

        class Widget(object):
            def __init__(self, *args, **kwargs):
                pass

            def __getattr__(self, name):
                return lambda *args, **kwargs: None

        class FieldHelp(dialog.FieldHelp):
            def _buttons(self):
                return ()

        displayed = []
        monkeypatch.setattr(dialog.wx, 'Dialog', Widget)
        monkeypatch.setattr(dialog.wx, 'BoxSizer', Widget)
        monkeypatch.setattr(dialog, 'wx_callback', lambda *args: None)
        monkeypatch.setattr(dialog, 'wx_text_view',
                            lambda parent, content, **kwargs: displayed.append(content))
        content = lcg.p("Description")
        field_help = FieldHelp(None, 'Field', content)
        monkeypatch.setattr(field_help, '_handle_keys', lambda *args: None)
        field_help._create_dialog()
        assert displayed == [content]

    def test_buttons(self):
        import lcg
        import pytis.form.dialog as dialog
        content = lcg.p("Description")
        for uri, values in (('help:spec/misc.Invoices#field-date', ['help', None]),
                            (None, [None])):
            field_help = dialog.FieldHelp(None, 'Date', content, uri=uri)
            assert [b.value for b in field_help._buttons()] == values

    @pytest.mark.parametrize('result', ('help', None))
    def test_open_help(self, monkeypatch, result):
        import lcg
        import pytis.form.dialog as dialog

        class App(object):
            def run_dialog(self, cls, title, content, uri=None):
                assert [r.filename() for r in content.resources()] == ['pytis-help.css']
                # The real method processes the pending events (including
                # timers) and then passes the focus to the current form.
                process_timers()
                events.append('focus')
                return result

            def help(self, uri='help:pytis'):
                # The same condition as in 'Application.help()'.
                assert uri.startswith('help:'), uri
                events.append(uri)

        def process_timers():
            while timers:
                function, args = timers.pop(0)
                function(*args)

        events, timers = [], []
        uri = 'help:spec/misc.Invoices#field-date'
        monkeypatch.setattr(pf, 'app', App())
        monkeypatch.setattr(dialog.wx, 'CallLater',
                            lambda ms, function, *args: timers.append((function, args)))
        dialog.show_field_help('Date', lcg.p("Description"), uri=uri)
        process_timers()
        # The help is opened last, otherwise the form would cover it.
        assert events == ['focus'] + ([uri] if result else [])


class TestDualFormAPI:

    @pytis.api.implements(pytis.api.Form, partial=('name',))
    class Subform(pytis.api.APIImplementation):
        """Minimal stand in for a real form implementing the pytis.api.Form API."""

        def __init__(self, name):
            self._name = name

        @property
        def api_name(self):
            return self._name

    @pytest.fixture
    def dual_form(self):
        def make(main_form, side_form):
            from pytis.form.dualform import DualForm
            # Bypass wx initialization.  The API properties only need the
            # main and side form instance attributes.  The public API provider
            # is returned to access the form as the applications do.
            form = DualForm.__new__(DualForm)
            form._main_form = main_form
            form._side_form = side_form
            return form.provider()
        return make

    def test_main_form(self, dual_form):
        form = dual_form(self.Subform('main'), self.Subform('side'))
        assert isinstance(form.main_form, pytis.api.APIProvider)
        assert form.main_form.name == 'main'

    def test_side_form(self, dual_form):
        form = dual_form(self.Subform('main'), self.Subform('side'))
        assert isinstance(form.side_form, pytis.api.APIProvider)
        assert form.side_form.name == 'side'

    def test_multi_side_form_returns_the_active_subform(self, dual_form):
        from pytis.form.dualform import MultiSideForm
        side_form = MultiSideForm.__new__(MultiSideForm)
        side_form.active_form = lambda: self.Subform('active tab')
        assert dual_form(self.Subform('main'), side_form).side_form.name == 'active tab'

    def test_missing_subforms(self, dual_form):
        form = dual_form(None, None)
        assert form.main_form is None
        assert form.side_form is None


class TestDataTable(DBTest):

    @pytest.fixture
    def table(self, execute):
        try:
            execute('create table grid_test'
                     '(id int, name text, price decimal(10, 2), flag bool)')
            yield 'grid_test'
        finally:
            try:
                execute('drop table grid_test')
            except Exception:
                pass

    @pytest.fixture
    def spec(self):
        class Specification(pp.Specification):
            table = 'grid_test'
            fields = (
                pp.Field('id', type=pd.Integer()),
                pp.Field('name', type=pd.String()),
                pp.Field('price', type=pd.Float(precision=2)),
                pp.Field('flag', type=pd.Boolean()),
            )
        return Specification()

    @pytest.fixture
    def data(self, table, spec, dbconnection):
        return spec.data_spec().create(connection_data=dbconnection)

    def grid_table(self, spec, data, row_style=None, field_style={}, sorting=None, grouping=()):
        fields = [f.clone(pp.Field(f.id(), style=field_style.get(f.id()))) for f in spec.fields]
        row = pp.PresentedRow(fields, data, None)
        count = data.select(sort=sorting or ())  # , async_count=True)
        return grid.DataTable(data, row, row.fields(), count, row_style=row_style,
                              sorting=sorting, grouping=grouping)

    def test_cell_value(self, connector, spec, data):
        self.insert(connector, data, (
            (1, 'Apple', 12.3, False),
            (2, 'Banana', 23.4, True),
            (3, 'Strawberry', 2.34, False),
            (4, 'Orange', None, True),
        ))
        t = self.grid_table(spec, data)
        try:
            assert t.cell_value(0, 0) == '1'
            assert t.cell_value(1, 2) == '23.40'
            assert t.cell_value(3, 2) == ''
            assert t.cell_value(3, 3) == 'T'
            assert t.cell_value(4, 2) is None
            assert t.cell_value(3, 4) is None
        finally:
            data.close()

    def test_cell_style(self, connector, spec, data):
        self.insert(connector, data, (
            (1, 'Apple', 12.3, False),
            (2, 'Banana', 23.4, True),
            (3, 'Strawberry', 2.34, True),
            (4, 'Orange', None, True),
        ))
        t = self.grid_table(
            spec, data,
            row_style=lambda r: pp.Style(background='#ffa') if r['id'].value() % 2 else None,
            field_style={'price': lambda r: pp.Style(bold=True) if r['flag'].value() else None},
        )
        try:
            assert t.cell_style(4, 1) is None
            assert t.cell_style(3, 4) is None
            assert t.cell_style(0, 2) == pp.Style(background='#ffa')
            assert t.cell_style(1, 3) == pp.Style()
            assert t.cell_style(1, 2) == pp.Style(bold=True)
            assert t.cell_style(2, 2) == pp.Style(bold=True, background='#ffa')
        finally:
            data.close()

    def test_grouping(self, connector, spec, data):
        sequence = (
            # Sequence of name, number of rows with flag=False, number of rows with flag=True.
            ('Charles', 44, 21), ('Jerry', 21, 34), ('Joe', 25, 14), ('Mike', 67, 21),
            ('Paul', 16, 8), ('Peter', 6, 56), ('Robert', 24, 36), ('Sam', 4, 81), ('Tom', 64, 32),
        )

        def rows():
            i = 0
            for name, false_count, true_count in sequence:
                for count, flag in ((false_count, False), (true_count, True)):
                    for x in range(count):
                        i += 1
                        # Generate some randomly looking price value.
                        price = (i % 8 + 140 * (i % 6 + count) / (2 + i % 6)) / 100
                        yield (i, name, price, flag)

        self.insert(connector, data, rows())
        t = self.grid_table(spec, data, sorting=(('name', pd.ASCENDENT),
                                                 ('flag', pd.ASCENDENT),
                                                 ('price', pd.ASCENDENT),),
                            grouping=('name', 'flag'))
        try:
            for row in range(0, 200, 16):
                # The flag matches the group value because the group changes on each flag change...
                assert t.group(row) is (t.cell_value(row, 3) == 'T')
            # But if we jump more than 80 rows away, the cache is discarded
            # and we start from False again.
            assert t.group(300) is False
            # And the flag is now the negation of the group until we jump too far again.
            for row in range(330, t.number_of_rows(), 16):
                assert t.group(row) is (t.cell_value(row, 3) == 'F')
        finally:
            data.close()

    def test_buffer_fetching(self, connector, spec, data):
        # This test can be used to examine row buffer filling strategy
        # and database performance on bigger jumps.  It is practical to
        # add something like:
        #
        # print('  ', query.format()[:140])
        #
        # into PostgreSQLConnector._pg_query() in postgresql.py and
        # run pytest with -s to see how the buffer is filled in response
        # to row requests.
        def rows(count):
            i = 0
            while i < count:
                i += 1
                yield (i, 'Row number %d' % i, 1.86 * i, i % 3 == 0)
        self.insert(connector, data, rows(9500))

        t = self.grid_table(spec, data, sorting=(('id', pd.ASCENDENT),))
        try:
            for n in (30, 29, 28, 27, 26, 9440, 9439, 9438, 9437, 9436,
                      50, 199, 200, 299, 220, 160, 120, 80, 40, 0,
                      4444, 0, 2453, 3890, 9499, 99, 140, 98, 30):
                print(n)
                assert t.cell_value(n, 0) == str(n + 1)
        finally:
            data.close()

    def emulate_real_grid(self, t):
        t.cell_style(0, 0)
        # The faster the user scrolls, the less rows the grid asks for.  If we stop
        # scrolling (or scroll slow enough) it renders the full page (30 rows in our
        # example.
        for (start, count) in ((29, 30), (50, 3), (199, 1), (299, 30), (160, 30),
                               (120, 5), (80, 3), (40, 2), (29, 30),
                               (140, 3), (360, 6), (1120, 4), (2453, 8),
                               (3890, 30), (9499, 30)):
            # The grid first checks for style and value of each visible cell
            # from bottom up and from right to left.
            for row in range(start, start - count, -1):
                for col in range(3, -1, -1):
                    t.cell_style(row, col)
                    t.group(row)
                    t.cell_value(row, col)
            if count == 30:
                # Then if we stop scrolling, the grid checks for the same
                # styles once again from top to bottom and from right to
                # left.  Maybe it renders backgrounds and fonts separately?
                for row in range(start - count + 1, start + 1):
                    for col in range(0, 4):
                        t.cell_style(row, col)
                        t.group(row)

    def test_grid_performance(self, connector, spec, data, benchmark):
        def rows(count):
            i = 0
            while i < count:
                i += 1
                yield (i, 'Row number %d' % i, 1.86 * i, i % 3 == 0)
        self.insert(connector, data, rows(9500))
        t = self.grid_table(
            spec, data,
            sorting=(('name', pd.ASCENDENT),
                     ('flag', pd.ASCENDENT),
                     ('price', pd.ASCENDENT),),
            grouping=('name', 'flag'),
            row_style=lambda r: pp.Style(background='#ffa') if r['id'].value() % 2 else None,
            field_style={'price': lambda r: pp.Style(bold=True) if r['flag'].value() else None},
        )
        try:
            benchmark(self.emulate_real_grid, t)
        finally:
            data.close()


class user_params(sql.SQLTable):
    name = 'user_params'
    fields = (sql.PrimaryColumn('id', pytis.data.Serial()),
              sql.Column('login', pytis.data.Name(not_null=True)),
              sql.Column('name', pytis.data.String(not_null=True)),
              sql.Column('number', pytis.data.Integer(not_null=True)),
              sql.Column('enabled', pytis.data.Boolean(not_null=True)),
              )
    init_columns = ('login', 'name', 'number', 'enabled')
    init_values = (
        ('test', 'Test User', 64, True),
        ('bob', 'Bob User', 1024, False),
    )


class UserParams(pp.Specification):
    table = user_params
    public = True
    # This is here only in order to allow testing query fields API in TestApp
    query_fields = pp.QueryFields((
        pp.Field('min', "Min", type=pytis.data.Integer(not_null=True), default=10),
        pp.Field('max', "Max", type=pytis.data.Integer(not_null=True), default=50),
    ), autoinit=True)


class square(sql.SQLPlFunction):
    name = 'square'
    arguments = (
        sql.Column('x', pytis.data.Integer()),
    )
    result_type = pytis.data.Integer()
    def body(self):
        return """
begin
  return x * x;
end;
        """


class Application(pp.Application):
    def params(self):
        return (
            pp.SharedParams('user', 'UserParams',
                            pd.EQ('login', pd.sval('test'))),
        )


@pytest.fixture(scope='class')
def initdb(execute):
    dbdefs = (
        ('pytis.dbdefs.db_pytis_config', ('EPytisConfig', 'XChanges', 'EPytisFormSettings',
                                          'EPytisFormProfileBase', 'EPytisFormProfileParams',
                                          'EPytisAggregatedViews')),
        ('pytis.form.test', ('user_params', 'square')),
    )
    init_sql = []
    teardown_sql = []
    for module, names in dbdefs:
        regexp = '^({})'.format('|'.join(names))
        init_sql.append(sql.capture(sql.gsql_module, module, regexp=regexp, plpython3=True))
        names_sql = sql.capture(sql.gsql_module, module, names_only=True, regexp=regexp, plpython3=True)
        for name in names_sql.splitlines():
            if not name.startswith(b'None '):
                teardown_sql.append(b'drop ' + name
                                    .replace(b'TABLE ', b' table if exists ')
                                    .replace(b'VIEW ', b' view if exists ')
                                    .replace(b'TRIGGER ', b'function if exists ')
                                    .replace(b'FUNCTION ', b'function if exists ')
                                    .replace(b'SEQUENCE ', b'sequence if exists ')
                                    .replace(b'TYPE ', b'type if exists ')
                                    .replace(b'::', b' ')
                                    + b' cascade')
    try:
        for part in init_sql:
            execute(part)
        yield
    finally:
        for part in teardown_sql:
            execute(part)


@pytest.fixture(scope='class')
def initconfig(dbconnection):
    pytis.config.resolver = pytis.util.Resolver(search=('pytis.form.test', 'pytis.form',
                                                        'pytis.defs', 'pytis.demo'))
    pytis.config.dbconnection = dbconnection


class _TestApplication(object):
    """Minimal stub exercising Application file I/O methods without wx.

    Copies the attributes set by the pytis.api.implements decorator and
    _ExposedFileWrapper as class attributes so that pytis.api.app.init()
    accepts the instance.  All other method lookups are delegated to
    Application via __getattr__, which binds the method to this instance at
    call time.  This lets us exercise the real Application implementation
    without inheriting wx.App (which would need a display).
    """
    _api_attributes = pf.Application._api_attributes
    _api_implemented = pf.Application._api_implemented
    _ExposedFileWrapper = pf.Application._ExposedFileWrapper

    def __init__(self):
        self._state = pf.ApplicationState(None, {})

    def __getattr__(self, name):
        method = getattr(pf.Application, name, None)
        if callable(method):
            return functools.partial(getattr(method, '__func__', method), self)
        raise AttributeError(name)

    def client_mode(self):
        raise NotImplementedError("Patch via monkeypatch in each test")


def _start_rpyc_server():
    """Start an in-process RPyC server and return (server, connection)."""
    port = _find_free_port()
    server = ThreadedServer(
        _TestRPyCService,
        port=port,
        protocol_config={'allow_all_attrs': True, 'allow_public_attrs': True},
    )
    t = threading.Thread(target=server.start)
    t.daemon = True
    t.start()
    time.sleep(0.1)
    connection = rpyc.connect(
        'localhost', port,
        config={'allow_all_attrs': True, 'allow_public_attrs': True},
    )
    return server, connection


@pytest.fixture
def pytis_app():
    """Register _TestApplication with pytis.api.app for the duration of the test."""
    instance = _TestApplication()
    app.init(instance)
    yield instance
    app.release()


@pytest.fixture(params=['local', 'rpyc'])
def app_mode(request, pytis_app, monkeypatch):
    """Parametrized fixture exercising local and RPyC remote file I/O paths."""
    if request.param == 'local':
        monkeypatch.setattr(pytis_app, 'client_mode', lambda: 'local')
        yield 'local'
        return

    server, connection = _start_rpyc_server()
    old_connection = RPCInfo.connection
    RPCInfo.connection = connection
    monkeypatch.setattr(pytis_app, 'client_mode', lambda: 'remote')
    yield 'rpyc'

    RPCInfo.connection.close()
    RPCInfo.connection = old_connection
    server.close()


@pytest.fixture
def rpyc_app(pytis_app, monkeypatch):
    """RPyC-only mode fixture for tests that simulate the remote file dialog."""
    server, connection = _start_rpyc_server()
    old_connection = RPCInfo.connection
    RPCInfo.connection = connection
    monkeypatch.setattr(pytis_app, 'client_mode', lambda: 'remote')
    yield pytis_app

    MockClientUIBackend._selected_file = None
    RPCInfo.connection.close()
    RPCInfo.connection = old_connection
    server.close()


class TestAppFileIO:
    """Tests for pytis.api.app file I/O through local and RPyC remote paths."""

    def test_write_and_read_binary(self, app_mode):
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            app.write_file(b'\x00\xff\xaa', fname, mode='wb')
            with app.open_file(fname, mode='rb') as f:
                assert f.read() == b'\x00\xff\xaa'
        finally:
            os.remove(fname)

    def test_write_and_read_text(self, app_mode):
        """Text written via write_file must survive a round-trip through open_file."""
        fd, fname = tempfile.mkstemp(suffix='.txt')
        os.close(fd)
        try:
            app.write_file(u"Žluťoučký kůň\n", fname, mode='w')
            with app.open_file(fname, mode='r') as f:
                assert f.read() == u"Žluťoučký kůň\n"
        finally:
            os.remove(fname)

    def test_open_file_default_encoding_is_utf8(self, app_mode):
        """open_file(mode='r') must default to UTF-8, not the system locale."""
        fd, fname = tempfile.mkstemp(suffix='.txt')
        os.close(fd)
        try:
            with io.open(fname, 'wb') as f:
                f.write(u"Žluťoučký kůň".encode('utf-8'))
            with app.open_file(fname, mode='r') as f:
                assert f.read() == u"Žluťoučký kůň"
        finally:
            os.remove(fname)

    def test_file_name_attribute(self, app_mode):
        """The file object returned by open_file must expose the path as .name."""
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            app.write_file(b'test', fname, mode='wb')
            with app.open_file(fname, mode='rb') as f:
                assert f.name == fname
        finally:
            os.remove(fname)

    def test_context_manager_closes_file(self, app_mode):
        """File objects returned by open_file must support the context manager protocol."""
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            app.write_file(b'abc', fname, mode='wb')
            with app.open_file(fname, mode='rb') as f:
                data = f.read()
            assert data == b'abc'
        finally:
            os.remove(fname)

    def test_iterator_over_text_lines(self, app_mode):
        """File objects returned by open_file must support iteration over lines."""
        fd, fname = tempfile.mkstemp(suffix='.txt')
        os.close(fd)
        try:
            app.write_file(u"line1\nline2\n", fname, mode='w')
            with app.open_file(fname, mode='r') as f:
                lines = list(f)
            assert lines == [u"line1\n", u"line2\n"]
        finally:
            os.remove(fname)

    def test_readlines(self, app_mode):
        """File objects returned by open_file must support readlines()."""
        fd, fname = tempfile.mkstemp(suffix='.txt')
        os.close(fd)
        try:
            app.write_file(u"Žluťoučký\nkůň\n", fname, mode='w')
            with app.open_file(fname, mode='r') as f:
                assert f.readlines() == [u"Žluťoučký\n", u"kůň\n"]
            with app.open_file(fname, mode='rb') as f:
                assert f.readlines() == [u"Žluťoučký\n".encode('utf-8'),
                                         u"kůň\n".encode('utf-8')]
        finally:
            os.remove(fname)

    def test_seek_and_read(self, app_mode):
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            app.write_file(b'abcdef', fname, mode='wb')
            with app.open_file(fname, mode='rb') as f:
                assert f.read(3) == b'abc'
                f.seek(0)
                assert f.read(1) == b'a'
                assert f.read(2) == b'bc'
        finally:
            os.remove(fname)

    @pytest.mark.skipif(sys.version_info[0] < 3, reason="Python 3 only")
    def test_bytes_in_text_mode_raises_type_error(self, app_mode):
        """Writing bytes to a text-mode file must raise TypeError in Python 3."""
        fd, fname = tempfile.mkstemp(suffix='.txt')
        os.close(fd)
        try:
            with pytest.raises(TypeError):
                app.write_file(b'\x00\xff', fname, mode='w')
        finally:
            os.remove(fname)

    @pytest.mark.skipif(sys.version_info[0] < 3, reason="Python 3 only")
    def test_str_in_binary_mode_raises_type_error(self, app_mode):
        """Writing str to a binary-mode file must raise TypeError in Python 3."""
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            with pytest.raises(TypeError):
                app.write_file(u"text", fname, mode='wb')
        finally:
            os.remove(fname)


class TestAppWriteSelectedFile:
    """Tests for app.write_selected_file() through the RPyC remote path.

    MockClientUIBackend._selected_file stands in for the GUI file dialog:
    setting it to a path before the call simulates the user picking that file,
    leaving it None simulates the user cancelling the dialog.
    """

    def test_write_and_read_text(self, rpyc_app):
        fd, fname = tempfile.mkstemp(suffix='.txt')
        os.close(fd)
        try:
            MockClientUIBackend._selected_file = fname
            result = app.write_selected_file(u"Žluťoučký kůň\n", 'test.txt', mode='w')
            assert result == fname
            with app.open_file(fname, mode='r') as f:
                assert f.read() == u"Žluťoučký kůň\n"
        finally:
            os.remove(fname)

    def test_write_and_read_binary(self, rpyc_app):
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            MockClientUIBackend._selected_file = fname
            result = app.write_selected_file(b'\x00\xff\xaa', 'test.bin', mode='wb')
            assert result == fname
            with app.open_file(fname, mode='rb') as f:
                assert f.read() == b'\x00\xff\xaa'
        finally:
            os.remove(fname)

    def test_cancelled_dialog_returns_none(self, rpyc_app):
        """When the user cancels the dialog (select_file returns None), write_selected_file
        must return None without raising."""
        MockClientUIBackend._selected_file = None
        result = app.write_selected_file(b'data', 'test.bin', mode='wb')
        assert result is None

    @pytest.mark.skipif(sys.version_info[0] < 3, reason="Python 3 only")
    def test_str_in_binary_mode_raises(self, rpyc_app):
        """Writing str to a binary-mode selected file must raise an exception in Python 3."""
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            MockClientUIBackend._selected_file = fname
            with pytest.raises(Exception):
                app.write_selected_file(u"text", 'test.bin', mode='wb')
        finally:
            os.remove(fname)

    def test_invalid_type_raises(self, rpyc_app):
        """Writing a non-bytes, non-str value must raise an exception."""
        fd, fname = tempfile.mkstemp(suffix='.bin')
        os.close(fd)
        try:
            MockClientUIBackend._selected_file = fname
            with pytest.raises(Exception):
                app.write_selected_file(8, 'test.bin', mode='wb')
        finally:
            os.remove(fname)


class TestFormState:
    """Tests of the persistent form settings (stored in the database)."""

    _SPEC_NAME = 'misc.InvoiceItems'

    @pytest.fixture
    def manager(self, initconfig, initdb):
        return pf.FormSettingsManager(username='test')

    @pytest.fixture
    def form_name(self, request):
        # Use a separate database row for each test.
        return 'pytis.form.' + request.node.name

    @pytest.fixture
    def state(self, manager, form_name):
        return manager.state(self._SPEC_NAME, form_name)

    def stored(self, form_name):
        """Return the settings as stored in the database, bypassing the cached state."""
        return pf.FormSettingsManager(username='test').load(self._SPEC_NAME, form_name)

    def test_declared_defaults(self, state):
        assert state.query_fields_position == 'up'
        assert state.query_fields_minimized is False
        assert state.binding_order == []
        assert state.sash_position is None

    def test_settings_are_stored_immediately(self, state, form_name):
        state.sash_position = 240
        assert self.stored(form_name) == {'sash_position': 240}

    def test_storage_keys(self, state, form_name):
        state.query_fields_position = 'left'
        assert self.stored(form_name) == {'query-fields-position': 'left'}

    def test_forms_of_the_same_name_share_the_state(self, manager, form_name):
        assert (manager.state(self._SPEC_NAME, form_name) is
                manager.state(self._SPEC_NAME, form_name))
        assert (manager.state(self._SPEC_NAME, form_name) is not
                manager.state(self._SPEC_NAME, form_name + '2'))

    def test_saving_merges_with_the_stored_settings(self, state, form_name):
        # Simulate another instance of the application changing another option.
        pf.FormSettingsManager(username='test').save(self._SPEC_NAME, form_name,
                                                     {'binding': 'items'})
        state.sash_position = 240
        assert self.stored(form_name) == {'binding': 'items', 'sash_position': 240}
        assert state.binding == 'items'

    def test_virtual_form_settings_are_not_stored(self, manager, form_name):
        state = pf.VirtualFormState()
        state.sash_position = 240
        assert state.sash_position == 240
        assert self.stored(form_name) == {}


class TestFormProfiles:
    """Tests of the persistent form profiles (stored in the database)."""

    _SPEC_NAME = 'misc.InvoiceItems'

    @pytest.fixture
    def manager(self, initconfig, initdb, request, monkeypatch):
        try:
            import unittest.mock as mock
        except ImportError:
            import mock
        # Use a separate user for each test to keep their profiles apart.
        manager = pf.FormProfileManager(username=request.node.name)
        # Filters referring to user defined profiles are resolved through the
        # application's profile manager (see 'make_in_operator()').
        monkeypatch.setattr(pf, 'app', mock.Mock(form_profile_manager=manager))
        return manager

    @pytest.fixture
    def accessor(self, manager):
        return self._accessor(manager)

    def _accessor(self, manager, form_name='pytis.form.BrowseForm'):
        return manager.accessor(self._SPEC_NAME, form_name,
                                pytis.config.resolver.get(self._SPEC_NAME, 'view_spec'),
                                pytis.util.data_object(self._SPEC_NAME))

    def user_profiles(self, accessor):
        default_profile = pp.Profile('__default_profile__', 'Default')
        return [p for p in accessor.load_profiles(default_profile)
                if p.id().startswith(pf.FormProfileManager.USER_PROFILE_PREFIX)]

    def test_profile_referring_to_another_profile(self, accessor):
        cheap = accessor.insert_profile('Cheap', filter=pd.LT('unit_price', pd.fval(10.0)))
        not_cheap = accessor.insert_profile('Not cheap', filter=pd.NOT(
            pf.make_in_operator('item_id', self._SPEC_NAME, 'item_id', cheap.id()),
        ))
        many = accessor.insert_profile('Many', filter=pd.GT('quantity', pd.ival(100)))
        assert [(p.id(), p.title(), p.errors()) for p in self.user_profiles(accessor)] == [
            (cheap.id(), 'Cheap', ()),
            (not_cheap.id(), 'Not cheap', ()),
            (many.id(), 'Many', ()),
        ]

    def test_new_profile_identifier_matches_the_row_key(self, accessor, execute, request):
        profile = accessor.insert_profile('Cheap', sorting=(('unit_price', pd.ASCENDENT),))
        (key,), = execute("select id from e_pytis_form_profile_base "
                          "where username = '%s'" % request.node.name)
        assert profile.id() == pf.FormProfileManager.USER_PROFILE_PREFIX + str(key)
        loaded, = self.user_profiles(accessor)
        assert loaded.id() == profile.id()
        assert loaded.sorting() == (('unit_price', pd.ASCENDENT),)

    def test_identifier_not_reused_after_deletion(self, accessor):
        accessor.insert_profile('Cheap')
        many = accessor.insert_profile('Many')
        accessor.delete_profile(many.id())
        assert accessor.insert_profile('Many again').id() != many.id()

    def test_concurrently_saved_profiles(self, accessor, request):
        # Another application instance of the same user with the same form open.
        other = self._accessor(pf.FormProfileManager(username=request.node.name))
        accessor.insert_profile('Cheap')
        other.insert_profile('Many')
        assert [p.title() for p in self.user_profiles(accessor)] == ['Cheap', 'Many']

    def test_imported_profiles(self, accessor):
        cheap = accessor.insert_profile('Cheap', filter=pd.LT('unit_price', pd.fval(10.0)),
                                          columns=('description', 'unit_price'))
        error, imported = accessor.import_profiles(accessor.export_profiles([cheap]))
        assert error is None
        copy = accessor.insert_profile(**imported[0])
        assert copy.id() != cheap.id()
        loaded = self.user_profiles(accessor)
        assert [(p.title(), p.columns()) for p in loaded] == [
            ('Cheap', ('description', 'unit_price')),
            ('Cheap', ('description', 'unit_price')),
        ]
        assert loaded[0].filter() == loaded[1].filter()

    def test_update_of_a_deleted_profile_raises(self, accessor, request):
        profile = accessor.insert_profile('Cheap')
        # Deleted in another application instance.
        other = self._accessor(pf.FormProfileManager(username=request.node.name))
        other.delete_profile(profile.id())
        with pytest.raises(pd.DBException):
            accessor.update_profile(pp.Profile(profile.id(), 'Very cheap'))
        assert self.user_profiles(accessor) == []

    def test_update_in_another_form_type(self, accessor, manager):
        profile = accessor.insert_profile('Cheap', columns=('description', 'unit_price'))
        # The form parameters of another form type are not stored yet.
        main_form = self._accessor(manager, 'pytis.form.MainForm')
        main_form.update_profile(pp.Profile(profile.id(), 'Cheap', columns=('unit_price',)))
        assert [p.columns() for p in self.user_profiles(main_form)] == [('unit_price',)]
        assert [p.columns() for p in self.user_profiles(accessor)] == [
            ('description', 'unit_price'),
        ]

    def test_failed_update_raises(self, accessor, execute):
        profile = accessor.insert_profile('Cheap')
        # Make the update affect no rows.
        execute('create function skip_row() returns trigger language plpgsql '
                'as $$ begin return null; end $$')
        execute('create trigger skip_update before update on e_pytis_form_profile_base '
                'for each row execute procedure skip_row()')
        try:
            with pytest.raises(pd.DBException):
                accessor.update_profile(pp.Profile(profile.id(), 'Very cheap'))
        finally:
            execute('drop function skip_row() cascade')
        assert [p.title() for p in self.user_profiles(accessor)] == ['Cheap']


class TestAppDB:
    """DB-dependent tests for app.param, pd.dbfunction and pytis.util.data_object.

    These work without a wx application: BaseApplication is auto-created when
    app.param is first accessed, and DB access does not need a display.
    """

    def test_shared_params(self, initconfig, initdb):
        assert app.param.user.name == 'Test User'
        assert app.param.user.number == 64
        assert app.param.user.enabled is True
        with pytest.raises(AttributeError):
            app.param.user.xval
        with pytest.raises(AttributeError):
            app.param.user.xyz = 1

    def test_dbfunction(self, initconfig, initdb):
        assert pd.dbfunction(square, 5) == 25
        assert pd.dbfunction('square', 4) == 16
        assert pd.dbfunction('reverse', 'Hello World') == 'dlroW olleH'

    def test_data_object_by_specification_name(self, initconfig, initdb):
        for spec_name, key in (
                ('UserParams', 'id'),
                ('misc.InvoiceItems', 'item_id'),
                ('misc.Tree', 'id'),
        ):
            data = pytis.util.data_object(spec_name)
            assert isinstance(data, pd.DBData)
            assert [c.id() for c in data.key()] == [key]

    def test_data_object_by_data_specification(self, initconfig, initdb):
        import pytis.dbdefs.demo
        for data_spec, key in (
                (user_params, 'id'),
                (pytis.dbdefs.demo.InvoiceItems, 'item_id'),
                (pytis.dbdefs.demo.Tree, 'id'),
        ):
            data = pytis.util.data_object(data_spec)
            assert isinstance(data, pd.DBData)
            assert [c.id() for c in data.key()] == [key]

    def test_data_object_columns(self, initconfig, initdb):
        import pytis.dbdefs.demo
        data1 = pytis.util.data_object('misc.Tree')
        data2 = pytis.util.data_object(pytis.dbdefs.demo.Tree)
        for c1, c2 in zip(data1.columns(), data2.columns()):
            assert isinstance(c1.type(), type(c2.type()))


class TestApplicationState:
    """Tests of the persistent application state (no database needed)."""

    class _Manager:
        """Mock of 'ApplicationConfigManager' keeping the values in memory."""

        def __init__(self):
            self.options = None

        def save(self, options):
            self.options = options

    @pytest.fixture
    def manager(self):
        return self._Manager()

    @pytest.fixture
    def state(self, manager):
        return pf.ApplicationState(manager, {})

    def test_declared_defaults(self, state):
        assert state.recent_forms == []
        assert state.recent_directories == {}
        assert state.frame_size == []
        assert state.startup_forms == []
        assert state.active_form is None

    def test_mutable_defaults_are_not_shared(self, state):
        state.recent_forms.append('x')
        assert state.recent_forms == []

    def test_stored_values(self, manager):
        state = pf.ApplicationState(manager, {'recent_directories': {'default': '/tmp'}})
        assert state.recent_directories == {'default': '/tmp'}

    def test_invalid_stored_value_falls_back_to_the_default(self, manager):
        state = pf.ApplicationState(manager, {'recent_directories': ['/tmp']})
        assert state.recent_directories == {}

    def test_invalid_stored_item_falls_back_to_the_default(self, manager):
        state = pf.ApplicationState(manager, {'recent_forms': [['title', 'x', 'y'], 'invalid']})
        assert state.recent_forms == []

    def test_assignment_is_saved(self, manager, state):
        state.frame_size = [[[1920, 1080], [0, 0], [1000, 800]]]
        state.save()
        assert manager.options == {'frame_size': [[[1920, 1080], [0, 0], [1000, 800]]]}

    def test_invalid_assigned_value_raises(self, state):
        with pytest.raises(AssertionError):
            state.recent_directories = ['/tmp']

    def test_invalid_assigned_item_raises(self, state):
        # Tuples are refused because they would be read back as lists.
        with pytest.raises(AssertionError):
            state.recent_forms = [('Title', 'BrowseForm', 'misc.X')]

    def test_explicit_storage_key(self, manager):
        state = pf.ApplicationState(manager, {'saved_startup_forms': [['BrowseForm', 'misc.X']]})
        assert state.startup_forms == [['BrowseForm', 'misc.X']]
        state.startup_forms = [['BrowseForm', 'misc.Y']]
        state.save()
        assert manager.options == {'saved_startup_forms': [['BrowseForm', 'misc.Y']]}

    def test_undeclared_values_are_preserved(self, manager):
        # Configuration options are stored in the same place as the state and
        # must survive saving the state (they would be lost silently).
        state = pf.ApplicationState(manager, {'show_tooltips': False})
        state.recent_forms = [['Title', 'BrowseForm', 'misc.X']]
        state.save()
        assert manager.options == {'show_tooltips': False,
                                   'recent_forms': [['Title', 'BrowseForm', 'misc.X']]}

    def test_undeclared_values_are_accessible(self, state):
        state.set_value('show_tooltips', False)
        assert state.value('show_tooltips') is False
        assert state.value('unknown', 'default') == 'default'
        assert sorted(state.keys()) == ['show_tooltips']
