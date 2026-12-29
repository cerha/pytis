# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2001-2018 OUI Technology Ltd.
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

"""Implementation of common UI elements for the wxWidgets application."""

from __future__ import print_function

from past.builtins import basestring
from builtins import str
from future import standard_library
from future.utils import python_2_unicode_compatible

import sys
import copy
import ctypes
import json
import os
import re
import string
import types
import http.server
import socketserver
import io
import threading
import time
import mimetypes

try:
    import pymupdf
except ImportError:
    import fitz as pymupdf

import wx
import wx.html2
import wx.lib.agw.supertooltip as supertooltip
import wx.lib.buttons

import lcg

import pytis
import pytis.api
import pytis.form
import pytis.output
import pytis.presentation
import pytis.presentation.descriptions
import pytis.util
from pytis.api import app
from pytis.presentation import (
    Orientation, TextFormat, StatusField, MenuItem, MenuSeparator, Command,
)
from pytis.util import find, xtuple, log, DEBUG, EVENT, OPERATIONAL, ProgramError
from .event import wx_callback, top_level_exception
from .command import CommandHandler, UICommand
from .managers import FormProfileManager

# Suppress the message "pdfviewer using PyMuPDF (GPL)" printed on import by
# wx.lib.pdfviewer (unconditionally, its VERBOSE flag can't be changed before
# the import).  The module is imported only once, so this silences the
# imports anywhere else in applications.
_stdout = sys.stdout
sys.stdout = open(os.devnull, 'w')
try:
    import wx.lib.pdfviewer
finally:
    sys.stdout.close()
    sys.stdout = _stdout
    del _stdout

try:
    import darkdetect
    darkmode = darkdetect.isDark()
except ImportError:
    darkmode = False

# Needed for urllib.parse (urlparse in Python 2).
standard_library.install_aliases()
unistr = type(u'')  # Python 2/3 transition hack.

if pytis.config.http_proxy is not None:
    # On Linux, proxy can be set through webkitgtk library (used by the GTK wx.html2.WebView
    # implementation).  Setting up http_proxy will currently fail on other platforms.
    try:
        libgobject = ctypes.CDLL('libgobject-2.0.so.0')
        libsoup = ctypes.CDLL('libsoup-2.4.so.1')
        libwebkitgtk = ctypes.CDLL('libwebkitgtk-1.0.so.0')
    except OSError as e:
        raise ProgramError("HTTP proxy is only supported on Linux with specific libraries. "
                           "Install the missing libraries or unset http_proxy: %s" % e)
    else:
        proxy_uri = libsoup.soup_uri_new(pytis.config.http_proxy)
        session = libwebkitgtk.webkit_get_default_session()
        libgobject.g_object_set(session, "proxy-uri", proxy_uri, None)

for const in ('EVT_WEBVIEW_NAVIGATING', 'EVT_WEBVIEW_NAVIGATED', 'EVT_WEBVIEW_LOADED',
              'EVT_WEBVIEW_ERROR', 'EVT_WEBVIEW_TITLE_CHANGED', 'WEBVIEW_RELOAD_NO_CACHE'):
    # wxPython on MAC OS X uses a different naming scheme.  We don't want
    # to care about it later, so we just duplicate the used identifiers here.
    if not hasattr(wx.html2, const):
        setattr(wx.html2, const, getattr(wx.html2, const.replace('WEBVIEW', 'WEB_VIEW')))


_ = pytis.util.translations('pytis-wx')

# TODO: The background color should be taken from system settings, but
# wx.SYS_COLOUR_WINDOW returns white and wx.SYS_COLOUR_BACKGROUND returns
# gray which is darker than it should be, so we rather hard code the color
# which looks fine with the default GTK+ color theme.
# DEFAULT_WINDOW_BACKGROUND_COLOUR = wx.SystemSettings.GetColour(wx.SYS_COLOUR_BACKGROUND)
DEFAULT_WINDOW_BACKGROUND_COLOUR = '#181818' if darkmode else '#e8e8e8'

FIELD_PADDING = (24, 11)
"""Text field padding as a tuple of (x-padding, y-padding) in pixels.

    This padding is used to compute the size of a `wx.TextCtrl` in `field_size`.

"""
if wx.version().split(' ')[1] == 'gtk2':
    FIELD_PADDING = (24, 17)


def field_size(parent, width, height):
    """Return the pixel size of a `wx.TextCtrl` fitting text of given character dimensions.

    Text fields are the most common fields so some other widgets, such as
    buttons etc. may also use `field_size` to match text field sizes and align
    with them nicely.

    Note that the width computation cannot exactly suit any text when
    proportional fonts are used.  It usually suits an average text with even
    occurrence of wide and narrow letters.  The computation is tuned to make
    small fields (up to three chars) wide enough to fit exactly the given number
    of letters even if these are the widest possible capital letters, such as G.
    With higher width values (4 and above) the wide letters will stop to fit but
    the field size will match well for numbers.  So if wide letters are expected
    in field values, their width should be set proportionally higher than the
    number of characters intended to fit.

    Arguments:
      parent: wx.Window instance used for font metrics.
      width (int): Desired width in characters.
      height (int): Desired height in characters.

    Returns:
      tuple: Pixel size as a tuple of two integers (width, height).

    """
    return tuple(a + b for a, b in zip(char2px(parent, width, height), FIELD_PADDING))


# Utility functions


def beep():
    """Beep."""
    wx.Bell()


def microsleep(miliseconds=100):
    """Sleep for `miliseconds` without doing anything."""
    wx.MicroSleep(miliseconds)


def busy_cursor(enable):
    """Enable or disable the busy cursor.

    Note: The application's main window automatically disables the busy cursor
    in the idle handler.

    Arguments:
      enable: If true, the cursor will be enabled; otherwise it will be
        disabled.

    """
    if enable:
        if not wx.IsBusy():
            wx.BeginBusyCursor()
    else:
        if wx.IsBusy():
            wx.EndBusyCursor()


def is_busy_cursor():
    """Return True iff the busy cursor is currently enabled."""
    return wx.IsBusy()


def modal(window):
    """Return True iff `window` is a modal window.

    `window` is considered modal if it is an instance of `PopupForm` or
    `Dialog`.

    """
    return (window and
            (isinstance(window, pytis.form.Dialog) or isinstance(window, pytis.form.PopupForm)))


def copy_to_clipboard(text):
    """Copy given `text` into system clipboard."""
    assert isinstance(text, basestring)
    log(EVENT, 'Copy text to system clipboard.')
    # Using the wx clipboard doesn't work depending on how the application is
    # run.  It works when run natively on linux and also with newer versions of
    # nx, but it doesn't work when pytis is used on Windows through an X
    # server or on Cygwin.
    # clipboard = wx.TheClipboard
    # if clipboard.Open():
    #     clipboard.SetData(wx.TextDataObject(text))
    #     clipboard.Flush()
    #     clipboard.Close()
    # The following solution is quite a hack, but it works consistently...
    ctrl = wx.TextCtrl(pytis.form.app.GetTopWindow(), -1, text)
    ctrl.SetSelection(0, len(text))
    ctrl.Copy()
    ctrl.Destroy()


def paste_from_clipboard(ctrl):
    """Paste text from clipboard to a `wx.TextCtrl` widget.

    The text will be pasted from the current preferred clipboard -- the remote
    windows clipboard if it is available or the local system clipboard
    otherwise.  Except for the source of the text, it should behave exactly as
    `wx.TextCtrl.Paste`.

    """
    assert isinstance(ctrl, wx.TextCtrl)
    log(EVENT, 'Paste from clipboard')
    if not wx.TheClipboard.IsOpened():  # may crash, otherwise
        do = wx.TextDataObject()
        wx.TheClipboard.Open()
        success = wx.TheClipboard.GetData(do)
        wx.TheClipboard.Close()
        if success:
            text = do.GetText()
            text_length = len(text)
            orig_text = ctrl.GetValue()
            if orig_text:
                from_, to_ = ctrl.GetSelection()
                if from_ != to_:
                    text = orig_text[:from_] + text + orig_text[to_:]
                    point = from_ + text_length
                else:
                    point = ctrl.GetInsertionPoint()
                    text = orig_text[:point] + text + orig_text[point:]
                    point = point + text_length
            else:
                point = text_length
            ctrl.ChangeValue(text)
            ctrl.SetInsertionPoint(point)


def hotkey_string(hotkey):
    """Return human readable hotkey representation of `Keymap.lookup_command` result."""
    return ' '.join([k.replace(' ', _("Space")) for k in hotkey])


def file_menu_items(fields, row, select_arguments):
    from .application import Application
    data = row.data(init_select=False)

    def field_not_null(field_id):
        value = row[field_id]
        t = value.type()
        if isinstance(t, pytis.data.Big) and data.find_column(field_id):
            # Big values are not included in list form select.
            key_id = data.key()[0].id()
            data.select(
                condition=pytis.data.AND(pytis.data.EQ(key_id, row[key_id]),
                                         pytis.data.NE(field_id, pytis.data.Value(t, None))),
                arguments=select_arguments, columns=(key_id,), transaction=row.transaction(),
            )
            result = data.fetchone() is not None
            data.close()
        else:
            result = value.value() is not None
        return result

    def open_file(field):
        fid = field.id()
        value = row[fid]
        if isinstance(value.type(), pytis.data.Big) and data.find_column(fid):
            # Big values are not included in list form select.
            key_id = data.key()[0].id()
            data.select(condition=pytis.data.EQ(key_id, row[key_id]),
                        columns=(fid,), transaction=row.transaction(),
                        arguments=select_arguments)
            complete_row = data.fetchone()
            data.close()
            if complete_row:
                value = complete_row[fid]
        if value.value() is not None:
            if isinstance(value.type(), pytis.data.Binary):
                field_data = value.value()
            else:
                field_data = value.export()
            app.launch_file(data=field_data, suffix=os.path.splitext(row.filename(fid))[1])

    def can_open_file(field):
        crypto_name = field.crypto_name()
        return crypto_name is None or crypto_name in app.decrypted_areas()

    return [MenuItem(_('Open file "%s"', filename),
                     command=Command(app.call, open_file, f, enabled=can_open_file),
                     help=_('Open the value of field "%s" as a file.', f.label()))
            for f, filename in [(f, row.filename(f.id())) for f in fields]
            if filename is not None and field_not_null(f.id())]


# Utility classes


class WxKey(object):
    """Keyboard representation utilities.

    This class can compare an event with a key definition.  Its functionality
    may be extended in the future.

    """
    _M_ALT = 'ALT'
    _M_CTRL = 'CTRL'

    _TRANS_TABLE = None
    _RTRANS_TABLE = None

    def __init__(self):
        # Must be defined here because wx may not be importable on the server.
        table = (
            ('Insert', wx.WXK_INSERT),
            ('Delete', wx.WXK_DELETE),
            ('Backspace', wx.WXK_BACK),
            ('Home', wx.WXK_HOME),
            ('End', wx.WXK_END),
            ('Prior', wx.WXK_PAGEUP),
            ('Next', wx.WXK_PAGEDOWN),
            ('Up', wx.WXK_UP),
            ('Down', wx.WXK_DOWN),
            ('Left', wx.WXK_LEFT),
            ('Right', wx.WXK_RIGHT),
            ('Escape', wx.WXK_ESCAPE),
            ('Tab', wx.WXK_TAB),
            ('Enter', wx.WXK_RETURN),
            ('Enter', wx.WXK_NUMPAD_ENTER),
            ('Home', wx.WXK_NUMPAD_HOME),
            ('Left', wx.WXK_NUMPAD_LEFT),
            ('Up', wx.WXK_NUMPAD_UP),
            ('Right', wx.WXK_NUMPAD_RIGHT),
            ('Down', wx.WXK_NUMPAD_DOWN),
            ('Prior', wx.WXK_NUMPAD_PAGEUP),
            ('Next', wx.WXK_NUMPAD_PAGEDOWN),
            ('End', wx.WXK_NUMPAD_END),
            ('Home', wx.WXK_NUMPAD_BEGIN),
            ('Insert', wx.WXK_NUMPAD_INSERT),
            ('=', wx.WXK_NUMPAD_EQUAL),
            ('*', wx.WXK_NUMPAD_MULTIPLY),
            ('+', wx.WXK_NUMPAD_ADD),
            ('-', wx.WXK_NUMPAD_SUBTRACT),
            ('.', wx.WXK_NUMPAD_DECIMAL),
            ('/', wx.WXK_NUMPAD_DIVIDE),
            ('0', wx.WXK_NUMPAD0),
            ('1', wx.WXK_NUMPAD1),
            ('2', wx.WXK_NUMPAD2),
            ('3', wx.WXK_NUMPAD3),
            ('4', wx.WXK_NUMPAD4),
            ('5', wx.WXK_NUMPAD5),
            ('6', wx.WXK_NUMPAD6),
            ('7', wx.WXK_NUMPAD7),
            ('8', wx.WXK_NUMPAD8),
            ('9', wx.WXK_NUMPAD9),
            ('F1', wx.WXK_F1),
            ('F2', wx.WXK_F2),
            ('F3', wx.WXK_F3),
            ('F4', wx.WXK_F4),
            ('F5', wx.WXK_F5),
            ('F6', wx.WXK_F6),
            ('F7', wx.WXK_F7),
            ('F8', wx.WXK_F8),
            ('F9', wx.WXK_F9),
            ('F10', wx.WXK_F10),
            ('F11', wx.WXK_F11),
            ('F12', wx.WXK_F12),
        )
        if self._TRANS_TABLE is None:
            self.__class__._TRANS_TABLE = dict(table)
            self.__class__._RTRANS_TABLE = dict([(v, k) for k, v in table])
        self._cache = {}

    def _key2wx(self, key):
        try:
            return self._cache[key]
        except KeyError:
            pass
        if key.find('Alt-') == 0:
            modifier = self._M_ALT
            skey = key[len('Alt-'):]
        elif key.find('Ctrl-') == 0:
            modifier = self._M_CTRL
            skey = key[len('Ctrl-'):]
        else:
            modifier = None
            skey = key
        try:
            code = self._TRANS_TABLE[skey]
        except KeyError:
            code = ord(skey.upper())
        if modifier == self._M_CTRL:
            if len(skey) == 1 and skey in string.ascii_letters:
                code = 1 + (code - ord('A'))
            elif skey == ' ':
                code = 0
        result = modifier, code
        self._cache[key] = result
        return result

    def is_true_key(self, event):
        """Return True iff `event` is not just a modifier key."""
        code = event.GetKeyCode()
        # Meta/Alt key codes are not available in wx here, so we hardcode 307...
        return code not in (wx.WXK_SHIFT, wx.WXK_CONTROL, 307)

    def is_event_of_key(self, event, key):
        """Return True iff `event` was triggered by `key`.

        Arguments:
          event: wx.Event instance.
          key (str): String defining the key according to the specification in
            module `command`.

        """
        if not isinstance(event, wx.KeyEvent) or key is None:
            return False
        modifier, code = self._key2wx(key)
        if modifier:
            if modifier == self._M_ALT:
                if not event.AltDown():
                    return False
            elif modifier == self._M_CTRL:
                if not event.ControlDown():
                    return False
            else:
                raise ProgramError('Unhandled modifier', modifier)
        else:
            # Don't use event.HasModifiers() here because it always returns
            # true when NumLock is enabled.
            if event.AltDown() or event.ControlDown():
                return False
        return code == event.GetKeyCode()

    def event_key(self, event):
        """Return the string representation of the key event `event`.

        Not all events necessarily return a reasonable or correct string
        representation; only recognized key events are supported.

        """
        prefix = ''
        if event.ControlDown():
            prefix = 'Ctrl-'
        if event.AltDown():
            prefix = prefix + 'Alt-'
        if event.ShiftDown():
            prefix = prefix + 'Shift-'
        code = event.GetKeyCode()
        try:
            key = self._RTRANS_TABLE[code]
        except KeyError:
            if code >= 1 and code <= 26:
                key = chr(code + 96)
            else:
                try:
                    key = chr(code).lower()
                except Exception:
                    key = '???'
        return prefix + key


# Common handlers


@python_2_unicode_compatible
class Keymap(object):
    """Assignment of keyboard shortcuts to commands."""

    def __init__(self, parent=None):
        """Initialize a new keymap.

        Arguments:
          parent (`Keymap`): Parent key map or None.  If not None, all
            assignments from the parent map are inherited if not overridden.

        """
        if parent is None:
            keymap = {}
        else:
            keymap = dict([(key, copy.copy(keydef))
                           for key, keydef in parent._keymap.items()])
        self._keymap = keymap

    def __str__(self):
        return '<Keymap: %s>' % (self._keymap,)

    def _define_key(self, key, command):
        prefix, rest = key[0], key[1:]
        try:
            keydef = self._keymap[prefix]
        except KeyError:
            keydef = []
        if rest and not isinstance(keydef, Keymap):
            if keydef:
                log(OPERATIONAL, "Key '%s' is already used as non-prefix key." % (prefix,))
                return
            keydef = Keymap(None)
        self._keymap[prefix] = keydef
        if isinstance(keydef, list):
            keydef[0:0] = [command]
        elif rest:
            keydef._define_key(rest, command)
        else:
            log(OPERATIONAL, "Key '%s' is already used as a prefix key." % (prefix,))

    def define_key(self, key, command):
        """Assign given `command` to given `key`.

        Keyboard shortcut strings are constructed as follows:

        - Keys corresponding to the characters of English alphabet are
          represented by strings of that character.  Characters are case
          sensitive (see also the Shift modifier below).
        - Function keys F1 to F12 are represented by strings 'F1' to 'F12'. -
        Arrow keys are represented by strings 'Up', 'Down', 'Left', 'Right'. -
        Keys 'Escape', 'Enter', 'Tab', 'Insert', 'Delete', 'Backspace',
          'Home', 'End', 'Prior' and 'Next' are represented by these strings.
        - Key with the Control modifier is written as 'Ctrl-<KEY>', where
          '<KEY>' is the representation of the key without this modifier.
        - Key with the Alt modifier is written as 'Alt-<KEY>'. - Key with the
        Shift modifier is written as 'Shift-<KEY>'. - Modifiers can be combined.
        In this case they are always written in
          the order Ctrl, Alt, Shift (for example 'Ctrl-Alt-s' or 'Alt-Shift-
          Tab', not 'Alt-Ctrl-x').

        Arguments:
          key: String or a sequence of strings defining the keyboard shortcut or
            a sequence of keyboard shortcuts (see above).
          command (`Command`): The assigned command.

        """
        key = xtuple(key)
        if key != (None,):
            self._define_key(key, command)

    def lookup_key(self, key):
        """Return the command associated with given `key`.

        Arguments:
          key (str): Key string representation in the notation described by
            `define_key`.

        Returns:
          `Command` if `key` defines a command, a `Keymap` instance in case of a
          multi-key definition, or None if given key doesn't define anything.

        """
        try:
            return self._keymap[key]
        except KeyError:
            return None

    def lookup_command(self, command):
        """Return the keyboard shortcut associated with given `command`.

        Arguments:
          command (`Command`): The command to look up.

        Returns:
          tuple: Keyboard shortcut definition as a tuple (even if it contains
          just a single key), or None if there is no key defined for given
          command.

        """
        for key, keydef in self._keymap.items():
            if isinstance(keydef, Keymap):
                k = keydef.lookup_command(command)
                if k is not None:
                    return (key,) + k
            else:
                if command in keydef:
                    return (key,)
        return None

    def keys(self):
        """Return the sequence of all valid key strings."""
        return self._keymap.keys()


class KeyHandler(object):
    """Class capable of translating key events into commands.

    The constructor registers `on_key_down` as the key handler, which translates
    key presses into commands and invokes their handlers.  A keymap is created
    from this instance's commands plus all of its guardians'.  When keys
    conflict, those closer to the current class take precedence.

    Intended to be mixed into classes that want to handle key events.

    """

    def __init__(self, widgets=None):
        """Initialize key handling for given widgets.

        Arguments:
          widgets: wx widget, or their sequence, for which key handling should
            be initialized.  If None, `self` is used as the widget.

        """
        if widgets is None:
            widgets = isinstance(self, wx.Window) and (self,) or ()
        self._handle_keys(*xtuple(widgets))
        self._wx_key = WxKey()
        self._prefix_key_sequence = []
        if not hasattr(self, 'keymap'):
            self.keymap = None
        self._current_keymap = self.keymap
        try:
            key_guardian = self.guardian()
            while not isinstance(key_guardian, KeyHandler):
                key_guardian = key_guardian.guardian()
        except Exception:
            key_guardian = None
        self._key_guardian = key_guardian

    def _handle_keys(self, *widgets):
        """Register `self.on_key_down` as key event handler for given `wx.Window` instances."""
        for widget in widgets:
            wx_callback(wx.EVT_KEY_DOWN, widget, self.on_key_down)

    def _maybe_invoke_command(self, key_commands):
        for command in key_commands:
            if command.handler is self and command.enabled:
                if __debug__:
                    log(DEBUG, 'Found command for the key:', command)
                command.invoke()
                return True
        else:
            guardian = self._key_guardian
            if guardian is None:
                if __debug__:
                    log(DEBUG, 'No guardian remaining.')
                return False
            else:
                if __debug__:
                    log(DEBUG, 'Passing on to guardian:', guardian)
                return guardian._maybe_invoke_command(key_commands)

    def _get_keymap(self):
        if self.keymap is None:
            guardian = self._key_guardian
            if guardian is None:
                gkeymap = pytis.form.app.keymap
            else:
                gkeymap = guardian._get_keymap()
            self.keymap = Keymap(gkeymap)
            if __debug__:
                log(DEBUG, 'Keymap created:', (self, self.keymap))
        return self.keymap

    def define_key(self, key, command):
        """Define a keyboard shortcut in this instance's keymap.

        The keymap may not be available at instance initialization time, so
        shortcuts cannot always be defined immediately.  This method ensures
        that the provided shortcuts will be applied sooner or later.

        Arguments are the same as in `Keymap.define_key`.

        """
        keymap = self._get_keymap()
        keymap.define_key(key, command)

    def on_key_down(self, event, dont_skip=False):
        """Process key event `event`.

        If there is a command bound to the given key in this instance, invoke
        its handler.  If there is no such command, or if the handler refuses to
        handle it, leave `event` for further processing.

        Arguments:
          event: wx key event.
          dont_skip (bool): If true, the event is not skipped even when it does
            not match any command.

        Returns:
          bool: True iff the event was successfully translated into a command.

        """
        if __debug__:
            log(DEBUG, 'Key event:', event)
        wk = self._wx_key
        if not wk.is_true_key(event):
            return
        app.echo('')
        if __debug__:
            log(DEBUG, 'Key event processed by:', str(self))
        guardian = self._key_guardian
        if ((self._current_keymap is None or
             not isinstance(pytis.form.last_user_event(), wx.KeyEvent))):
            self._current_keymap = self._get_keymap()
        if __debug__:
            log(DEBUG, 'Current keymap:', str(self._current_keymap))
        key = wk.event_key(event)
        keydef = self._current_keymap.lookup_key(key)
        if isinstance(keydef, Keymap):
            if __debug__:
                log(DEBUG, 'Prefix key:', keydef)
            self._prefix_key_sequence.append(key)
            app.echo(_("Prefix key: %s", '%s (%s)' %
                       (' '.join(self._prefix_key_sequence), ', '.join(keydef.keys()),)))
            self._current_keymap = keydef
            return True
        else:
            # Beware: wxWidgets does not always propagate events to parents.
            self._current_keymap = None
            self._prefix_key_sequence = []
            if keydef is not None:
                result = self._maybe_invoke_command(keydef)
                if result:
                    return result
            if guardian:
                if __debug__:
                    log(DEBUG, 'Keypress passed on to guardian:', guardian)
                return guardian.on_key_down(event, dont_skip)
            if dont_skip:
                if __debug__:
                    log(DEBUG, 'Keypress ignored')
            else:
                if __debug__:
                    log(DEBUG, 'Key event skipped')
                event.Skip()
        return False


class CallbackHandler(object):
    """Mixin class for elements that support registering and running callbacks.

    A class inheriting `CallbackHandler` gets `set_callback` and
    `_run_callback`.  `set_callback` is intended for users of the derived class
    and sets the function to be invoked for a particular action. `_run_callback`
    is intended for internal use in places where the callback should be invoked.

    The derived class must define constants with the `CALL_` prefix, whose
    values distinguish the different callback kinds.

    """
    def __init__(self):
        self._callbacks = {}

    def set_callback(self, kind, function):
        # This must be a standalone method (not just a constructor argument),
        # among other reasons due to cyclic callback dependencies in dual forms.
        """Set `function` for callback kind `kind`.

        If another function was previously set for callback kind `kind`, the
        previous setting is replaced.

        Arguments:
          kind (str): Callback kind, one of the class `CALL_*` constants.
          function: Function to be invoked.  The number and meaning of arguments
            is defined by the derived class and should be documented in its
            documentation.

        """
        assert kind[:5] == 'CALL_' and hasattr(self, kind), kind
        assert function is None or callable(function), function
        self._callbacks[kind] = function
        if __debug__:
            log(DEBUG, 'Callback registered:', (kind, function))

    def get_callback(self, kind):
        return self._callbacks.get(kind)

    def _run_callback(self, kind, *args, **kwargs):
        """Invoke the function registered for callback kind `kind`.

        If no function was registered for this callback kind via `set_callback`,
        do nothing and return False; otherwise return True.

        Arguments:
          kind (str): Callback kind, one of the class `CALL_*` constants.
          *args: Arguments passed to the callback.  The number and meaning of
            arguments is defined by the derived class and should be documented
            with the callback constant.
          **kwargs: Keyword arguments passed to the callback.

        """
        try:
            callback = self._callbacks[kind]
        except KeyError:
            return False
        if callback:
            if __debug__:
                log(DEBUG, 'Invoking callback:', (kind, callback))
            callback(*args, **kwargs)
            return True


# StatusBar tooltips use the SuperToolTip class, but it is not very
# customizable, thus the hacks below.

class ToolTipWindow(supertooltip.ToolTipWindow):

    def OnPaint(self, event):
        # The superclass is a mess - OnPaint is used (apart from
        # actually painting) also to compute the tooltip size.
        # Here we just need to enlarge the window vertically.
        result = super(ToolTipWindow, self).OnPaint(event)
        if event is None:
            return result[0], result[1] + 8

    def CalculateBestPosition(self, widget):
        size = self.GetSize()
        screen = wx.ClientDisplayRect()[2:]
        position = wx.GetMousePosition()
        if position.x + size.x > screen[0]:
            position.x -= size.x
        # Y position must be always above the pointer, otherwise the tooltip doesn't
        # show at all when it gets below the main application frame (which is always
        # the case for status bar tooltips).
        self.SetPosition((position.x, position.y - size.y))


supertooltip.ToolTipWindow = ToolTipWindow


class ToolTip(supertooltip.SuperToolTip):

    def __init__(self, window):
        super(ToolTip, self).__init__('')
        self.SetTarget(window)
        self.SetDropShadow(False)
        self.ApplyStyle("Yellow")
        self._label = None
        self._content = None

    def OnStartTimer(self):
        label = self._label
        content = self._content() if self._content else None
        if label is not None or content is not None:
            self.SetHeader(label or '')
            self.SetDrawHeaderLine(label is not None)
            self.SetMessage(content or '')
            super(ToolTip, self).OnStartTimer()

    def SetContent(self, label, content):
        # Here we rely on the fact, that this method is not called twice
        # for the same field.  Thus we know that the content has changed
        # (we are above a different field) and thus we need to hide the
        # old content (if shown) and restart timers.
        assert callable(content), content
        self._label = label
        self._content = content
        if self.GetTipWindow():
            self.OnEndTimer()
        if not self._startTimer.IsRunning():
            self._startTimer.Start(self._startDelayTime * 1000)


# Status bar

class StatusBar(object):
    """Main application frame status bar.

    The status bar is located at the bottom of the main application window and
    may be used to display global application status information in a set of
    dedicated fields.  The application defines the available status bar fields
    through the specification method `Application.status_fields`.

    """
    @pytis.api.implements(pytis.api.StatusField)
    class Field(pytis.api.APIImplementation):
        class _Timer(wx.Timer):
            def Notify(self):
                self.Stop()
            def Start(self, timeout):
                if self.IsRunning():
                    self.Stop()
                super(StatusBar.Field._Timer, self).Start(timeout, True)

        def __init__(self, sb, spec, index, count, on_size_change):
            self._sb = sb
            self._spec = spec
            self._index = index
            self._on_size_change = on_size_change
            self._timer = self._Timer() if spec.refresh_interval() else None
            self._text = ''
            self._icon = None
            self._tooltip = None
            self._bitmap = None
            width = dlg2px(sb, spec.width() * 4) if spec.width() is not None else None
            if width and index == count - 1:
                # Wx hack: Extend the last field to fit also the dragging triangle.
                width += 22
            self._width = self._min_width = width

        def provider(self):
            # type: () -> pytis.api.StatusField
            # TODO NOPY2: Remove this override, see 'pytis.api.APIImplementation'.
            return super(StatusBar.Field, self).provider()

        def _on_click(self, event):
            handler = self._spec.on_click()
            if handler:
                handler()

        def _update_text(self, text):
            self._text = text
            if text and self._icon:
                if self._spec.icon_position() == StatusField.ICON_LEFT:
                    text = '     ' + text
                else:
                    text += '      '
            if self._width is not None:
                # Adjust the field width to fit the new text (for fixed width
                # fields only).  The "fixed" fields don't change their width
                # as a percentage of the application frame width, but are not
                # completely fixed...
                width = max(self._sb.GetTextExtent(text)[0] + 8, self._min_width)
                if width != self._width:
                    self._width = width
                    self._on_size_change()
            self._sb.SetStatusText(text, self._index)

        def update_bitmap_position(self):
            if self._bitmap:
                position = self._spec.icon_position()
                rect = self._sb.GetFieldRect(self._index)
                if position == StatusField.ICON_LEFT:
                    x = rect.x + 4
                else:
                    x = rect.x + rect.width - 2 - self._bitmap.GetSize().width
                self._bitmap.SetPosition((x, rect.y + 4))

        @property
        def spec(self):
            return self._spec

        @property
        def width(self):
            return self._width

        @property
        def timer(self):
            return self._timer

        # Implementation of Public API 'pytis.api.StatusField'.

        def api_update(self, text=None, icon=None, tooltip=None):
            if not wx.IsMainThread():
                # Status updates may be invoked from non-GUI threads, such as
                # database notification callbacks (shared parameter change
                # callbacks).  wx/GTK calls are only safe from the main thread,
                # so marshal the update there to avoid a deadlock.
                wx.CallAfter(self.api_update, text=text, icon=icon, tooltip=tooltip)
                return
            self.api_text = text
            self.api_icon = icon
            self.api_tooltip = tooltip

        def api_refresh(self):
            refresh = self._spec.refresh()
            if refresh:
                status = refresh()
                if status is not None:
                    if not isinstance(status, (tuple, list)):
                        text, icon, tooltip = status, None, None
                    elif len(status) == 2:
                        text, icon, tooltip = status[0], status[1], None
                    else:
                        text, icon, tooltip = status
                    self.api_update(text, icon=icon, tooltip=tooltip)
                return True
            else:
                return False

        @property
        def api_text(self):
            return self._text

        @api_text.setter
        def api_text(self, text):
            # Prevent status bar blinking by checking against the current value.
            text = unistr(text or '')
            if text != self._text:
                self._update_text(text)

        @property
        def api_icon(self):
            return self._icon

        @api_icon.setter
        def api_icon(self, icon):
            if icon != self._icon:
                self._icon = icon
                if self._bitmap is not None:
                    self._bitmap.Destroy()
                if icon is not None:
                    # Make sure text padding is added to make space for the icon.
                    self._update_text(self._text)
                    bitmap = get_icon(icon, target=self._sb)
                    if bitmap:
                        self._bitmap = bmp = wx.StaticBitmap(self._sb, bitmap=bitmap)
                        wx_callback(wx.EVT_LEFT_DOWN, bmp, self._on_click)
                        self.update_bitmap_position()
                    else:
                        self._bitmap = None
                else:
                    self._bitmap = None

        @property
        def api_tooltip(self):
            tooltip = self._tooltip
            if callable(tooltip):
                tooltip = self._tooltip = tooltip()
            return tooltip

        @api_tooltip.setter
        def api_tooltip(self, tooltip):
            self._tooltip = tooltip


    def __init__(self, parent, fields):
        """Initialize the status bar.

        Arguments:
          parent: Parent wx.Window.
          fields (list): List of `pytis.presentation.StatusField` instances.

        """
        # Insert a dummy first field because wx uses the first field
        # internally and overwrites our contents unexpectedly.
        fields.insert(0, pytis.presentation.StatusField('__dummy__', width=0))
        self._sb = sb = wx.StatusBar(parent, -1)
        self._fields = [self.Field(sb, f, i, len(fields),
                                   on_size_change=self._on_field_size_change)
                        for i, f in enumerate(fields)]
        self._tooltip = ToolTip(sb)
        self._last_tooltip_field = None
        self._initial_refresh_called = False
        sb.SetOwnBackgroundColour(DEFAULT_WINDOW_BACKGROUND_COLOUR)
        sb.SetMinHeight(22)
        sb.SetFieldsCount(len(fields))
        SB_SUNKEN = 3  # This wx constant is missing in wx Python???
        sb.SetStatusStyles([SB_SUNKEN for f in fields])
        self._update_widths()
        parent.SetStatusBar(sb)
        wx_callback(wx.EVT_IDLE, sb, self._on_idle)
        wx_callback(wx.EVT_LEFT_DOWN, sb, self._on_click)
        wx_callback(wx.EVT_MOTION, sb, self._on_motion)
        wx_callback(wx.EVT_SIZE, sb, self._on_size)

    def _on_idle(self, event):
        for field in self._fields:
            interval = field.spec.refresh_interval()
            if interval:
                if field.timer.IsRunning():
                    continue
                field.timer.Start(interval)
            if interval == 0 and self._initial_refresh_called:
                continue
            field.api_refresh()
        self._initial_refresh_called = True

    def _on_click(self, event):
        field = self._field_on_position(event.GetX())
        if field:
            # Hide the tooltip (and prevent it from popping up again) as it would
            # otherwise overlap whatever the click handler displays, such as a popup menu.
            self._tooltip.DoHideNow()
            self._last_tooltip_field = None
            field._on_click(event)

    def _on_motion(self, event):
        field = self._field_on_position(event.GetX())
        if field and field != self._last_tooltip_field:
            self._last_tooltip_field = field
            self._tooltip.SetContent(
                field.spec.label(),
                lambda: field.api_tooltip or field.api_text or None
            )
        event.Skip()

    def _on_size(self, event):
        self._update_bitmap_positions()
        event.Skip()

    def _on_field_size_change(self):
        self._update_widths()
        self._update_bitmap_positions()

    def _field_on_position(self, x):
        for i, field in enumerate(self._fields):
            rect = self._sb.GetFieldRect(i)
            if x >= rect.x and x <= rect.x + rect.width:
                return field
        return None

    def _update_widths(self):
        self._sb.SetStatusWidths([-1 if f.width is None else f.width for f in self._fields])

    def _update_bitmap_positions(self):
        for field in self._fields:
            field.update_bitmap_position()

    @property
    def fields(self):
        # Don't expose the dummy field - see __init__().
        return self._fields[1:]


class InfoWindow(object):
    """Non-modal window for displaying textual information."""

    def __init__(self, title, text, format=TextFormat.PLAIN, parent=None, _name='info', **kwargs):
        """Display information window in a standalone frame.

        Arguments:
          title (str): Frame title.
          parent: Parent wx.Frame or None to use the main application frame.
          text: Passed to `wx_text_view` as `content`.
          format: Passed to `wx_text_view`.
          **kwargs: Additional arguments passed to `wx_text_view`.

        """
        frame = wx.Dialog(parent or pytis.form.app.GetTopWindow(), title=title, name=_name,
                          style=wx.DEFAULT_DIALOG_STYLE | wx.RESIZE_BORDER)
        # Temporarily use a modal dialog instead an ordinary frame to work
        # around the problem of closing a frame whose parent is a modal dialog
        # in StructuredTextField.preview().  Once that is sorted out, a
        # non-modal frame would be better.
        view = wx_text_view(frame, text, format, **kwargs)
        frame.SetSize(view.GetSize())
        frame.ShowModal()


class ProfileSelectorPopup(wx.ComboPopup):
    """Profile selection menu implemented using `wx.ListCtrl`.

    This class implements the `wx.ComboPopup` API and thus can be used as a
    popup selection of the `ProfileSelector` control, which is derived from
    `wx.ComboCtrl`.

    """
    def __init__(self):
        wx.ComboPopup.__init__(self)
        self._listctrl = None

    def _profile_item(self, event):
        """Return the list item and the profile index at the mouse position.

        Arguments:
          event (wx.MouseEvent): Mouse event determining the position.

        Returns:
          A pair (item, profile_index) where item is the index of the list
          item and profile_index is the index of the profile in the form's
          profiles, or (`None`, `None`) when there is no profile at the
          position (such as at a label of a profile group).

        """
        ctrl = self._listctrl
        item, flags = ctrl.HitTest(event.GetPosition())
        if item >= 0:
            profile_index = ctrl.GetItemData(item)
            if profile_index != -1:
                return item, profile_index
        return None, None

    def _on_motion(self, event):
        ctrl = self._listctrl
        item, profile_index = self._profile_item(event)
        if item is not None and not ctrl.IsSelected(item):
            ctrl.Select(item)

    def _on_left_down(self, event):
        # The profile is determined by the click position rather than by the
        # item highlighted by '_on_motion()', because the popup doesn't always
        # receive the mouse motion events (seen on macOS).  It must be done
        # before dismissing the popup, which removes the list items.
        item, profile_index = self._profile_item(event)
        self.Dismiss()
        if profile_index is not None:
            profile = self._current_form.profiles()[profile_index]
            self._current_form.apply_profile(profile_id=profile.id())

    def _append_label(self, label, toplevel=True):
        ctrl = self._listctrl
        i = ctrl.GetItemCount()
        ctrl.InsertItem(i, label)
        ctrl.SetItemBackgroundColour(i, wx.Colour(60, 60, 60) if darkmode
                                     else wx.Colour(225, 225, 225))
        if toplevel:
            ctrl.SetItemFont(i, wx.Font(ctrl.GetFont().GetPointSize(),
                                        wx.FONTFAMILY_DEFAULT, wx.FONTSTYLE_NORMAL,
                                        wx.FONTWEIGHT_BOLD))
        ctrl.SetItemData(i, -1)

    def _append_profile(self, profile, index, select=False, indent='', initial=False):
        ctrl = self._listctrl
        title = indent + profile.title()
        if profile.errors():
            title += ' ' + _("(invalid)")
        i = ctrl.GetItemCount()
        ctrl.InsertItem(i, title)
        ctrl.SetItemData(i, index)
        if initial:
            # 0 is the star icon index in the image list created by ctrl.AssignImageList() below.
            ctrl.SetItemImage(i, 0)
        if select:
            ctrl.Select(i)

    # The following methods implement the ComboPopup API.

    def Create(self, parent):
        # Create the popup child control. Return True for success.
        self._listctrl = ctrl = wx.ListCtrl(parent, style=(wx.LC_REPORT | wx.LC_SINGLE_SEL |
                                                           wx.SIMPLE_BORDER | wx.LC_NO_HEADER))
        ctrl.InsertColumn(0, 'profile')
        ctrl.Bind(wx.EVT_LEFT_DOWN, self._on_left_down)
        ctrl.Bind(wx.EVT_MOTION, self._on_motion)
        images = wx.ImageList(16, 16)
        images.Add(get_icon('star'))
        ctrl.AssignImageList(images, wx.IMAGE_LIST_SMALL)
        return True

    def GetControl(self):
        # Return the widget that is to be used for the popup.
        return self._listctrl

    def GetAdjustedSize(self, minWidth, prefHeight, maxHeight):
        # Called just prior to displaying the popup.
        # Fill menu items before each popup and delete them on dismiss to
        # avoid having to update the menu during form profile list update.
        self._current_form = form = pytis.form.app.current_form()
        profiles = form.profiles()
        current = form.current_profile()
        initial = form.initial_profile()

        def append_system_profiles(items, level=0):
            indent = 3 * level * ' '
            for item in items:
                if isinstance(item, pytis.presentation.Profile):
                    profile = find(item.id(), profiles, key=lambda p: p.id())
                    self._append_profile(profile, profiles.index(profile), profile is current,
                                         indent=indent, initial=profile is initial)
                else:
                    self._append_label(indent + item.title(), False)
                    append_system_profiles(item.items(), level=level + 1)
        self._append_label(_("System Profiles"))
        # Default profile is always the first in form.profiles().
        self._append_profile(profiles[0], 0, profiles[0] is current, initial=profiles[0] is initial)
        append_system_profiles(form.view().profiles())
        self._append_label(_("User Profiles"))
        for i, profile in enumerate(profiles):
            if profile.id().startswith(FormProfileManager.USER_PROFILE_PREFIX):
                self._append_profile(profile, i, profile is current, initial=profile is initial)
        ctrl = self._listctrl
        ctrl.SetColumnWidth(0, minWidth)
        ctrl.SetSize((1000, 3000))  # Needed for GetViewRect to work consistently.
        width, height = ctrl.GetViewRect()[2:]
        return wx.Size(max(width - 1, minWidth), min(height - 1, maxHeight))

    def SetStringValue(self, value):
        # Called just prior to displaying the popup, but after GetAdjustedSize.
        # As it is more practical to select the current item there, we don't
        # need to do anything here.
        pass

    def GetStringValue(self):
        # Return a string representation of the current item.
        selected = self._listctrl.GetFirstSelected()
        if selected != -1:
            return self._listctrl.GetItemText(selected)
        else:
            return ''

    def OnPopup(self):
        # Called immediately after the popup is shown.
        wx.ComboPopup.OnPopup(self)

    def OnDismiss(self):
        # Called when popup is dismissed.
        ctrl = self._listctrl
        wx.ComboPopup.OnDismiss(self)
        ctrl.Select(wx.NOT_FOUND)
        ctrl.DeleteAllItems()


class ProfileSelector(wx.ComboCtrl, CommandHandler):
    """Toolbar control for form profile selection and management.

    Only the width of the `size` passed to the constructor is used.  The
    height is the natural height of the control on the current platform,
    which differs a lot between platforms, themes and wx versions.

    """

    def __init__(self, parent, command, size):
        wx.ComboCtrl.__init__(self, parent, style=wx.TE_PROCESS_ENTER, size=(size[0], -1))
        self._popup = ProfileSelectorPopup()
        self.SetPopupControl(self._popup)
        self._on_enter_invoke = None
        # Avoid repeated command instance creation in _on_ui_event()
        self._cmd = Command(pytis.form.LookupForm.update_profile)
        # SetButtonPosition works around incorrect initial text control sizing in
        # codebook form, which starts with size 10x35 and resizes to the correct
        # size only after resizing the parent Dialog manually.  The button
        # height matches the control height to keep them aligned (macOS draws
        # the native button by its own size regardless) and the width is
        # proportional to the height.
        height = self.GetSize().height
        self.SetButtonPosition(width=max(20, height * 3 // 4), height=height)
        ctrl = self.GetTextCtrl()
        ctrl.SetEditable(False)
        wx_callback(wx.EVT_UPDATE_UI, self, self._on_ui_event)
        wx_callback(wx.EVT_RIGHT_DOWN, self, self._on_context_menu)
        wx_callback(wx.EVT_RIGHT_DOWN, ctrl, self._on_context_menu)
        # EVT_TEXT_ENTER is not emitted on macOS, see _on_key_down().
        wx_callback(wx.EVT_TEXT_ENTER, ctrl, self._on_enter)
        wx_callback(wx.EVT_KEY_DOWN, self, self._on_key_down)
        wx_callback(wx.EVT_KEY_DOWN, ctrl, self._on_key_down)
        # TODO: Add button for context menu invocation.

    def _on_ui_event(self, event):
        ctrl = self.GetTextCtrl()
        if pytis.form.app.top_window() is None:
            event.Enable(False)
            if ctrl.GetValue() != '':
                ctrl.SetValue('')
        else:
            event.Enable(True)
            if not ctrl.IsEditable() and app.form:
                current_profile = app.form.profile
                if current_profile and ctrl.GetValue() != current_profile.title():
                    ctrl.SetValue(current_profile.title())
            if self._cmd.enabled:
                # Indicate changed profile by color (update is enabled for changed profiles).
                color = wx.Colour(255 if darkmode else 200, 0, 0)
            else:
                color = wx.Colour(255, 255, 255) if darkmode else wx.Colour(0, 0, 0)
            ctrl.SetForegroundColour(color)

    def _on_context_menu(self, event):
        menu = (
            MenuItem(_("Save current profile settings"),
                     command=Command(pytis.form.LookupForm.update_profile),
                     help=_("Update the saved profile according to the current form setup.")),
            MenuItem(_("Duplicate current profile"),
                     command=Command(self.duplicate_profile),
                     help=_("Create a new profile according to the current form setup.")),
            MenuItem(_("Rename current profile"),
                     command=Command(self.rename_profile),
                     help=_("Change the name of the current profile and save it.")),
            MenuItem(_("Delete current profile"),
                     command=Command(pytis.form.LookupForm.delete_profile),
                     help=_("Delete the selected saved profile.")),
            MenuItem(_("Use this profile automatically on form startup"),
                     command=Command(pytis.form.LookupForm.set_initial_profile),
                     help=_("Automatically switch to this profile "
                            "when this form is opened next time.")),
            MenuSeparator(),
            MenuItem(_("Restore to previously saved form settings"),
                     command=Command(pytis.form.LookupForm.reload_profile),
                     help=_("Discard changes in form settings since the profile was last saved.")),
            MenuItem(_("Restore to default form settings"),
                     command=Command(pytis.form.LookupForm.reset_profile),
                     help=_("Discard all user changes in form settings.")),
            MenuItem(_("Export user profiles to file"),
                     command=Command(pytis.form.LookupForm.export_profiles),
                     help=_("Export user defined form profiles to a file.")),
            MenuItem(_("Import profiles from file"),
                     command=Command(pytis.form.LookupForm.import_profiles),
                     help=_("Import form profiles from a file.")),
        )
        pytis.form.app.popup_menu(self, menu)

    def _begin_edit_profile_title(self):
        def focus():
            ctrl.SetFocus()
            ctrl.SelectAll()
        ctrl = self.GetTextCtrl()
        ctrl.SetEditable(True)
        # The editing is started from the context menu, which returns the focus
        # to the previously focused window when closed, so focus the control
        # only after that.
        wx.CallAfter(focus)
        app.echo(_("Enter the profile name and press ENTER when done."))

    @Command.define
    def duplicate_profile(self):
        self._begin_edit_profile_title()
        self._on_enter_invoke = pytis.form.LookupForm.save_new_profile

    @Command.define
    def rename_profile(self):
        self._begin_edit_profile_title()
        self._on_enter_invoke = pytis.form.LookupForm.rename_profile

    def _can_rename_profile(self):
        return Command(pytis.form.LookupForm.rename_profile, title=self.GetValue()).enabled

    def _end_edit_profile_title(self):
        """Finish the profile title editing and return the command method to invoke.

        The control displays the title of the current profile again afterwards
        (see `_on_ui_event`), so the edited title is not mistaken for the title
        of a profile when the editing is cancelled.

        Returns:
          The command method to be invoked with the edited title or `None`
          when no title editing is in progress.

        """
        command_method = self._on_enter_invoke
        self._on_enter_invoke = None
        self.GetTextCtrl().SetEditable(False)
        return command_method

    def _on_enter(self, event):
        command_method = self._end_edit_profile_title()
        if command_method:
            Command(command_method, title=self.GetValue()).invoke()
        else:
            event.Skip()

    def _on_key_down(self, event):
        code = event.GetKeyCode()
        if code in (wx.WXK_RETURN, wx.WXK_NUMPAD_ENTER) and self._on_enter_invoke:
            # EVT_TEXT_ENTER is not emitted on macOS, so the key is handled
            # here.  Not skipping the event avoids EVT_TEXT_ENTER elsewhere.
            self._on_enter(event)
            return
        event.Skip()
        if code in (wx.WXK_ESCAPE, wx.WXK_TAB, wx.WXK_RETURN, wx.WXK_NUMPAD_ENTER):
            # Cancel the title editing (if in progress) and return to the form.
            self._end_edit_profile_title()
            form = pytis.form.app.current_form()
            if form:
                form.focus()


class TextHeadingSelector(wx.Choice):
    """Toolbar control for structured text heading level selection."""
    _CHOICES = (_("Regular text"),) + tuple(_("Heading level {}").format(i + 1) for i in range(6))

    def __init__(self, parent, command, size=None):
        self._command = command
        wx.Choice.__init__(self, parent, choices=self._CHOICES, size=size or wx.DefaultSize)
        wx_callback(wx.EVT_UPDATE_UI, self, self._on_ui_event)
        wx_callback(wx.EVT_CHOICE, self, self._on_selection)

    def _on_ui_event(self, event):
        if self._command.enabled:
            event.Enable(True)
            self.SetSelection(self._command.handler.current_heading_level())
        else:
            event.Enable(False)

    def _on_selection(self, event):
        self._command.handler.heading(level=event.GetSelection())


class FormStateToolbarControl(wx.BitmapButton):
    """Special toolbar control for form commands with current state indication.

    A custom toolbar control indicating the current form state by changing the
    visible icon.  Available icons are defined by `_ICONS` and the currently
    displayed icon is returned by `_current_icon_index`.

    """

    _ICONS = ()
    """Sequence of all possible icons as values for the first argument to `get_icon`."""

    def __init__(self, parent, command, size=None):
        self._toolbar = parent
        self._command = command
        self._bitmaps = [get_icon(icon, type='toolbar', target=parent) or
                         get_icon(wx.ART_ERROR, type='toolbar', target=parent)
                         for icon in self._ICONS]
        self._current_bitmap = self._bitmaps[0]
        wx.BitmapButton.__init__(self, parent, -1, self._current_bitmap,
                                 size=size or wx.DefaultSize,
                                 style=wx.BU_EXACTFIT | wx.NO_BORDER)
        wx_callback(wx.EVT_BUTTON, self, self._on_click)
        wx_callback(wx.EVT_UPDATE_UI, self, self._on_update_ui)

    def _on_click(self, event):
        self._command.invoke()

    def _on_update_ui(self, event):
        if self._command.enabled:
            event.Enable(True)
            form = pytis.form.app.current_form(inner=False)
            new_bitmap = self._bitmaps[self._current_icon_index(form)]
            if self._current_bitmap != new_bitmap:
                self._current_bitmap = new_bitmap
                self.SetBitmapLabel(new_bitmap)
                self._toolbar.Realize()
        else:
            event.Enable(False)

    def _current_icon_index(self, form):
        """Implement this method to return the index of the active icon in `_ICONS`."""
        pass


class DualFormSwitcher(FormStateToolbarControl):
    """Special toolbar control for `pytis.form.DualForm`.other_form.

    The current icon indicates whether the current form is the main form or the
    side form and takes the dual form split mode into account.

    """
    _ICONS = ('dual-form-active-up',
              'dual-form-active-down',
              'dual-form-active-left',
              'dual-form-active-right',)

    def _current_icon_index(self, form):
        if form.active_form() == form.main_form():
            i = 0
        else:
            i = 1
        if form.is_vertical():
            i += 2
        return i


class DualFormResplitter(FormStateToolbarControl):
    """Special toolbar control for `pytis.form.DualForm`.resplit.

    The current icon indicates whether the form is currently split vertically or
    horizontally.

    """

    _ICONS = ('dual-form-split-horizontally',
              'dual-form-split-vertically',)

    def _current_icon_index(self, form):
        if form.is_vertical():
            return 0
        else:
            return 1


class KeyboardSwitcher(wx.BitmapButton, CommandHandler):
    """Special toolbar control for keyboard layout switching and indication."""

    def __init__(self, parent, command, size=None):
        self._toolbar = parent
        layouts = pytis.config.keyboard_layouts
        self._bitmaps = dict([(icon, get_icon(icon, type='toolbar', target=parent) or
                               get_icon(wx.ART_ERROR, type='toolbar', target=parent))
                              for title, icon, command in layouts])
        self._menu = [MenuItem(title, command=Command(self.switch_layout, system_command, icon))
                      for title, icon, system_command in layouts]
        layout = find(pytis.config.initial_keyboard_layout, layouts, lambda x: x[2]) or layouts[0]
        icon, system_command = layout[1:]
        os.system(system_command)
        wx.BitmapButton.__init__(self, parent, -1, self._bitmaps[icon],
                                 size=size or wx.DefaultSize,
                                 style=wx.BU_EXACTFIT | wx.NO_BORDER)
        wx_callback(wx.EVT_BUTTON, self, self._on_click)

    def _on_click(self, event):
        pytis.form.app.popup_menu(self._toolbar, self._menu)

    @Command.define
    def switch_layout(self, system_command, icon):
        os.system(system_command)
        pytis.config.initial_keyboard_layout = system_command
        self.SetBitmapLabel(self._bitmaps[icon])
        self._toolbar.Realize()


class LocationBar(wx.TextCtrl):
    """Toolbar control for browser location display and entry.

    The text entered into an editable control is passed to `Browser.enter_uri()`.

    """

    def __init__(self, parent, command, editable=True, size=None):
        self._toolbar = parent
        self._command = command
        wx.TextCtrl.__init__(self, parent, -1, size=size or wx.DefaultSize,
                             style=wx.TE_PROCESS_ENTER, name='location-bar')
        self.SetEditable(editable)
        wx_callback(wx.EVT_UPDATE_UI, self, self._on_update_ui)
        browser = command.handler
        if editable:
            wx_callback(wx.EVT_TEXT_ENTER, self, self._on_enter)
            wx_callback(wx.EVT_KEY_DOWN, self, browser.on_key_down)
            wx_accessible_name(self, _("Address of the help page"))
            browser.set_location_bar(self)
        else:
            from .inputfield import InputField
            self.SetOwnBackgroundColour(InputField.DISABLED_FIELD_BACKGROUND_COLOR)
            self.Refresh()
        browser.set_callback(browser.CALL_URI_CHANGED, self.SetValue)

    def _on_update_ui(self, event):
        event.Enable(self._command.enabled)

    def _on_enter(self, event):
        self._command.handler.enter_uri(self.GetValue())


class SearchBar(wx.TextCtrl):
    """Toolbar control for entering the text to search in all pages of a browser."""

    def __init__(self, parent, command, size=None):
        self._command = command
        wx.TextCtrl.__init__(self, parent, -1, size=size or wx.DefaultSize,
                             style=wx.TE_PROCESS_ENTER, name='search-bar')
        self.SetHint(_("Search in help"))
        wx_callback(wx.EVT_TEXT_ENTER, self, self._on_enter)
        wx_callback(wx.EVT_KEY_DOWN, self, command.handler.on_key_down)
        command.handler.set_search_bar(self)

    def _on_enter(self, event):
        text = self.GetValue().strip()
        if text:
            self._command.handler.search(text)


@pytis.api.implements(pytis.api.Browser)
class Browser(wx.Panel, CommandHandler, CallbackHandler, KeyHandler, pytis.api.APIImplementation):
    """Web Browser widget.

    The widget can be embedded into other wx widgets as an ordinary wx.Panel.
    The public methods may be used then to manipulate the browser content.

    """

    CALL_TITLE_CHANGED = 'CALL_TITLE_CHANGED'
    """Callback called when the document title changes (called with the title as the argument)."""
    CALL_URI_CHANGED = 'CALL_URI_CHANGED'
    """Callback called when the current URI changes (called with the uri as the argument)."""

    _COPY_LINK_SCRIPT = """(function () {
        if (window.lcg && lcg.copy_to_clipboard && window.pytis_copy_link) {
            const copy_to_clipboard = lcg.copy_to_clipboard
            lcg.copy_to_clipboard = function (text) {
                if (!text.startsWith('help:')) {
                    return copy_to_clipboard(text)
                }
                window.pytis_copy_link.postMessage(text)
                return Promise.resolve()
            }
        }
    })()"""
    # Make the buttons copying links to help sections (see the argument
    # 'section_links' of 'lcg.HtmlExporter') use 'copy_to_clipboard()'.  The
    # web view may not have access to the clipboard of the user, such as when
    # the application runs remotely.

    class ResourceServer(socketserver.TCPServer):
        """HTTP server to handle external resources for the current browser document.

        An instance of HTTP server is run for each browser instance.  The server
        runs in a separate thread and is shut down when the browser is
        deallocated (see `Browser.__del__`).  Its purpose is to serve external
        resources (images, scripts, css, ...) for the current document loaded
        within the browser.  The resources are part of the `lcg.Content`
        instance when the document is loaded through `Browser.load_content` or
        may be passed separately through the `resource_provider` argument when
        the document is loaded through `Browser.load_html`. Resources are not
        handled when a document is loaded through `Browser.load_uri` as it is
        assumed that network document resources are loaded through their network
        URIs.

        Note, it would seem reasonable to load resources through a custom scheme
        handler derived from `wx.html2.WebViewHandler` (registered by
        `wx.html2.WebView.RegisterHandler`), but it is not the best fit, because
        wx uses a single global handler instance shared by all webview
        instances.  This complicates our use case because we keep a separate set
        of resources for every loaded document so we need a separate handler for
        each browser instance.

        Moreover, wx on GTK (seen in the sources of wxWidgets 3.2.9) registers
        a scheme for the whole application, but keeps a pointer to the webview
        which registered it first and uses it for the requests of all others.
        So the requests would access a destroyed object once the first browser
        is closed.  The same applies to serving the 'help:' pages this way.

        """
        def __init__(self):
            self._resource_provider = None
            socketserver.TCPServer.__init__(self, ('', 0), Browser.ResourceHandler)

        def load_resources(self, resource_provider):
            """Make resources of given `lcg.ResourceProvider` available on the server.

            Use given `lcg.ResourceProvider` instance as the source of currently
            available resources for the related browser instance.

            The browser should call this method after every document load. This
            allows the server to serve the related resources included within the
            LCG document.  Pass None to unload.

            """
            self._resource_provider = resource_provider

        def find_resource(self, uri):
            """Return the `lcg.Resource` instance for given URI.

            Searches the resources of the `lcg.ResourceProvider` instance most
            recently loaded using `load_resources`.

            Returns None when there is no matching resource.

            """
            if self._resource_provider:
                # Try searching the existing resources by URI first.
                for resource in self._resource_provider.resources():
                    if resource.filename() == uri:
                        return resource
                    if isinstance(resource, lcg.Image):
                        thumbnail = resource.thumbnail()
                        if thumbnail and thumbnail.filename() == uri:
                            return thumbnail
                # If URI doesn't match any existing resource, try locating the
                # resource using the standard resource provider's algorithm
                # (including searching resource directories).
                return self._resource_provider.resource(uri)
            return None


    class ResourceHandler(http.server.SimpleHTTPRequestHandler):

        def do_GET(self):
            uri = self.path
            if uri != '/favicon.ico':
                resource = self.server.find_resource(uri[1:])
                if resource:
                    mime_type, encoding = mimetypes.guess_type(uri)
                    path = resource.src_file()
                    if path:
                        return self._send_data(mime_type, open(path, 'rb'))
                    content = resource.get()
                    if content:
                        return self._send_data(mime_type, io.BytesIO(content))
            self.send_error(404, 'Not found: %s' % uri)

        def _send_data(self, mime_type, f):
            with f:
                self.send_response(200)
                self.send_header("Content-type", mime_type or 'application/octet-stream')
                self.end_headers()
                while True:
                    # Read the file in 0.5MB chunks.
                    data = f.read(524288)
                    if not data:
                        break
                    self.wfile.write(data)

    class Exporter(lcg.StyledHtmlExporter, lcg.HtmlExporter):

        _STYLESHEETS = None
        """Style sheet file names or None to use 'pytis.util.default_stylesheets()'."""

        def __init__(self, *args, **kwargs):
            self._resource_base_uri = kwargs.pop('resource_base_uri')
            self._default_stylesheets = kwargs['styles'] = (
                self._STYLESHEETS if self._STYLESHEETS is not None
                else pytis.util.default_stylesheets()
            )
            super(Browser.Exporter, self).__init__(*args, **kwargs)

        def _stylesheets(self, context):
            # Put the default styles first so that the style sheets assigned
            # to the content may override them.
            return sorted(super(Browser.Exporter, self)._stylesheets(context),
                          key=lambda s: s.filename() not in self._default_stylesheets)

        def _uri_resource(self, context, resource):
            return resource.uri() or self._resource_base_uri + resource.filename()

    def __init__(self, parent, guardian=None, searchable=False, search_uri=None,
                 track_history=False, editable_location=False):
        """Arguments:

          parent (wx.Window): Parent window.
          guardian (Optional[KeyHandler]): Handles the keys and commands not
            handled by the browser.
          searchable (bool): If true, the user may search for text in the
            displayed page (the panel displayed by the command 'find()').
          search_uri (Optional[Callable[[str], str]]): Function returning the
            URI of the page with the results of searching for given text in all
            pages.  The toolbar contains a field for searching when given.
          track_history (bool): If true, the commands 'go_back()' and
            'go_forward()' load the visited pages again by their URIs instead
            of using the history of the web view.  The web view doesn't include
            the pages of the scheme 'help:' in its history, as it gets them as
            HTML strings.  Only useful when all displayed pages have an URI.
          editable_location (bool): If true, the user may enter the address of
            a help page into the location field of the toolbar.  Only the
            scheme 'help:' is accepted, see 'enter_uri()'.

        """
        wx.Panel.__init__(self, parent)
        CallbackHandler.__init__(self)
        self._searchable = searchable
        self._search_uri = search_uri
        self._search_bar = None
        self._editable_location = editable_location
        self._location_bar = None
        self._history = [] if track_history else None
        self._history_position = -1
        self._find_panel = None
        self._reload = None
        self._restrict_navigation = None
        self._on_navigation = None
        self._loading = False
        self._requested_uri = None
        self._document_uri = None
        self._guardian = guardian
        self._webview = webview = wx.html2.WebView.New(self)
        sizer = wx.BoxSizer(wx.VERTICAL)
        sizer.Add(webview, 1, wx.EXPAND)
        self.SetSizer(sizer)
        self._custom_scheme_handlers = {
            'help': self._help_handler,
            'form': self._form_handler,
            'call': self._call_handler,
        }
        self._exporter_instance = {}
        wx_callback(wx.html2.EVT_WEBVIEW_NAVIGATING, webview, self._on_navigating)
        wx_callback(wx.html2.EVT_WEBVIEW_NAVIGATED, webview, self._on_navigated)
        wx_callback(wx.html2.EVT_WEBVIEW_LOADED, webview, self._on_loaded)
        wx_callback(wx.html2.EVT_WEBVIEW_ERROR, webview, self._on_error)
        wx_callback(wx.html2.EVT_WEBVIEW_TITLE_CHANGED, webview, self._on_title_changed)
        # TODO NOPY2: Older wxPython doesn't support messages from scripts.  The
        # shortcuts only work there when the web view passes the keys to wx.
        if hasattr(webview, 'AddScriptMessageHandler'):
            if searchable:
                # See 'pytis-find.js'.
                webview.AddScriptMessageHandler('pytis_find_command')
            # See '_COPY_LINK_SCRIPT'.
            webview.AddScriptMessageHandler('pytis_copy_link')
            wx_callback(wx.html2.EVT_WEBVIEW_SCRIPT_MESSAGE_RECEIVED, webview,
                        self._on_script_message)
        self.Bind(wx.EVT_WINDOW_DESTROY, self._on_destroy)
        KeyHandler.__init__(self, webview)
        if searchable:
            # The same keys are handled in 'pytis-find.js'.
            self.define_key('Ctrl-f', Command(self.find))
            self.define_key('F3', Command(self.find_next))
            self.define_key('Shift-F3', Command(self.find_next, back=True))
            self.define_key('Escape', Command(self.close_find))
            self.define_key('Ctrl-Shift-f', Command(self.focus_search))
        if editable_location:
            self.define_key('Ctrl-l', Command(self.focus_location))
        self._resource_server = server = self.ResourceServer()
        # TODO NOPY2: Pass daemon=True as Thread constructor argument.
        thread = threading.Thread(target=server.serve_forever)
        thread.daemon = True
        thread.start()
        self._navigation_timeout = time.time()

    def _on_destroy(self, event):
        self._resource_server.shutdown()
        self._resource_server.socket.close()
        event.Skip()

    def _exporter(self, exporter_class):
        try:
            exporter = self._exporter_instance[exporter_class]
        except KeyError:
            exporter = self._exporter_instance[exporter_class] = exporter_class(
                resource_base_uri=('http://localhost:%d/' %
                                   self._resource_server.socket.getsockname()[1]),
                # SVG plots don't display well in the embedded browser.  LinePlot doesn't
                # display grid and constant plot lines, even though the same SVG displays
                # well in ordinary browsers.  Thus we rather convert SVG to PNG.
                allow_svg=False,
                translations=pytis.util.translation_path(),
            )
        return exporter

    def _on_loaded(self, event):
        busy_cursor(False)
        if self._searchable:
            self._load_find_script()
        uri = event.GetURL()
        if uri.startswith('help:'):
            self._webview.RunScript(self._COPY_LINK_SCRIPT)
        if self._unescape_anchor(uri) != uri:
            # The browser doesn't recognize an escaped anchor itself.
            self._scroll_to_anchor(self._unescape_anchor(uri).split('#')[1])
        app.echo(_("Document loaded."))

    def _on_error(self, event):
        busy_cursor(False)
        log(OPERATIONAL, "Failed loading '%s':" % event.GetURL(), event.GetString())
        app.echo(_("Loading document failed."))

    def _on_title_changed(self, event):
        self._run_callback(self.CALL_TITLE_CHANGED, self._webview.GetCurrentTitle())

    def _on_navigated(self, event):
        uri = event.GetURL()
        self._run_callback(self.CALL_URI_CHANGED, self._unescape_anchor(uri))
        if uri.split(':')[0] not in self._custom_scheme_handlers:
            self._add_to_history(uri)

    def _add_to_history(self, uri):
        # The current URI is loaded again by 'reload()', 'go_back()' and 'go_forward()'.
        if (self._history is not None and uri != 'about:blank'
                and self._history[self._history_position:][:1] != [uri]):
            self._history_position += 1
            self._history[self._history_position:] = [uri]

    def _on_navigating(self, event):
        uri = event.GetURL()
        if uri == 'about:blank':
            # The initial empty document of a newly created browser.  It is not
            # navigation, so it must not consume the '_loading' exemption below
            # (the event may be fired after the application starts loading its
            # own document, which would then be treated as further navigation).
            event.Skip()
            return
        uri = self._unescape_anchor(uri)
        # The event of the document which we are loading ourselves is not
        # navigation within the current page, even though the browser may
        # already report the URI of the new document as the current one.
        anchor = self._local_anchor(uri) if not self._loading or uri.startswith('#') else None
        if anchor is not None:
            # Run the script only after the navigation event is processed.  The
            # navigation may come from a script (see '_local_anchor()'), which
            # doesn't let another script run until it finishes.
            wx.CallAfter(self._scroll_to_anchor, anchor)
            event.Veto()
            return
        # The navigation timeout hack below prevents endless navigation loop when
        # EVT_WEBVIEW_NAVIGATING is fired again after SetPage() is called within
        # the handler.  This started to happen with some recent wxPython versions,
        # probably 4.1.
        # The event may also come later than the timeout, so the document being
        # loaded by 'load_html()' is recognized by its URI too.
        if (':' in uri and not (self._loading and uri == self._document_uri)
                and (uri != self._unescape_anchor(self._webview.GetCurrentURL())
                     or time.time() > self._navigation_timeout)):
            # TODO: It would seem nice to implement custom schemes using wx.WebView
            # scheme handlers (WebView.RegisterHandler()), but they don't allow
            # handling the action without actually loading some content into the
            # browser (which we need in form: and call: handlers).
            scheme, path, kwargs = self._parse_uri(uri)
            if scheme in self._custom_scheme_handlers:
                if self._custom_scheme_allowed(uri):
                    handler = self._custom_scheme_handlers[scheme]
                    if scheme == 'help':
                        # The query is a part of the page identification.
                        kwargs = {}
                    handler(uri, path, **kwargs)
                    self._navigation_timeout = time.time() + 0.1
                else:
                    # These schemes don't navigate -- they run application
                    # actions (open a form, call a procedure) -- so a page
                    # loaded from a remote URI must not reach into the
                    # application through them.
                    app.echo(_("Application URI denied in remote content: %s") % uri,
                             kind='error')
                    log(OPERATIONAL, "Custom scheme denied in remote content:", uri)
                event.Veto()
                return
        if self._loading:
            # Both 'restrict_navigation' and 'on_navigation' apply to further
            # navigation, not to the document which we are loading ourselves.
            # The very first event after 'load_uri'/'load_html' belongs to that
            # load (a redirect which may follow is already further navigation).
            # We can not compare the URI, because the browser may normalize it.
            self._loading = False
            allowed = True
        else:
            if self._on_navigation:
                result = self._on_navigation(uri)
                if result is not None and result is not True:
                    event.Veto()
                    if callable(result):
                        # Perform the returned action only after the navigation
                        # event is processed.  It may take long or open dialogs,
                        # which must not happen while the browser decides about
                        # the navigation (the same reason as in '_form_handler').
                        wx.CallAfter(result)
                    return
            allowed = self._navigation_allowed(uri)
        if not allowed:
            app.echo(_("External URL navigation denied: %s") % uri, kind='error')
            log(OPERATIONAL, "Restricted to :", self._restrict_navigation)
            event.Veto()
        elif uri != 'about:blank':
            self._reload = None
        event.Skip()

    def _custom_scheme_allowed(self, target_uri):
        """Return true if the custom URI schemes may be honored for 'target_uri'.

        'target_uri' is the target of the navigation which is about to happen.
        The custom schemes run application actions instead of navigating, so
        they are only honored when the navigation was initiated by the
        application: either from a document which the application produced
        itself ('_requested_uri' is None), or when 'target_uri' is the URI
        which the application itself passed to 'load_uri' (this is how the help
        browser loads 'help:' URIs).

        """
        return self._requested_uri is None or target_uri == self._requested_uri

    def _navigation_allowed(self, uri):
        """Return true if navigation to 'uri' is allowed by 'restrict_navigation'."""
        restrict = self._restrict_navigation
        if restrict is None or uri.startswith('about:'):
            return True
        if callable(restrict):
            return restrict(uri)
        return uri.startswith(restrict)

    def _help_handler(self, uri, path, **kwargs):
        from pytis.help import help_page, HelpExporter
        # The navigation policy belongs to the document it was set for, so the
        # help document gets the default one (no restriction, no hook).  Keeping
        # the previous policy would apply a restriction derived from a different
        # document -- external links in help pages would stop working when help
        # is displayed within a restricted form.
        self.load_content(help_page(uri), base_uri=uri, exporter_class=HelpExporter)
        self._add_to_history(uri)

    def _form_handler(self, uri, path, **kwargs):
        view_spec = pytis.config.resolver.get(path, 'view_spec')
        if view_spec.bindings():
            cls = pytis.form.MultiBrowseDualForm
        else:
            cls = pytis.form.BrowseForm
        # Call outside current event handler.  Otherwise wx events emitted during form
        # initialization (such as wx.aui.EVT_AUINOTEBOOK_PAGE_CHANGED) will be suppressed.
        wx.CallAfter(pytis.form.run_form, cls, path, **kwargs)

    def _call_handler(self, uri, path, **kwargs):
        try:
            module_name, proc_name = path.rsplit('.', 1)
            module = __import__(module_name)
            for component in module_name.split('.')[1:]:
                module = getattr(module, component)
            proc = getattr(module, proc_name)
            if not isinstance(proc, pytis.presentation.HelpProc):
                raise ProgramError("Unable to call '%s' from help. "
                                   "Use the 'pytis.presentation.help_proc' decorator!" % uri[5:])
            wx.CallAfter(proc, **kwargs)  # Call through CallAfter for the same reason as above.
        except Exception:
            top_level_exception()

    def _scroll_to_anchor(self, anchor):
        # The anchor may come from the user or a remote page, so it must not
        # break out of the JavaScript string.
        import urllib.parse
        self._webview.RunScript("var x = document.getElementById(%s); "
                                "if (x) { x.scrollIntoView() };" %
                                json.dumps(urllib.parse.unquote(anchor)))

    def _unescape_anchor(self, uri):
        # Some browser backends (macOS) escape the '#' in URIs of custom schemes.
        if uri.startswith('help:') and '#' not in uri:
            uri = uri.replace('%23', '#', 1)
        return uri

    def _local_anchor(self, uri):
        # Return the anchor name if the URI only refers to a place within the
        # current page or None otherwise.  The browser reports a link to an
        # anchor as the anchor alone, but navigation from JavaScript (such as
        # by the 'lcg.FoldableTree' table of contents) as the URI of the page
        # with the anchor.
        if uri.startswith('#'):
            return uri[1:]
        current = self._unescape_anchor(self._webview.GetCurrentURL()).split('#')[0]
        uri = self._unescape_anchor(uri)
        if current and uri.startswith(current + '#'):
            return uri[len(current) + 1:]
        return None

    def _parse_uri(self, uri):
        def value(v):
            v = [int(x) if x.isdigit() else x for x in v]
            if len(v) == 1:
                v = v[0]
            return v
        scheme, path = uri.split(':', 1)
        if '?' in path:
            import urllib.parse
            path, query = path.split('?', 1)
            kwargs = dict((k, value(v)) for k, v in urllib.parse.parse_qs(query).items())
        else:
            kwargs = {}
        return scheme, path, kwargs

    def _load_find_script(self):
        # Make the searching available in the current page.
        resource = lcg.ResourceProvider(dirs=pytis.util.resource_dirs()).resource('pytis-find.js')
        if resource:
            script = resource.get()
            self._webview.RunScript(script.decode('utf-8') if isinstance(script, bytes)
                                    else script)
        if self._find_panel:
            self._find_panel.reset()

    def _on_script_message(self, event):
        # The user pressed a key or a button in the page.  The message may come
        # from any displayed page, so it may only invoke commands which are
        # harmless and copy nothing but an address of a help page.
        message = event.GetString()
        if re.match(r'help:\S+\Z', message):
            wx.CallAfter(copy_to_clipboard, message)
            return
        command = {
            'find': Command(self.find),
            'next': Command(self.find_next),
            'previous': Command(self.find_next, back=True),
            'close': Command(self.close_find),
            'search': Command(self.focus_search),
            'location': Command(self.focus_location),
        }.get(message)
        if command and command.enabled:
            # Not from within the event handler of the browser.
            wx.CallAfter(command.invoke)

    def find_text(self, text, step=0):
        """Find given text in the current page and scroll to it.

        The case and diacritics are ignored.  The found text is highlighted.

        Arguments:
          text (str): The searched text.
          step (int): When the text is the same as in the last call, go to
            the next match (1), to the previous match (-1) or stay at the
            current one (0).  Ignored when the text changes.

        Returns the number of the current match (from 1) and the number of all
        matches as a tuple, (0, 0) when the text is not found.

        """
        # The JSON string (with all non-ASCII characters escaped) is a valid
        # JavaScript string too.
        result = self._webview.RunScript("window.pytis_find ? pytis_find.find(%s, %d) : '0/0'" %
                                         (json.dumps(text), step))
        if isinstance(result, tuple):
            result = result[1]
        try:
            current, count = result.split('/')
            return int(current), int(count)
        except (AttributeError, ValueError):
            log(OPERATIONAL, "Searching in the page failed:", result)
            return 0, 0

    @Command.define
    def find(self):
        """Display the panel for searching in the current page."""
        if not self._find_panel:
            self._find_panel = panel = FindPanel(self)
            self.Sizer.Insert(0, panel, 0, wx.EXPAND)
            self.Sizer.Layout()
        self._find_panel.activate()

    def _can_find(self):
        return self._searchable

    @Command.define
    def find_next(self, back=False):
        """Go to the next (or previous) match of the searched text."""
        if self._find_panel:
            self._find_panel.find(-1 if back else 1)
        else:
            self.find()

    def _can_find_next(self, back=False):
        return self._searchable

    @Command.define
    def close_find(self):
        """Hide the panel for searching and move the focus to the found text."""
        panel, self._find_panel = self._find_panel, None
        self.Sizer.Detach(panel)
        panel.Hide()
        # The command may be invoked by an event of the panel.
        wx.CallAfter(panel.Destroy)
        self.Sizer.Layout()
        self._webview.SetFocus()
        self._webview.RunScript("if (window.pytis_find) { pytis_find.close() }")

    def _can_close_find(self):
        return self._find_panel is not None

    @Command.define
    def search(self, text):
        """Display the results of searching for given text in all pages."""
        self.load_uri(self._search_uri(text))
        self._webview.SetFocus()

    def _can_search(self, text=None):
        return self._search_uri is not None

    @Command.define
    def focus_search(self):
        """Move the focus to the toolbar field for searching in all pages."""
        self._search_bar.SetFocus()
        self._search_bar.SelectAll()

    def _can_focus_search(self):
        return bool(self._search_bar)

    def set_search_bar(self, search_bar):
        """Set the toolbar field focused by the command 'focus_search()'."""
        self._search_bar = search_bar

    @Command.define
    def enter_uri(self, uri):
        """Display the help page of an address entered by the user.

        Only the scheme 'help:' is accepted.  The input is not trusted, unlike
        the argument of 'load_uri()', which may also run application actions
        through the schemes 'form:' and 'call:'.  Another address is refused by
        an error message and the displayed page doesn't change.

        """
        uri = uri.strip()
        if not uri.startswith('help:'):
            from .dialog import Error
            log(OPERATIONAL, "Entered address refused:", uri)
            pytis.form.app.run_dialog(Error(self.GetTopLevelParent(), _(
                "This is not an address of a help page.\n"
                "The address must begin with \"help:\", such as \"help:pytis\"."
            )))
            # The application moves the focus to its main window.
            self._location_bar.SetFocus()
            return
        # Escape the address the same way as the web view does, so that it is
        # recognized when the web view returns it.
        import urllib.parse
        page, separator, anchor = self._unescape_anchor(uri).partition('#')
        uri = separator.join(
            re.sub('%(?![0-9A-Fa-f]{2})', '%25',
                   urllib.parse.quote(part.encode('utf-8'), safe="%/:?@!$&'()*+,;=~"))
            for part in ((page, anchor) if separator else (page,))
        )
        # Not through 'load_uri()', which makes the address trusted.
        self._help_handler(uri, uri.split(':', 1)[1])
        self._webview.SetFocus()

    def _can_enter_uri(self, uri=None):
        return self._editable_location

    @Command.define
    def focus_location(self):
        """Move the focus to the location field and select the whole address."""
        self._location_bar.SetFocus()
        self._location_bar.SelectAll()

    def _can_focus_location(self):
        return bool(self._location_bar)

    def set_location_bar(self, location_bar):
        """Set the toolbar field focused by the command 'focus_location()'."""
        self._location_bar = location_bar

    @Command.define
    def go_forward(self):
        """Go to the next page in browser history"""
        if self._history is None:
            self._webview.GoForward()
        else:
            self._history_position += 1
            self.load_uri(self._history[self._history_position])

    def _can_go_forward(self):
        if self._history is None:
            return self._webview.CanGoForward()
        return self._history_position < len(self._history) - 1

    @Command.define
    def go_back(self):
        """Go to the previous page in browser history"""
        if self._history is None:
            self._webview.GoBack()
        else:
            self._history_position -= 1
            self.load_uri(self._history[self._history_position])

    def _can_go_back(self):
        if self._history is None:
            return self._webview.CanGoBack()
        return self._history_position > 0

    @Command.define
    def stop_loading(self):
        """Stop loading"""
        self._webview.Stop()

    def _can_stop_loading(self):
        return self._webview.IsBusy()

    @Command.define
    def reload(self):
        """Reload the current browser document from its original source."""
        if self._reload:
            self._reload()
        else:
            self._webview.Reload(wx.html2.WEBVIEW_RELOAD_NO_CACHE)

    @Command.define
    def load_uri(self, uri, restrict_navigation=None, on_navigation=None):
        """Load browser content from given URL.

        Arguments:
          uri: URI of the document to load.
          restrict_navigation: Restriction of further navigation.  A URI prefix
            (string) only allows navigation to URIs matching given prefix, a
            function of one argument (the URI) allows the navigation when it
            returns True and prevents it when it returns False.  None means no
            restriction.  The restriction applies to the navigation which
            follows, not to the document loaded by this method itself.
          on_navigation: Function of one argument (the URI) called before the
            browser navigates to it.  Returning True (or None) allows the
            navigation, False prevents it and returning a function prevents it
            and calls that function (with no arguments) afterwards.  The
            function is called while the browser decides about the navigation,
            so it must return promptly -- longer operations belong to the
            returned function.  It is not called for the document loaded by this
            method itself, only for the navigation which follows it.

        """
        self._resource_server.load_resources(None)
        self._restrict_navigation = restrict_navigation
        self._on_navigation = on_navigation
        self._loading = True
        self._requested_uri = uri
        self._document_uri = None
        self._webview.LoadURL(uri)

    def guardian(self):
        return self._guardian

    # Public API accessed through 'pytis.api.Browser'.
    # See 'pytis.api.Browser' for documentation.

    def api_load_uri(self, uri, restrict_navigation=None, on_navigation=None):
        self.load_uri(uri, restrict_navigation=restrict_navigation, on_navigation=on_navigation)

    def api_load_html(self, html, base_uri='', restrict_navigation=None, on_navigation=None,
                      resource_provider=None):
        self.load_html(html, base_uri=base_uri, restrict_navigation=restrict_navigation,
                       on_navigation=on_navigation, resource_provider=resource_provider)

    def api_load_content(self, content, base_uri='', restrict_navigation=None,
                         on_navigation=None):
        self.load_content(content, base_uri=base_uri, restrict_navigation=restrict_navigation,
                          on_navigation=on_navigation)

    def toolbar(self, parent):
        """Create browser toolbar and return it as a `wx.Panel` instance.

        The toolbar is not part of the browser pane.  If a toolbar is desired,
        it must be created separately using this method and added to the user
        interface together with the main browser pane (the `Browser` instance
        itself).  The location field takes all the width left by the other
        controls, so the toolbar should be expanded to the whole window width.

        """
        commands = (
            UICommand(Command(self.go_back),
                      _("Back"),
                      _("Go back to the previous location in browser history.")),
            UICommand(Command(self.go_forward),
                      _("Forward"),
                      _("Go forward to the following location in browser history.")),
            UICommand(Command(self.reload),
                      _("Reload"),
                      _("Reload the current document.")),
            UICommand(Command(self.stop_loading),
                      _("Stop"),
                      _("Stop loading the document.")),
        )
        if self._searchable:
            commands += (
                UICommand(Command(self.find),
                          _("Find in page"),
                          _("Search for text in the displayed page.")),
            )
        # The controls are not a part of the 'wx.ToolBar', as it can't stretch them.
        panel = wx.Panel(parent)
        if self._editable_location:
            location = LocationBar(panel, Command(self.enter_uri), size=(100, -1))
            location.SetToolTip(_("Address of the displayed help page.  Enter another "
                                  "address and press Enter to open it."))
        else:
            location = LocationBar(panel, Command(self.load_uri), editable=False, size=(100, -1))
            location.SetToolTip(_("Current browser URI."))
        sizer = wx.BoxSizer()
        sizer.Add(wx_toolbar(panel, commands), 0, wx.ALIGN_CENTER_VERTICAL)
        sizer.Add(location, 1, wx.ALIGN_CENTER_VERTICAL | wx.ALL, 3)
        if self._search_uri:
            search = SearchBar(panel, Command(self.search), size=(220, -1))
            search.SetToolTip(_("Search for text in the whole help."))
            sizer.Add(search, 0, wx.ALIGN_CENTER_VERTICAL | wx.ALL, 3)
        panel.SetSizer(sizer)
        return panel

    def load_html(self, html, base_uri='', restrict_navigation=None, on_navigation=None,
                  resource_provider=None):
        """Load browser content from given HTML string.

        Arguments:
          html: HTML document to be loaded into the browser.
          base_uri: Base URI of the document.  Relative URIs within the document
            are relative to this URI.  Browser policies may also restrict
            loading further resources according to this URI.
          restrict_navigation: Restriction of further navigation as described in
            `load_uri`.
          on_navigation: Navigation hook as described in `load_uri`.
          resource_provider: `lcg.ResourceProvider` instance providing external
            resources for the loaded document (images, scripts, stylesheets).
            The HTML may refer to these resources and the browser will be able
            to load them if they can be obtained from the provider.

        """
        # Avoid dismissing the page contents on reload (form refresh in web form).
        # This way it works at least until we navigate away (when self._reload
        # is cleared).  To fix it also when getting back in history, we would
        # need to remember the context for each history item, which now seems
        # an overkill.
        self._reload = lambda: self.load_html(html,
                                              base_uri=base_uri,
                                              restrict_navigation=restrict_navigation,
                                              on_navigation=on_navigation,
                                              resource_provider=resource_provider)
        if sys.version_info[0] == 2 and isinstance(html, unistr):  # TODO NOPY2
            html = html.encode('utf-8')
        self._resource_server.load_resources(resource_provider)
        self._restrict_navigation = restrict_navigation
        self._on_navigation = on_navigation
        self._loading = True
        self._requested_uri = None
        self._document_uri = base_uri
        self._webview.SetPage(html, base_uri)

    def load_content(self, content, base_uri='', exporter_class=None,
                     restrict_navigation=None, on_navigation=None):
        """Load browser content from `lcg.ContentNode` instance.

        Arguments:
          content: `lcg.ContentNode` instance representing the document to be
            loaded into the browser.  The node content will be exported into
            HTML and displayed.  Can also be `lcg.Content` which will be
            automatically wrapped by untitled `lcg.ContentNode` (a sequence of
            `lcg.Content` instances is wrapped by `lcg.Container` first).  In
            this case, style sheets assigned to the content (through the
            `resources` argument of `lcg.Content`) are used in addition to the
            default styles (configuration option `stylesheets`).
          base_uri: Base URI of the document.  Relative URIs within the document
            are relative to this URI.  Browser policies may also restrict
            loading further resources according to this URI.
          exporter_class: `pytis.form.Browser.Exporter` is used by default for
            exporting the node's contents into HTML.  You may pass another
            exporter class derived from the default one if you want to customize
            the export.
          restrict_navigation: Restriction of further navigation as described in
            `load_uri`.
          on_navigation: Navigation hook as described in `load_uri`.

        """
        if isinstance(content, lcg.ContentNode):
            node = content
        else:
            # The node needs a resource provider for the exporter to be able to allocate
            # the exporter's style sheets.  Without it, the content would be displayed
            # using the browser's built in styles only.  Resources assigned to the
            # content are passed to the provider so that the style sheets among them
            # are used too.  Those not bound to any data (such as
            # lcg.Stylesheet('xy.css')) are located in resource directories first.
            if isinstance(content, (tuple, list)):
                content = lcg.Container(content)
            dirs = pytis.util.resource_dirs()
            finder = lcg.ResourceProvider(dirs=dirs)
            resources = [r if r.src_file() or r.content() or r.uri()
                         else finder.resource(r.filename())
                         for r in content.resources()]
            node = lcg.ContentNode('content', content=content, title='',
                                   resource_provider=lcg.ResourceProvider(
                                       dirs=dirs, resources=[r for r in resources if r]))
        exporter = self._exporter(exporter_class or self.Exporter)
        context = exporter.context(node, pytis.util.environment_language())
        # The exported HTML may contain translatable texts (such as the labels
        # of LCG widgets or admonitions), so it needs to be localized.
        html = context.localize(exporter.export(context))
        self.load_html(html, base_uri=base_uri, restrict_navigation=restrict_navigation,
                       on_navigation=on_navigation, resource_provider=node.resource_provider())


class FindPanel(wx.Panel):
    """Panel for searching for text in the page displayed by a browser.

    Displayed by the command `Browser.find()`.

    """

    def __init__(self, browser):
        """Arguments:

          browser (Browser): The searched browser, also the parent window.

        """
        super(FindPanel, self).__init__(browser)
        self._browser = browser
        self._pending = []
        height = 32  # The same as the buttons of the toolbar.
        self._ctrl = wx_text_ctrl(self, on_text=lambda e: self.find(),
                                  on_key_down=self._on_key_down, length=30, height=height)
        self._ctrl.SetHint(_("Find in page"))
        self._status = wx.StaticText(self)
        sizer = wx.BoxSizer()
        sizer.Add(self._ctrl, 0, wx.ALIGN_CENTER_VERTICAL | wx.ALL, 3)
        for title, icon, command in (
                (_("Find previous"), 'search-backwards', Command(browser.find_next, back=True)),
                (_("Find next"), 'search-forward', Command(browser.find_next)),
        ):
            sizer.Add(wx_button(self, bitmap=get_icon(icon, type='toolbar', target=self),
                                noborder=True, size=(height, height), tooltip=title,
                                command=command),
                      0, wx.ALIGN_CENTER_VERTICAL | wx.ALL, 3)
        sizer.Add(self._status, 1, wx.ALIGN_CENTER_VERTICAL | wx.LEFT, 8)
        sizer.Add(wx_button(self, bitmap=get_icon('close', target=self), noborder=True,
                            height=height, tooltip=_("Hide the search panel"),
                            command=Command(browser.close_find)),
                  0, wx.ALIGN_CENTER_VERTICAL | wx.ALL, 3)
        self.SetSizer(sizer)

    def _on_key_down(self, event):
        if event.GetKeyCode() in (wx.WXK_RETURN, wx.WXK_NUMPAD_ENTER):
            self.find(-1 if event.ShiftDown() else 1)
        else:
            self._browser.on_key_down(event)

    def activate(self):
        """Move the focus to the searched text and select it."""
        self._ctrl.SetFocus()
        self._ctrl.SelectAll()

    def reset(self):
        """Forget the result of searching (when another page is loaded)."""
        self._status.SetLabel('')

    def find(self, step=0):
        """Find the entered text, see `Browser.find_text()`."""
        # The web view may process other events (such as typing) while waiting
        # for the result of a script.  Another script run at that time would mix
        # up the results, so the searches are only performed one after another.
        self._pending.append(step)
        if len(self._pending) == 1:
            # The keys pressed during processing another user event are thrown
            # away (see 'wx_callback()'), so the event must be finished first.
            wx.CallAfter(self._process_pending)

    def _process_pending(self):
        if not self:
            # The panel was closed in the meantime.
            return
        try:
            while self._pending:
                self._find(self._pending[0])
                del self._pending[0]
        finally:
            self._pending = []

    def _find(self, step):
        text = self._ctrl.GetValue()
        current, count = self._browser.find_text(text, step)
        if not self._ctrl:
            # The panel was closed while waiting for the result.
            self._pending = [step]
            return
        if not text.strip():
            status = ''
        elif count:
            status = _("%(current)d of %(count)d", current=current, count=count)
        else:
            status = _("Not found")
            if step:
                beep()
        self._status.SetLabel(status)
        self.Layout()


class mupdfProcessor(wx.lib.pdfviewer.viewer.mupdfProcessor):
    """Overriden to allow passing pymupdf.Document instances directly."""

    def __init__(self, parent, pdf_file):
        self.parent = parent
        # TODO:
        # New versions of PyMuPDF have a lot of differences
        # to old versions, but they are not available for
        # Python2. In order to support Python2 and Python3
        # we have to make some adjustments here.
        # These adjustments can be removed as soon as
        # we completely switch to Python3
        if hasattr(pymupdf.Document, "is_pdf"):
            self.pymupdf_obsolete = False
        else:
            self.pymupdf_obsolete = True
        if isinstance(pdf_file, basestring):
            # a filename/path string, pass the name to pymupdf.open
            pathname = pdf_file
            self.pdfdoc = pymupdf.open(pathname)
        if isinstance(pdf_file, pymupdf.Document):
            pathname = 'fileobject.pdf'
            self.pdfdoc = pdf_file
        else:
            # assume it is a file-like object, pass the stream content to pymupdf.open
            # and a '.pdf' extension in pathname to identify the stream type
            pathname = 'fileobject.pdf'
            if pdf_file.tell() > 0:     # not positioned at start
                pdf_file.seek(0)
            stream = bytearray(pdf_file.read())
            self.pdfdoc = pymupdf.open(pathname, stream)

        if self.pymupdf_obsolete:
            self.pdfdoc.page_count = self.pdfdoc.pageCount
            self.pdfdoc.load_page = self.pdfdoc.loadPage
        self.numpages = self.pdfdoc.page_count
        page = self.pdfdoc.load_page(0)
        self.pagewidth = page.bound().width
        self.pageheight = page.bound().height
        self.page_rect = page.bound()
        self.zoom_error = False     # set if memory errors during render

    def GetPageSize(self, pageNum):
        """ Return width, height for the page """
        try:
            page = self.pdfdoc.load_page(pageNum)
        except AttributeError: # old PyMuPDF version
            page = self.pdfdoc.loadPage(pageNum)
        bound = page.bound()
        return bound.width, bound.height

    def RenderPage(self, gc, pageno, scale=1.0):
        # The rendering method of 'wx.lib.pdfviewer' is overriden because it
        # always builds the bitmap from RGBA samples, while PyMuPDF returns
        # the pixmap without the alpha channel since 1.14.17 ("Changed methods
        # Page.getPixmap, Document.getPagePixmap to now use alpha=False as
        # default").  The bitmap is created according to the pixmap at hand
        # here (see https://github.com/wxWidgets/Phoenix/issues/1350).
        """Render the set of page drawings into gc for specified page """
        page = self.pdfdoc.load_page(pageno)
        if self.pymupdf_obsolete:
            page.get_pixmap = page.getPixmap
        matrix = pymupdf.Matrix(scale, scale)
        try:
            pix = page.get_pixmap(matrix=matrix)   # MUST be keyword arg(s)
            if pix.alpha:
                bmp = wx.Bitmap.FromBufferRGBA(pix.width, pix.height, pix.samples)
            else:
                bmp = wx.Bitmap.FromBuffer(pix.width, pix.height, pix.samples)
            gc.DrawBitmap(bmp, 0, 0, pix.width, pix.height)
            self.zoom_error = False
        except (RuntimeError, MemoryError):
            if not self.zoom_error:     # report once only
                self.zoom_error = True
                dlg = wx.MessageDialog(self.parent, 'Out of memory. Zoom level too high?',
                                       'pdf viewer', wx.OK | wx.ICON_EXCLAMATION)
                dlg.ShowModal()
                dlg.Destroy()


class FileViewerButtonPanel(wx.lib.pdfviewer.pdfButtonPanel):
    """Button panel for `FileViewer`"""

    def CreateButtons(self):
        import wx.lib.pdfviewer.images as images
        import wx.lib.agw.buttonpanel as bp
        self.disabled_controls = []
        self.pagelabel = wx.StaticText(self, -1, _("Page"))
        self.page = wx.TextCtrl(self, -1, size=(46, -1), style=wx.TE_CENTRE | wx.TE_PROCESS_ENTER)
        self.page.Enable(False)
        self.disabled_controls.append(self.page)
        self.page.Bind(wx.EVT_KILL_FOCUS, self.OnPage)
        self.Bind(wx.EVT_TEXT_ENTER, self.OnPage, self.page)
        self.maxlabel = wx.StaticText(self, -1, '          ')
        self.zoom = wx.ComboBox(self, -1, style=wx.CB_DROPDOWN | wx.TE_PROCESS_ENTER)
        self.zoom.Enable(False)
        self.disabled_controls.append(self.zoom)
        self.comboval = ((_("Actual size"), 1.0), (_("Fit width"), -1), (_("Fit page"), -2),
                         ('25%', 0.25), ('50%', 0.5), ('75%', 0.75), ('100%', 1.0),
                         ('125%', 1.25), ('150%', 1.5), ('200%', 2.0), ('400%', 4.0),
                         ('800%', 8.0), ('1000%', 10.0))
        for item in self.comboval:
            self.zoom.Append(item[0], item[1])      # string value and client data
        self.Bind(wx.EVT_COMBOBOX, self.OnZoomSet, self.zoom)
        self.Bind(wx.EVT_TEXT_ENTER, self.OnZoomSet, self.zoom)
        panelitems = [
            ('btn', images.First.GetBitmap(), wx.ITEM_NORMAL, _("First page"), self.OnFirst),
            ('btn', images.Prev.GetBitmap(), wx.ITEM_NORMAL, _("Previous page"), self.OnPrev),
            ('btn', images.Next.GetBitmap(), wx.ITEM_NORMAL, _("Next page"), self.OnNext),
            ('btn', images.Last.GetBitmap(), wx.ITEM_NORMAL, _("Last page"), self.OnLast),
            ('ctrl', self.pagelabel),
            ('ctrl', self.page),
            ('ctrl', self.maxlabel),
            ('sep',),
            ('btn', images.ZoomOut.GetBitmap(), wx.ITEM_NORMAL, _("Zoom out"), self.OnZoomOut),
            ('btn', images.ZoomIn.GetBitmap(), wx.ITEM_NORMAL, _("Zoom in"), self.OnZoomIn),
            ('ctrl', self.zoom),
            ('btn', images.Width.GetBitmap(), wx.ITEM_NORMAL, _("Fit page width"), self.OnWidth),
            ('btn', images.Height.GetBitmap(), wx.ITEM_NORMAL, _("Fit page height"), self.OnHeight),
        ]
        self.Freeze()
        for item in panelitems:
            if item[0].lower() == 'btn':
                x_type, image, kind, popup, handler = item
                btn = bp.ButtonInfo(self, wx.ID_ANY, image, kind=kind,
                                    shortHelp=popup, longHelp='')
                self.AddButton(btn)
                btn.Enable(False)
                self.disabled_controls.append(btn)
                self.Bind(wx.EVT_BUTTON, handler, id=btn.GetId())
            elif item[0].lower() == 'sep':
                self.AddSeparator()
            elif item[0].lower() == 'ctrl':
                self.AddControl(item[1])
        self.Thaw()
        self.DoLayout()

    def SetProperties(self):
        import wx.lib.agw.buttonpanel as bp
        art = self.GetBPArt()
        art.SetGradientType(bp.BP_GRADIENT_VERTICAL)
        art.SetColor(bp.BP_GRADIENT_COLOUR_FROM, wx.Colour(225, 225, 225))
        art.SetColor(bp.BP_GRADIENT_COLOUR_TO, wx.Colour(235, 235, 235))
        art.SetColor(bp.BP_BORDER_COLOUR, wx.Colour(225, 225, 225))
        art.SetColor(bp.BP_BUTTONTEXT_COLOUR, wx.Colour(0, 0, 0))
        art.SetColor(bp.BP_SEPARATOR_COLOUR,
                     bp.BrightenColour(wx.Colour(220, 222, 224), 0.85))
        art.SetColor(bp.BP_SELECTION_PEN_COLOUR,
                     wx.SystemSettings.GetColour(wx.SYS_COLOUR_ACTIVECAPTION))


class FileViewer(wx.lib.pdfviewer.viewer.pdfViewer):
    """File viewer widget.

    Wx window displaying file preview in its main content area.

    Only PDF files are currently supported (using `wx.lib.pdfviewer`) but the
    intention is to possibly have one such widget supporting multiple file
    formats, such as images.

    """

    def __init__(self, parent):
        wx.lib.pdfviewer.viewer.pdfViewer.__init__(
            self, parent, -1, wx.DefaultPosition, wx.DefaultSize, wx.HSCROLL | wx.VSCROLL,
        )
        self.ShowLoadProgress = False

    def LoadFile(self, pdf_file):
        # Override this method use the overridden version of 'mupdfProcessor' (defined above).
        if isinstance(pdf_file, basestring):
            # a filename/path string, save its name
            self.pdfpathname = pdf_file
        else:
            self.pdfpathname = ''
        self.pdfdoc = mupdfProcessor(self, pdf_file)
        self.numpages = self.pdfdoc.numpages
        self.pagewidth = self.pdfdoc.pagewidth
        self.pageheight = self.pdfdoc.pageheight
        self.pagesizes = [self.pdfdoc.GetPageSize(i) for i in range(self.numpages)]
        self.page_buffer_valid = False
        self.Scroll(0, 0)  # in case this is a re-LoadFile
        self.CalculateDimensions()  # to get initial visible page range
        # draw and display the minimal set of pages
        self.pdfdoc.DrawFile(self.frompage, self.topage)
        self.have_file = True
        # now draw full set of pages
        wx.CallAfter(self.pdfdoc.DrawFile, 0, self.numpages - 1)

    def load_file(self, data):
        """Display preview of given document in the viewer.

        `data` is either a file-like object or a `pymupdf.Document` instance.

        If `data` is None, empty, or of unsupported format, display an empty
        (gray) area.

        """
        if not data:
            self.Show(False)
        else:
            if hasattr(data, 'read'):
                import magic
                if hasattr(magic, 'detect_from_content'):
                    # Hack for temporary compatibility with both python 'magic' modules...
                    mime_type = magic.detect_from_content(data.read(1024)).mime_type
                else:
                    mime_type = magic.from_buffer(data.read(1024), mime=True)
                data.seek(0)
            else:
                assert isinstance(data, pymupdf.Document), data
                mime_type = 'application/pdf'
            try:
                if mime_type != 'application/pdf':
                    raise Exception(_("Unsupported file type: %s", mime_type))
                else:
                    self.Show(True)
                    self.LoadFile(data)
            except Exception as e:
                self.Show(False)
                app.echo(_("Loading document failed: %s", e), kind='error')

    def buttons(self):
        buttons = FileViewerButtonPanel(self.GetParent(), wx.ID_ANY,
                                        wx.DefaultPosition, wx.DefaultSize, 0)
        buttons.viewer = self
        self.buttonpanel = buttons
        return buttons


class FileViewerFrame(wx.Frame):
    """Standalone frame displaying file content preview."""

    def __init__(self, title, data, size=(800, 600)):
        """Initialize the frame.

        Arguments:
          title: Frame title (string).
          data: File-like object to show preview of.
          size: Initial frame size as a tuple of pixels.

        """
        wx.Frame.__init__(self, None, title=title)
        sizer = wx.BoxSizer(wx.VERTICAL)
        viewer = FileViewer(self)
        sizer.Add(viewer.buttons(), 0, wx.EXPAND)
        sizer.Add(viewer, 1, wx.EXPAND)
        self.SetSizer(sizer)
        sizer.Fit(self)
        viewer.load_file(data)
        self.SetSize(size)
        self.Show()
        self.Raise()


def make_in_operator(column_id, spec_name, table_column_id, profile_id,
                     profile_name=None, condition=None, arguments=None):
    """Return `pytis.presentation.IN` operator instance for given args.

    Arguments match the arguments of the `pytis.presentation.IN` constructor.

    User defined profiles (managed by `FormProfileManager`, recognized by
    `profile_id` prefix) are resolved to `profile_name` and `condition` and
    passed on.  Other profiles are left to be resolved by
    `pytis.presentation.IN` constructor.

    """
    if profile_id and profile_id.startswith(FormProfileManager.USER_PROFILE_PREFIX):
        manager = pytis.form.app.form_profile_manager
        data_object = pytis.util.data_object(spec_name)
        profile_condition, profile_name = manager.load_filter(spec_name, data_object, profile_id)
        if condition:
            condition = pytis.data.AND(condition, profile_condition)
        else:
            condition = profile_condition
    return pytis.presentation.IN(column_id, spec_name, table_column_id, profile_id,
                                 profile_name=profile_name, condition=condition,
                                 arguments=arguments)


# Conversion helpers

def char2px(window, x, y):
    """Return dimension in pixels for given dimension in characters.

    The input dimension is the number of "common" characters displayed in given
    widget.

    Arguments:
      window: `wx.Window` instance inside which the dimension applies.
      x: Width as an integer (number of characters).
      y: Height as an integer (number of characters).

    Returns:
      Pixel size as a tuple of two integers (width, height).

    """
    return dlg2px(window, 4 * x, 8 * y)


def dlg2px(window, x, y=None):
    """Return dimension in pixels for given dimension in "dialog units".

    The "dialog units" are defined by wxWidgets as 1/4 of a single character
    width horizontally and 1/8 of a single character height vertically, where
    the character is one "common" character displayed in given widget.

    Arguments:
      window: `wx.Window` instance inside which the dimension applies.
      x: Width as an integer (number of 1/4 characters).
      y: Height as an integer (number of 1/8 characters).

    Returns:
      Pixel size as a tuple of two integers (width, height) if `y` was passed
      (not None) or width directly as a single integer in the other case.

    """
    if y is None:
        y = 0
        single = True
    else:
        single = False
    dlgsize = (x, y)
    pxsize = wx.DLG_UNIT(window, dlgsize)
    if single:
        return pxsize[0]
    else:
        return pxsize


def acceskey_prefix(i):
    pad = {'f': '  ', 'i': '  ', 'j': '  ', 'l': '  ', 'm': '', 't': '  ', 'r': '  ', 'w': ''}
    if i < 26:
        index = chr(i + 97)
    else:
        index = str(i - 25)
    return '&' + index + '. ' + pad.get(index, ' ')


def orientation2wx(orientation):
    """Convert an `Orientation` constant to a wx representation."""
    if orientation == Orientation.VERTICAL:
        return wx.VERTICAL
    elif orientation == Orientation.HORIZONTAL:
        return wx.HORIZONTAL
    else:
        raise ProgramError("Invalid Orientation value:", orientation)

# Helper functions


def make_fullname(form_class, spec_name):
    """Return a fullname string for given form class and specification name.

    Arguments:
      form_class: Particular form class derived from `pytis.form.Form`.
      spec_name: String name of a pytis specification (for resolver).

    The fullname string is used to refer to a form in DMP and other places where
    python objects (form instances) cannot be referred to directly (the
    reference is stored in the database).

    """
    module_name = form_class.__module__
    if module_name.startswith('pytis.form.'):
        # Make sure the module name is always the same (depending on how
        # modules were imported, it may be sometimes 'pytis.form' and sometimes
        # 'pytis.form.list').
        module_name = 'pytis.form'
    return 'form/%s.%s/%s//' % (module_name, form_class.__name__, spec_name)


def uicommand_mitem(uicmd):
    """Return a `MenuItem` instance for given `UICommand` instance."""
    return MenuItem(uicmd.title(), command=uicmd.command(), help=uicmd.descr())


_command_icons = None

def command_icon(command):
    """Return the icon identifier for given command and its arguments.

    Arguments:
      command: `Command` instance.

    The icon which best matches with given command with its arguments is
    searched within `COMMAND_ICONS` specification.

    Returns:
      The icon identifier as accepted by : func:`get_icon`.

    """
    def score(iargs):
        # Rate how icon args match the command args (highest score wins):
        # 0: at least one non-matching arg exists,
        # 1: no matching args, but no non-matching,
        # 1 + n: n matching args.
        result = 1
        for k, v in iargs:
            if k in command.args and command.args[k] == v:
                result += 1
            else:
                return 0
        return result

    global _command_icons
    if _command_icons is None:
        _command_icons = {}
        from .defaults import COMMAND_ICONS
        for cmd, icon in COMMAND_ICONS:
            icons = _command_icons.setdefault(cmd.name, [])
            icons.append((cmd.args.items(), icon))

    rated = [(score(iargs), icon) for iargs, icon in _command_icons.get(command.name, ())]
    icon = next((icon for s, icon in reversed(sorted(rated)) if s != 0), None)
    if ((not icon and command.name == 'RecordForm.context_action'
         and command.args['action'].context() == 'SELECTION')):
        # Use 'selection' icon as the default for actions which operate on selection
        # in order to distinguish these actions for the user.  This is not perfect, as
        # the distinction will disappear for actions which define their icons, but
        # icons are actually assigned quite rarely so it mostly works in practice.
        icon = 'selection'
    return icon


ICON_TYPES = {
    'small': ((16, 16), wx.ART_MENU),
    'toolbar': ((22, 22), wx.ART_TOOLBAR),
    'button': ((16, 16), wx.ART_BUTTON),
    'dialog': ((48, 48), wx.ART_MESSAGE_BOX),
}
"""Icon types for 'get_icon()' as (size, wx.ArtProvider client) keyed by type.

'small' is used for the icons of menus, fields, the status bar etc.,
'toolbar' for the application toolbar and form toolbars, 'button' for the
icons of buttons and 'dialog' for the icons of message dialogs.

"""


def get_icon(icon_id, type='small', target=None):
    """Get icon by id and return the corresponding `wx.Bitmap` instance.

    Arguments:
      icon_id: Icon identifier.  It may be either one of `wx.ART_*` constants
        resolved by `wx.ArtProvider` (refers to icons in the current user
        interface theme) or a string identifier used to search for the icon file
        within `pytis.config.icon_path` with either `.png` or `.svg` file name
        extension (added automatically, so the identifier is just the base file
        name without extension).
      type: Icon type as one of `ICON_TYPES` keys determining the icon size
        (and the client of `wx.ArtProvider` icons).  PNG icons of other sizes
        than 16x16 are searched in subdirectories named by the size, such as
        '22x22' or '48x48'.  If the icon is not found there, the nearest
        smaller size of `ICON_TYPES` is used (down to 16x16) centered within
        the requested size (without scaling).  The
        size also selects the preferred size (if available) for
        `wx.ArtProvider` icons and is used to scale SVG icons.
      target: The window where the icon is going to be displayed.  If given,
        the resolution of the returned bitmap matches the scale factor of the
        window, so the double resolution variant of the icon (searched as a
        PNG file with '@2x' appended to its base name) is used on HiDPI
        displays when available.  The bitmap of the normal resolution is
        returned when no target is given or when `wx.BitmapBundle` is not
        supported (wxPython older than 4.2).  The resolution is chosen once,
        when the bitmap is created, so it doesn't follow moving the window to
        a display of a different scale.  Returning `wx.BitmapBundle`, which
        chooses the resolution on each drawing, was given up in favor of a
        single return type usable everywhere (also for drawing in a DC or
        composing bitmaps), as the applications mostly run through X2Go,
        where the whole display has the same scale.

    Returns:
      The `wx.Bitmap` instance or None if an icon for given identifier is not
      found.

    """
    def find_file(icon_id, scale, sizes):
        # Return the file name and the logical size of the icon found or (None, None).
        suffix = '@2x.png' if scale == 2 else '.png'
        for png_size in sizes:
            subdir = '%dx%d' % png_size if png_size != (16, 16) else ''
            for directory in pytis.config.icon_path:
                filename = os.path.join(directory, subdir, icon_id + suffix)
                if os.path.exists(filename):
                    return filename, png_size
        if scale == 1:
            for directory in pytis.config.icon_path:
                filename = os.path.join(directory, icon_id + '.svg')
                if os.path.exists(filename):
                    return filename, size
        return None, None

    def load_image(filename, file_size, scale):
        if filename.endswith('.png'):
            img = wx.Image(filename, type=wx.BITMAP_TYPE_PNG)
            if file_size != size:
                # Center the smaller icon in a fully transparent image of the requested size.
                if not img.HasAlpha():
                    img.InitAlpha()
                width, height = size[0] * scale, size[1] * scale
                centered = wx.Image(width, height)
                centered.InitAlpha()
                centered.SetAlpha(bytearray(width * height))
                centered.Paste(img, (width - img.Width) // 2, (height - img.Height) // 2)
                img = centered
        else:
            import cairosvg
            with open(filename) as f:
                data = f.read()
            png = cairosvg.svg2png(data, parent_width=size[0], parent_height=size[1])
            img = wx.Image(io.BytesIO(png), wx.BITMAP_TYPE_PNG
                           ).Scale(size[0], size[1], wx.IMAGE_QUALITY_HIGH)
        return img

    size, client = ICON_TYPES[type]
    hidpi = target is not None and hasattr(wx, 'BitmapBundle')
    if icon_id is None:
        bitmap = None
    elif (sys.version_info[0] == 2 and icon_id.startswith('wx') or  # TODO NOPY2
          sys.version_info[0] > 2 and isinstance(icon_id, bytes)):
        if hidpi:
            bitmap = wx.ArtProvider.GetBitmapBundle(icon_id, client, size).GetBitmapFor(target)
        else:
            bitmap = wx.ArtProvider.GetBitmap(icon_id, client, size)
    else:
        sizes = sorted(set(x for x, client in ICON_TYPES.values() if x <= size), reverse=True)
        filename, file_size = find_file(icon_id, 1, sizes)
        if not filename:
            log(OPERATIONAL, "Could not find icon file {}.(svg|png) {}x{}:".format(
                icon_id, size[0], size[1]), pytis.config.icon_path)
            return None
        bitmap = wx.Bitmap(load_image(filename, file_size, 1))
        if hidpi:
            bitmaps = [bitmap]
            # Only take the double resolution variant of the same drawing.
            filename, file_size = find_file(icon_id, 2, (file_size,))
            if filename:
                bitmaps.append(wx.Bitmap(load_image(filename, file_size, 2)))
            bitmap = wx.BitmapBundle.FromBitmaps(bitmaps).GetBitmapFor(target)
    if bitmap and bitmap.IsOk():
        return bitmap
    else:
        return None


def wx_focused_window():
    """Return the currently focused wx window as a `wx.Window` instance."""
    return wx.Window.FindFocus()


def _init_wx_ctrl(ctrl, tooltip=None, update=False, enabled=True, width=None, height=None):
    if tooltip:
        ctrl.SetToolTip(tooltip)
    if update:
        # Bug: 'parent' is undefined!
        # wx_callback(wx.EVT_UPDATE_UI, ctrl, update)
        pass
    if not enabled:
        ctrl.Enable(False)
    if width:
        ctrl.SetSize((width, ctrl.GetSize().height))
        ctrl.SetMinSize((width, ctrl.GetSize().height))
    if height:
        ctrl.SetSize((ctrl.GetSize().width, height))
        ctrl.SetMinSize((ctrl.GetSize().width, height))


def wx_button(parent, label=None, icon=None, bitmap=None, id=-1, noborder=False,
              command=None, callback=None, enabled=True, update=False, tooltip=None,
              size=None, width=None, height=None, themed=False):
    """Create and setup a button.

    This is a convenience helper to allow simple button creation and setup in
    one step.

    Arguments:
      parent: wx parent window.
      label: Button label; the label is only used when no icon was specified or
        if the specified icon was not found.  Label should be always specified
        when using named icons (not stock icons), since it must be available in
        case the icon cannot be found.
      icon: Button icon identifier as used with `get_icon`; if the icon is
        found, the label is ignored.
      bitmap: Button bitmap; overrides both label and icon.
      id: wx id of the button; integer; may be useful for creating "stock
        buttons".
      noborder: If true, the button will not have the visible border.
      command: Pytis command to invoke when button is pressed.  If defined,
        `callback` must be None.
      callback: If specified, the given function will be associated with button
        press event.  The function will be called with `wx.Event` instance as
        first argument.
      enabled: If false, the button will be disabled.
      update: CURRENTLY IGNORED!  If true the button availability will be
        periodically checked and the changes will be reflected by
        enabling/disabling the button when the `command` becomes
        enabled/disabled.  Currently not supported if `callback` is used instead
        of `command`.
      tooltip: Tooltip string.
      size: Button size in pixels as a two-tuple (width, height).
      width: Width in pixels, overrides the width given by `size`.
      height: Height in pixels, overrides the height given by `size`.
      themed: If true, the bitmap button is drawn by wxPython using the native
        renderer ('wx.lib.buttons.ThemedGenBitmapButton') instead of being a
        native widget.  Useful for small bitmap buttons, as GTK clips the
        bitmap when the button is smaller than its natural size (including
        GTK's padding).  Only applies to buttons with a bitmap and no label.

    Returns:
      A `wx.Button`, `wx.BitmapButton` or
      `wx.lib.buttons.ThemedGenBitmapButton` instance.

    """
    if not bitmap and icon:
        bitmap = get_icon(icon, type='button')
    style = 0
    if noborder:
        style |= wx.BORDER_NONE
    if size is None:
        size = wx.DefaultSize
    kwargs = dict(size=size, style=style)
    if bitmap:
        if label:
            # wxWidgets don't have a standard button with both text and icon.  There is
            # wx.lib.buttons.ThemedGenBitmapTextButton, but is does not work in many ways
            # (does not indicate keyboard focus, does not set the default button, ...)
            # So we rather draw the icon and the label into a new bitmap and use it
            # with BitmapButton.
            hmargin, vmargin, gap = 14, 6, 4
            label_size = parent.GetTextExtent(label)
            total_width = hmargin + bitmap.Size.width + gap + label_size.width + hmargin
            total_height = 2 * vmargin + max(bitmap.Size.height, label_size.height)
            bitmap_with_label = wx.Bitmap.FromRGBA(total_width, total_height)
            dc = wx.MemoryDC(bitmap_with_label)
            dc.SetBackground(wx.Brush(wx.TRANSPARENT_BRUSH))
            dc.Clear()
            dc.DrawBitmap(bitmap, hmargin, (total_height - bitmap.Size.height) // 2, True)
            dc.SetFont(parent.GetFont())
            dc.SetTextForeground(wx.Colour('white' if darkmode else 'black'))
            dc.DrawText(label, hmargin + bitmap.Size.width + gap, (total_height - label_size.height) // 2)
            del dc
            bitmap = bitmap_with_label
        if themed and not label:
            # The button draws its bezel itself, so the window border is not wanted.
            button = wx.lib.buttons.ThemedGenBitmapButton(parent, id, bitmap, size=size,
                                                          style=style | wx.BORDER_NONE)
        else:
            button = wx.BitmapButton(parent, id, bitmap, **kwargs)
    else:
        button = wx.Button(parent, id, label=label or '', **kwargs)
    if command:
        assert callback is None
        button._pytis_in_button_callback = False
        def callback(e, button=button):
            if button._pytis_in_button_callback:
                # The handler may get invoked recursively and break things,
                # e.g. prevent a PopupEditForm from closing.
                # The recursive invocation may happen at least in wx 2.9 on OS X:
                # Button press or form key action to close a form invokes this
                # callback, form closing generates a close event and that event
                # (for unknown reasons) generates this button event again.
                e.Skip()
            else:
                button._pytis_in_button_callback = True
                try:
                    if command.invoke():
                        if wx.VERSION >= (2, 9):
                            # I don't know whether it behaves well in 2.8,
                            # so let's be on the safe side.
                            e.Skip()
                finally:
                    button._pytis_in_button_callback = False
        if tooltip:
            hotkey = pytis.form.app.keymap.lookup_command(command)
            if hotkey:
                tooltip += ' (' + hotkey_string(hotkey) + ')'
        # TODO: This causes the whole application to freeze when a dialog is closed.
        # if update:
        #     wx_callback(wx.EVT_UPDATE_UI, button, lambda e: e.Enable(command.enabled))
    if callback:
        wx_callback(wx.EVT_BUTTON, button, callback)
    _init_wx_ctrl(button, tooltip=tooltip, enabled=enabled, width=width, height=height)
    return button


def wx_choice(parent, choices, selected=None, tooltip=None, on_change=None,
              enabled=True, size=None, width=None, height=None, _combo=False):
    """Create and setup a choice control.

    This is just a convenience helper to allow choice creation and setup in one
    step.

    Arguments:
      parent: wx parent window.
      choices: A sequence of available choices; the items may be directly
        strings or you can pass a sequence of (LABEL, VALUE) pairs, where VALUE
        is an arbitrary object.  VALUE will be used as choice data and may be
        later retrieved using the control's `GetClientData` method.
      selected: The initially selected item; one of the `choices` items.  If
        (LABEL, VALUE) pairs were used as `choices`, `selected` refers to VALUE,
        otherwise directly to the choice string.
      tooltip: Tooltip string.
      on_change: If specified, the given function will be associated with the
        change event.  The function will be called with `wx.Event` instance as
        first argument.
      enabled: If false, the control will be disabled.
      size: Button size in pixels as a two-tuple (width, height).
      width: Width in pixels, overrides the width given by `size`.
      height: Height in pixels, overrides the height given by `size`.

    Returns:
      A `wx.Choice` instance.

    """
    if _combo:
        cls = wx.ComboBox
        evt = wx.EVT_COMBOBOX
        style = 0
    else:
        cls = wx.Choice
        evt = wx.EVT_CHOICE
        style = wx.CB_READONLY
    if choices and isinstance(choices[0], (tuple, list)):
        labels = [label for label, value in choices]
        values = [value for label, value in choices]
    else:
        assert not choices or isinstance(choices[0], basestring)
        labels = choices
        values = None
    if size is None:
        size = wx.DefaultSize
    ctrl = cls(parent, -1, choices=labels, size=size, style=style)
    ctrl.SetSelection(0)
    if values:
        for i, value in enumerate(values):
            ctrl.SetClientData(i, value)
            if value == selected:
                ctrl.SetSelection(i)
    elif selected:
        ctrl.SetSelection(labels.index(selected))
    if on_change:
        wx_callback(evt, ctrl, on_change)
    _init_wx_ctrl(ctrl, tooltip=tooltip, enabled=enabled, width=width, height=height)
    return ctrl


def wx_combo(parent, choices, **kwargs):
    """Create and setup a combo box control.

    This is just a convenience helper to allow combo box creation and setup in
    one step.

    Arguments are the same as for `wx_choice`.

    Returns:
      A `wx.ComboBox` instance.

    """
    return wx_choice(parent, choices, _combo=True, **kwargs)


def wx_text_ctrl(parent, value=None, tooltip=None, on_key_down=None, on_text=None,
                 length=None, width=None, height=None, readonly=False, enabled=True, _spin=False):
    if _spin:
        cls = wx.SpinCtrl
    else:
        cls = wx.TextCtrl
    ctrl = cls(parent, -1, style=(readonly and wx.TE_READONLY or 0))
    if on_key_down:
        wx_callback(wx.EVT_KEY_DOWN, ctrl, on_key_down)
    if on_text:
        wx_callback(wx.EVT_TEXT, ctrl, on_text)
    wx_callback(wx.EVT_TEXT_PASTE, ctrl, lambda e: paste_from_clipboard(ctrl))
    if value is not None:
        ctrl.SetValue(value)
    if length:
        assert width is None
        width = dlg2px(ctrl, 4 * length + 12)
        if _spin:
            width += 60  # Add space for the spin buttons...
    _init_wx_ctrl(ctrl, tooltip=tooltip, enabled=enabled, width=width, height=height)
    return ctrl


def wx_accessible_name(ctrl, name):
    """Set the name of given control announced by a screen reader.

    Only has effect on macOS, where wx doesn't support it, so Cocoa is called
    directly.  Only needed for controls without a visible label.

    """
    if 'wxOSX-cocoa' not in wx.PlatformInfo:
        return
    # The library is already loaded by wx.
    objc = ctypes.CDLL('/usr/lib/libobjc.dylib')
    objc.objc_getClass.restype = objc.sel_registerName.restype = ctypes.c_void_p
    objc.objc_getClass.argtypes = objc.sel_registerName.argtypes = (ctypes.c_char_p,)

    def send(target, selector, argument, argument_type):
        function = ctypes.CFUNCTYPE(ctypes.c_void_p, ctypes.c_void_p, ctypes.c_void_p,
                                    argument_type)(('objc_msgSend', objc))
        return function(target, objc.sel_registerName(selector), argument)

    string = send(objc.objc_getClass(b'NSString'), b'stringWithUTF8String:',
                  unistr(name).encode('utf-8'), ctypes.c_char_p)
    send(int(ctrl.GetHandle()), b'setAccessibilityLabel:', string, ctypes.c_void_p)


def wx_spin_ctrl(parent, value=None, **kwargs):
    return wx_text_ctrl(parent, value=value, _spin=True, **kwargs)


def wx_checkbox(parent, label=None, tooltip=None, checked=False):
    checkbox = wx.CheckBox(parent, -1, label=label)
    if tooltip is not None:
        checkbox.SetToolTip(unistr(tooltip))
    checkbox.SetValue(checked)
    return checkbox


def help_tooltip(help, spec_name=None, hint=None, width=60, max_lines=20):
    """Return the tooltip text for given help (such as a field description).

    The help is formatted as plain text by
    `pytis.presentation.descriptions.formatted_text()` and shortened to
    'max_lines' lines.  When the tooltip doesn't display the help text fully
    (it was shortened or it contains references, links or images), 'hint' is
    appended to tell the user how to display the complete text.

    Arguments:
      help: The help text (None or empty string is returned unchanged) or a
        pair (descr, details) of `lcg.Content` instances as returned by
        `pytis.presentation.descriptions.Descriptions`.  Only the description
        is displayed in this case (the details when there is no description)
        and the hint is appended when there are details.
      spec_name (Optional[str]): Name of the specification whose help text it
        is (for resolution of references in a help text given as a string).
      hint (Optional[str]): Text appended when the help text is not
        displayed fully.
      width (int): Maximal line width in characters.
      max_lines (int): Maximal number of lines of the help text.

    """
    more = False
    if isinstance(help, tuple):
        descr, details = help
        more = bool(descr and details)
        help = descr or details
    elif help:
        help = pytis.presentation.descriptions.HelpText(help, spec_name)
    if not help:
        return help
    result, complete = pytis.presentation.descriptions.formatted_text(
        help, width=width, max_lines=max_lines,
    )
    complete = complete and not more
    if not complete and hint:
        result += '\n\n' + hint
    return result


def _gtk_toplevel_windows(gtk):
    # Return the list of pointers to all existing 'GtkWindow' instances.
    class GList(ctypes.Structure):
        _fields_ = [('data', ctypes.c_void_p),
                    ('next', ctypes.c_void_p),
                    ('prev', ctypes.c_void_p)]
    gtk.gtk_window_list_toplevels.restype = ctypes.c_void_p
    gtk.g_list_free.argtypes = (ctypes.c_void_p,)
    gtk.g_list_free.restype = None
    windows = []
    first = item = gtk.gtk_window_list_toplevels()
    while item:
        node = ctypes.cast(item, ctypes.POINTER(GList)).contents
        windows.append(node.data)
        item = node.next
    gtk.g_list_free(first)
    return windows


def wx_independent_frame():
    """Return a new `wx.Frame` which can be used while a modal window is displayed.

    A modal window in GTK takes over the input of all windows of the same window
    group, which are all windows of the application by default.  A frame opened
    above it is visible, but can't be scrolled, clicked or closed.  The returned
    frame has its own group.  wx doesn't support window groups, so GTK is called
    directly.  An ordinary frame is returned on other platforms and when GTK
    can't be called.

    """
    if 'gtk3' not in wx.PlatformInfo:
        return wx.Frame(None)
    try:
        # The library is already loaded by wx.
        gtk = ctypes.CDLL('libgtk-3.so.0')
    except OSError as e:
        log(OPERATIONAL, "Can't create an independent window:", str(e))
        return wx.Frame(None)
    # wx doesn't provide the pointer to the 'GtkWindow' of a frame.
    windows = _gtk_toplevel_windows(gtk)
    frame = wx.Frame(None)
    gtk.gtk_window_group_new.restype = ctypes.c_void_p
    gtk.gtk_window_group_add_window.argtypes = (ctypes.c_void_p, ctypes.c_void_p)
    gtk.gtk_window_group_add_window.restype = None
    gtk.g_object_unref.argtypes = (ctypes.c_void_p,)
    gtk.g_object_unref.restype = None
    for window in _gtk_toplevel_windows(gtk):
        if window not in windows:
            group = gtk.gtk_window_group_new()
            gtk.gtk_window_group_add_window(group, window)
            # The group is now owned by its window.
            gtk.g_object_unref(group)
    # wx ignores closing a frame by the window manager while a modal window is
    # displayed unless the frame has the style 'wxTOPLEVEL_EX_DIALOG' (the
    # constant is not available in wxPython).
    frame.SetExtraStyle(frame.GetExtraStyle() | 0x00000008)
    return frame


class TextBrowser(Browser):
    """Browser displaying a text within a dialog or another small window.

    Links to help pages are opened in the help browser, not in this one.

    """
    def _help_handler(self, uri, path, **kwargs):
        # Not from within the browser navigation event handler.
        wx.CallAfter(pytis.form.app.help, uri)


def wx_text_view(parent, content, format=None, width=None, height=None, resources=()):
    """Return a wx widget displaying given text content.

    Arguments:
      content: Text content to be displayed as a string or a `lcg.Content`
        instance.  If string, its formatting must be further specified by the
        argument `format` (see below).
      format: Input format of the text content as one of `TextFormat` constants.
        In case of plain text (`TextFormat.PLAIN`), the text is displayed as is
        in a `wx.TextCtrl` widget.  In case of `TextFormat.HTML`, the HTML
        content is displayed within an embedded HTML `Browser` window.  The
        content can be either a complete document (including `<html>`, `<head>`
        and `<body>` tags) or an HTML fragment (the surrounding tags will be
        added automatically).  In case of `TextFormat.LCG`, the text is first
        processed by LCG Parser and exported into HTML and further treated as
        HTML.
      width: Window width in characters.  If None, the width is automatically
        set to fit the text width (the longest line length) when `format` is
        `TextFormat.PLAIN` or 90 characters for other formats.
      height: Window height in characters.  If None, the height is automatically
        set to fit the text height (number of lines with maximum of 20
        characters) when `format` is `TextFormat.PLAIN` or 30 characters for
        other formats.
      resources: Sequence of `lcg.Resource` instances representing external
        files (such as images or style sheets) used within the content, as
        described in `pytis.util.content()`.  Only applicable when `format` is
        `TextFormat.LCG`.

    """
    import wx
    if format == TextFormat.PLAIN:
        assert isinstance(content, basestring)
        lines = content.splitlines()
        if width is None:
            width = min(max([len(l) for l in lines]), 80)
        if height is None:
            height = min(len(lines), 20)
        style = wx.TE_MULTILINE | wx.TE_DONTWRAP | wx.TE_READONLY
        ctrl = wx.TextCtrl(parent, style=style)
        ctrl.SetValue(content)
        px_width, px_height = char2px(ctrl, width, height)
        # Slightly enlarge the size to avoid scrollbars when not necessary (for small sizes).
        ctrl.SetInitialSize((px_width + 30, px_height + 2))
        return ctrl
    else:
        content = pytis.util.content(content, format=format, resources=resources)
        browser = TextBrowser(parent)
        browser.load_content(content)
        # We can't adjust the default size according to the content size, but since
        browser.SetInitialSize(char2px(browser, width or 90, height or 30))
        return browser


def wx_toolbar(parent, items, small=False):
    """Return `wx.ToolBar` instance created from given specification of items.

    Arguments:
      parent: Parent `wx.Window` instance.
      items: Sequence of toolbar items as `UICommand` instances or such
        sequences (representing groups to be delimited by a separator).
      small: Use small (16x16) icons instead of the toolbar size (see
        `ICON_TYPES`).  Doesn't apply to items with a custom control.
        Probably temporary, used by the toolbars still missing the icons of
        the toolbar size.

    """
    if isinstance(parent, wx.Frame):
        toolbar = parent.CreateToolBar(wx.NO_BORDER | wx.TB_DOCKABLE)
    else:
        toolbar = wx.ToolBar(parent)
    if items and not isinstance(items[0], (tuple, list)):
        items = (items,)
    for i, group in enumerate(items):
        if i != 0:
            toolbar.AddSeparator()
        for item in group:
            command = item.command()
            icon = command_icon(command)
            ctrl = item.ctrl()
            if isinstance(ctrl, tuple):
                ctrl, kwargs = (ctrl[0], copy.copy(ctrl[1]))
            elif ctrl:
                kwargs = {}
            else:
                assert icon is not None, command
                ctrl, kwargs = wx_button, dict(icon=icon, noborder=True,
                                               bitmap=get_icon(icon, target=toolbar,
                                                               type='small' if small
                                                               else 'toolbar'))
            size = tuple(x or 32 for x in kwargs.pop('size', (None, None)))
            tool = toolbar.AddControl(ctrl(toolbar, command=command, size=size, **kwargs))
            toolbar.SetToolShortHelp(tool.GetId(), item.title())
            toolbar.SetToolLongHelp(tool.GetId(), item.descr())  # Doesn't seem to have effect...
            wx_callback(wx.EVT_UPDATE_UI, toolbar.Parent,
                        lambda e, command=command: e.Enable(command.enabled), source=tool)
    toolbar.Realize()
    return toolbar
