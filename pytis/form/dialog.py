# -*- coding: utf-8 -*-

# Copyright (C) 2019-2026 Tomáš Cerha <t.cerha@gmail.com>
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

"""Dialogs for modal user interaction."""
from __future__ import unicode_literals
from __future__ import division
from __future__ import print_function

from past.builtins import basestring
from builtins import range
from future import standard_library

import cgitb
import datetime
import email.utils
import lcg
import math
import os
import sys
import time
import traceback
import wx.adv

import pytis.data
import pytis.form
import pytis.presentation.descriptions
import pytis.util

from pytis.api import app
from pytis.presentation import TextFormat, Command, CheckListItem
from pytis.util import ProgramError, send_mail, public_attr_values

from .command import CommandHandler
from .event import wx_callback
from .screen import (
    KeyHandler, wx_focused_window, wx_text_ctrl, wx_text_view, wx_button, get_icon, Browser,
    char2px,
)

# Needed for subprocess.getstatusoutput (commands.getstatusoutput in Python 2).
standard_library.install_aliases()

_ = pytis.util.translations('pytis-wx')

unistr = type(u'')  # Python 2/3 transition hack.


class Dialog(KeyHandler, CommandHandler, object):
    """Common base class for all dialogs.

    This class defines the public API.  All dialog classes used within Pytis are
    derived from it.

    Creating a dialog instance only sets its properties.  No UI elements are
    created at that point.  Those are created by calling `run` on the instance.

    """
    _HELP_URI = 'help:pytis'
    """URI of the page of the Pytis user guide describing the dialog.

    The command `help` (F1 in the dialog) opens the given page (the whole
    guide by default).

    """

    @classmethod
    def command_handler_instance(cls):
        return pytis.form.app.top_window()

    def __init__(self, parent):
        self._parent = parent
        KeyHandler.__init__(self)
        self._key_guardian = None

    def run(self):
        """Construct the dialog, display it and wait for user interaction.

        The call blocks until the dialog is submitted, typically by pressing one
        of its buttons.

        Returns:
          The result depends on the dialog type.

        """
        return True

    @Command.define
    def close_dialog(self):
        pass

    @Command.define
    def commit_dialog(self, force=False):
        pass

    @Command.define
    def help(self):
        pytis.form.app.help(self._HELP_URI)


class GenericDialog(Dialog):
    """Common base class for more specific dialog classes defined below.

    This class provides some common infrastructure for building dialogs.

    """
    class Button(object):
        def __init__(self, label, value=None, icon=None, descr=None):
            self._label = label
            self._value = value
            self._icon = icon
            self._descr = descr

        def __str__(self):
            return "<Button{}>".format(''.join(' {}={!r}'.format(k[1:], v)
                                               for k, v in self.__dict__.items()))

        def __eq__(self, other):
            if pytis.util.sameclass(self, other):
                return other.value == self.value
            else:
                return NotImplemented

        def __ne__(self, other):
            # Implied automatically in Python 3 so can be removed when dropping Python 2 support.
            return not self.__eq__(other)

        @property
        def label(self):
            return self._label

        @property
        def value(self):
            return self._value

        @property
        def icon(self):
            return self._icon

        @property
        def descr(self):
            return self._descr

    BUTTON_OK = Button(_("Ok"), icon='ok', value=True)
    BUTTON_CANCEL = Button(_("Cancel"), icon='cancel', value=None)

    _BUTTONS = ()
    """Sequence of Button instances representing dialog submit buttons."""
    _DEFAULT_BUTTON = None
    """Initially selected button.

    One of the instances present in `_BUTTONS` or None.  The default button has
    initial focus so it is pressed on Enter and Space keys.  The default button
    press is also simulated on dialog force commit command (Ctrl-Enter) even if
    it does not currently have keyboard focus.

    """

    _STYLE = wx.CAPTION | wx.CLOSE_BOX | wx.MINIMIZE_BOX | wx.SYSTEM_MENU

    _CONTENT_WIDTH = 90
    """Width of the formatted content view in characters."""

    def __init__(self, parent, title=None, content=None):
        """Initialize the dialog.

        Arguments:
          parent: wx parent; `wx.Frame` or `wx.Dialog` instance.
          title: Title to show in the dialog title bar as a string.
          content: Additional content to be displayed under the message in a
            possibly scrollable view.  May be passed as a `lcg.Content` instance
            which is exported and displayed in an HTML component or a string
            which is displayed as plain text.  The height of the view is
            adjusted to the length of the content.  Style sheets may be
            assigned to the content by the argument `resources` of
            `pytis.util.content()`.

        """
        assert isinstance(title, basestring), title
        assert content is None or isinstance(content, (basestring, lcg.Content)), content
        super(GenericDialog, self).__init__(parent)
        self._title = unistr(title)
        self._content = content
        self._shown = False

    def _create_dialog(self):
        """Create the dialog wx instance and build its contents.

        The goal of this method is to assign the wx instance to `self._dialog`
        and initialize its contents.

        The base class creates a `wx.Dialog` and calls
        `_create_dialog_elements`.  Most subclasses will only need to override
        the methods used by `_create_dialog_elements` to build specific dialog
        contents.  Overriding this method may be necessary when another wx class
        is to be used instead of `wx.Dialog`.

        """
        style = self._STYLE
        if self._content is not None:
            style |= wx.RESIZE_BORDER
        self._dialog = dialog = wx.Dialog(self._parent, title=self._title, style=style)
        self._want_focus = None
        self._create_dialog_elements()
        self._handle_keys(dialog)

    def _rebuild(self):
        self._dialog.DestroyChildren()
        self._create_dialog_elements()
        self._dialog.Layout()
        self.focus()

    def _create_dialog_elements(self):
        """Build the dialog UI.

        The main dialog content is created by calling `_create_main_content` and
        content view and submit buttons are appended underneath.

        Most derived classes will just override `_create_main_content` to
        customize dialog appearance.

        """
        dialog = self._dialog
        sizer = wx.BoxSizer(wx.VERTICAL)
        self._create_main_content(sizer)
        if self._content is not None:
            sizer.Add(self._create_content_view(), 1, wx.EXPAND)
        buttons = self._buttons()
        default_button = self._default_button(buttons)
        self._buttons_map = {}
        self._default_button_instance = None
        max_button_height = 0
        if buttons:
            bsizer = wx.BoxSizer()
            bsizer.AddSpacer(30)
            for button in buttons:
                wxbutton = wx_button(dialog, button.label, icon=button.icon, tooltip=button.descr)
                self._buttons_map[wxbutton.Id] = button
                bsizer.Add(wxbutton, 0)
                bsizer.AddSpacer(30)
                wx_callback(wx.EVT_BUTTON, wxbutton, self._on_button)
                self._handle_keys(wxbutton)
                if button == default_button:
                    wxbutton.SetDefault()
                    wxbutton.SetFocus()
                    if not self._want_focus:
                        # Note: Widgets created in _create_main_content() may override self._want_focus.
                        self._want_focus = wxbutton
                    self._default_button_instance = wxbutton
                max_button_height = max(wxbutton.Size.height, max_button_height)
            # Make sure the buttons align nicely even if the icons have different heights.
            for wxid in self._buttons_map:
                wxbutton = wx.FindWindowById(wxid, parent=dialog)
                if wxbutton.Size.height < max_button_height:
                    wxbutton.SetMinSize((wxbutton.MinSize.width, max_button_height))
            sizer.AddSpacer(16)
            sizer.Add(bsizer, 0, wx.CENTER)
        sizer.AddSpacer(16)
        dialog.SetSizer(sizer)
        sizer.Fit(dialog)
        wx_callback(wx.EVT_IDLE, dialog, self._on_idle)

    def _create_content_view(self):
        """Return the wx widget displaying the additional content of the dialog."""
        if isinstance(self._content, basestring):
            view = wx_text_view(self._dialog, self._content, format=TextFormat.PLAIN)
            view.SetMinSize((max(400, view.MinSize.width), max(200, view.MinSize.height)))
            return view
        return wx_text_view(self._dialog, self._content, width=self._CONTENT_WIDTH,
                            height=self._content_height())

    def _content_height(self):
        # Return the height of the formatted content view in characters.  The
        # browser can't fit its size to the content, so the height is estimated
        # from the number of lines of the content formatted as plain text.  The
        # maximum is returned when the text doesn't tell the displayed height.
        def is_text(element):
            if isinstance(element, (lcg.Table, lcg.Figure)):
                return False
            elif isinstance(element, lcg.Container):
                return all(is_text(x) for x in element.content())
            return isinstance(element, (lcg.TextContent,
                                        pytis.presentation.descriptions.StyleLook))
        minimum, maximum = 8, 30
        if not is_text(self._content):
            return maximum
        text, complete = pytis.presentation.descriptions.formatted_text(
            self._content, width=self._CONTENT_WIDTH - 4,
        )
        # A line of text is about 1.5 characters high in the browser, the space
        # between paragraphs (an empty line) 1 character, the page margins 4.5.
        height = 4.5 + sum(1.5 if line else 1 for line in text.splitlines())
        return min(max(int(math.ceil(height)), minimum), maximum)

    def _create_main_content(self, sizer):
        """Create the main dialog content and add it to given top level sizer.

        Builds the main dialog content area above the dialog buttons.

        Arguments:
          sizer: The top level `wx.Sizer` to add content to.

        """
        pass

    def _create_icon(self, icon_id):
        icon = get_icon(icon_id, type='dialog')
        if icon:
            return wx.StaticBitmap(self._dialog, -1, icon)
        else:
            return None

    def _on_idle(self, event):
        event.Skip()
        if self._dialog.IsShown():
            # Note, self._want_focus may be set (not None), but dead (evaluate to False).
            if self._want_focus:
                self._want_focus.SetFocus()
                self._want_focus.SetFocusFromKbd()
                self._want_focus = None
            if not self._shown:
                self._shown = True
                self._on_show()

    def _on_show(self):
        pass

    def _navigate(self):
        nav = wx.NavigationKeyEvent()
        nav.SetDirection(True)
        nav.SetCurrentFocus(self._dialog)
        self._dialog.GetEventHandler().ProcessEvent(nav)

    def _end_modal(self, wxid):
        self._dialog.EndModal(wxid)

    def _on_button(self, event):
        self._end_modal(event.GetId())

    def _buttons(self):
        """Override if static definition through the `_BUTTONS` constant is not enough."""
        return self._BUTTONS

    def _default_button(self, buttons):
        """Override if static definition through `_DEFAULT_BUTTON` constant is not enough."""
        return self._DEFAULT_BUTTON

    def _button(self, wxid):
        """Return the `GenericDialog.Button` instance for given wx button id or None."""
        return self._buttons_map.get(wxid)

    def _is_committable_widget(self, widget):
        # Override to allow certain widgets to commit the whole dialog, when
        # COMMIT_DIALOG command is invoked (from the keyboard).
        return False

    @Command.define
    def commit_dialog(self, force=False):
        widget = wx_focused_window()
        if force and (not widget or widget.Id not in self._buttons_map):
            widget = self._default_button_instance
        if isinstance(widget, wx.Button):
            # Simulate a click on the button.
            widget.Command(wx.CommandEvent(wx.wxEVT_COMMAND_BUTTON_CLICKED, widget.Id))
        elif widget and self._is_committable_widget(widget):
            self._end_modal(widget.Id)
        else:
            self._navigate()

    @Command.define
    def close_dialog(self):
        self._end_modal(wx.ID_CANCEL)

    def _run_dialog(self):
        return self._customize_result(self._dialog.ShowModal())

    def _customize_result(self, wxid):
        """Return the value to be returned by `run` for given wx result.

        Given `wxid` is the integer returned by dialog's `ShowModal`. The
        default implementation returns the value of the dialog button pressed or
        None if the dialog is ended otherwise (usually pressing escape or
        closing by mouse).  May be overridden in derived classes.

        Arguments:
          wxid: Integer returned by the dialog's `ShowModal`.

        Returns:
          The value associated with the pressed button, or None.

        """
        button = self._button(wxid)
        if button:
            return button.value
        else:
            return None

    def run(self):
        """Show the dialog as modal and return its result when closed."""
        self._create_dialog()
        self._dialog.SetFocus()
        result = self._run_dialog()
        self._dialog.Destroy()
        return result

    def focus(self):
        self._dialog.SetFocus()


class Message(GenericDialog):
    """Dialog showing a message and returning a response.

    This class only displays a message and a button to accept the dialog.

    The return value of `run` is simply the label of the button used to end the
    dialog (None if it was closed in another way than by the button).

    """
    ICON_INFO = 'information'
    "Icon for informational messages (light bulb)."
    ICON_QUESTION = 'question'
    "Icon with a question mark."
    ICON_WARNING = 'warning'
    "Icon with an exclamation mark."
    ICON_ERROR = 'error'
    "Icon for error messages."
    ICON_QUIT = 'quit'
    "Icon for exiting the application."
    ICON_RUN = 'execute'
    "Icon for running an application."

    _BUTTONS = (GenericDialog.BUTTON_OK,)
    _DEFAULT_BUTTON = GenericDialog.BUTTON_OK

    def __init__(self, parent, message, title=_("Message"), icon=None, **kwargs):
        """Initialize the dialog.

        Arguments:
          parent: wx parent; `wx.Frame` or `wx.Dialog` instance.
          title: Title to show in the dialog title bar as a string.
          message: The message displayed in the main dialog area as a string
            (newlines respected).
          icon: One of the `ICON_*` constants of the class.

        """
        super(Message, self).__init__(parent, title=title, **kwargs)
        assert icon is None or icon in public_attr_values(self.__class__, prefix='ICON_'), icon
        if message is not None:
            message = unistr(message)
            if not icon:
                # Only supply the default icon if message is given.  This will prevent
                # a useless icon above the 'content' widget.
                icon = self.ICON_INFO
        self._message = message
        self._icon = icon

    def _set_message(self, message):
        dialog = self._dialog
        size = dialog.Size
        self._message_display.SetLabel(message)
        # Allow to expand, but don't shrink back.
        self._message_display.SetMinSize(self._message_display.Size)
        dialog.Sizer.Fit(dialog)
        dialog.Refresh()
        from pytis.util import log, OPERATIONAL
        for i in range(4):
            pytis.form.app.wx_yield(full=True)
        if dialog.Size != size:
            # Needed on wxGTK in order to let the dialog repaint correctly.
            for i in range(10):
                pytis.form.app.wx_yield(full=True)

    def _create_main_content(self, sizer):
        if self._message is not None:
            self._message_display = wx.StaticText(self._dialog, wx.ID_ANY, self._message)
        if self._icon and self._message is not None:
            box = wx.BoxSizer()
            box.Add(self._create_icon(self._icon), 0, wx.RIGHT, 12)
            box.Add(self._message_display, 1, wx.EXPAND | wx.TOP,
                    16 if len(self._message.splitlines()) == 1 else 5)
            sizer.Add(box, 0, wx.EXPAND | wx.ALL, 16)
        elif self._icon:
            sizer.Add(self._create_icon(self._icon), 0, wx.ALL, 16)
        elif self._message is not None:
            sizer.Add(self._message_display, 0, wx.ALL, 16)


class Warning(Message):
    """Dialog for displaying a warning."""

    def __init__(self, parent, message, title=_("Warning"), icon=Message.ICON_WARNING, **kwargs):
        super(Warning, self).__init__(parent, message, title=title, icon=icon, **kwargs)


class Error(Message):
    """Dialog for displaying an error message."""

    def __init__(self, parent, message, title=_("Error"), icon=Message.ICON_ERROR, **kwargs):
        super(Error, self).__init__(parent, message, title=title, icon=icon, **kwargs)


class Question(Message):
    """Dialog asking for answer to given question from list of answers (buttons).

    The available answers are either specified explicitly or the default answers
    are 'Yes' and 'No' ('Yes' being the default).

    With default answers 'Yes'/'No', `run` returns True if the user pressed the
    'Yes' button, False if the user pressed the 'No' button and None otherwise.

    With answers explicitly passed to the constructor, `run` returns the answer
    itself (string) of the pressed button or None.

    """
    BUTTON_YES = GenericDialog.Button(_("Yes"), icon='yes', value=True)
    BUTTON_NO = GenericDialog.Button(_("No"), icon='no', value=False)

    def __init__(self, parent, message, title=_("Question"), icon=Message.ICON_QUESTION,
                 answers=None, default=None, timeout=None, **kwargs):
        """Initialize the dialog.

        Arguments:
          answers: Sequence of available answers to be presented as dialog
            submit buttons.  If None, the default buttons are 'Yes' returning
            True when pressed and 'No' returning False.  If not None the items
            of the sequence may be strings or dictionaries.  If strings, these
            are the labels of dialog submit buttons which return the string
            label itself when pressed.  Using dictionaries allows more control.
            Each dictionary may have the following keys: `label` (string) is the
            button label, `value` is the value returned by the dialog when the
            button is pressed, `descr` is the button tooltip and `icon` is the
            icon name (as in `get_icon`). Only `label` is mandatory, others
            are None by default.
          default: The initially selected answer value.  This means True or
            False for the default answers 'Yes' and 'No', the button label for
            answers passed as strings or the corresponding `value` for the
            answers passed as dictionaries.
          timeout: Dialog timeout in seconds; integer.  When the dialog is shown
            for more than the given time, it gets automatically closed and None
            is returned as the answer.  If None then the dialog is shown until
            user chooses an answer.

        """
        super(Question, self).__init__(parent, message, title=title, icon=icon, **kwargs)
        assert (default is None or answers is None and default in (True, False) or
                default in [a.get('value') if isinstance(a, dict) else a for a in answers])
        self._answers = answers
        self._default = default
        self._timeout = timeout

    def _buttons(self):
        def button(answer):
            if isinstance(answer, dict):
                return self.Button(**answer)
            else:
                return self.Button(answer, value=answer)
        if self._answers is not None:
            return [button(answer) for answer in self._answers]
        else:
            return (self.BUTTON_YES, self.BUTTON_NO)

    def _default_button(self, buttons):
        if self._answers is not None:
            return pytis.util.find(self._default, buttons, lambda b: b.value)
        elif self._default is None or self._default:
            return self.BUTTON_YES
        else:
            return self.BUTTON_NO

    def _create_dialog(self):
        super(Question, self)._create_dialog()
        if self._timeout is not None:
            def destroy():
                try:
                    self._dialog.EndModal(-1000)
                except Exception:
                    # The wx instance of `self` may already be inactive
                    pass
            wx.CallLater(self._timeout * 1000, destroy)


class ProgressDialog(Message):
    """Dialog for execution of a long running operation in progress.

    The dialog is displayed until the operation is finished and may inform the
    user about the progress of the operation visually (by a progress bar) and
    textually (by a gradually updated progress message).

    The operation is launched by executing the method `run` which will block
    until the operation is finished and will return its result.

    This dialog implements the API defined by `pytis.api.Application.run` so
    most of its documentation applies here.

    """
    BUTTON_ABORT = GenericDialog.Button(_("Abort"), icon='cancel')

    def __init__(self, parent, function, args=(), kwargs={},
                 title=_("Operation in progress"), message=_("Please wait..."),
                 show_progress=True, maximum=100, can_abort=False,
                 elapsed_time=False, estimated_time=False, remaining_time=False,
                 time_precision='seconds'):
        """Initialize the dialog.

        Arguments:
          parent: As in the parent class.
          title: As in the parent class.
          function: Function to be called and tracked by the progress dialog.
            The function must accept the `update` callback as its first argument
            unless `show_progress` is false (see the class docstring).
          args: Additional positional arguments to be passed to `function` after
            the `update` callback.
          kwargs: Additional keyword arguments to be passed to `function` after
            the `update` callback.
          message: Initial message displayed above the progress bar.  May be
            changed later by calling the `update` callback with the `message`
            argument.
          show_progress: If false, the dialog doesn't show progress and the
            message can not be updated.  The `function` does not receive the
            `update` callback as the first argument in this case and all the
            remaining arguments are irrelevant (and should not be passed).
          maximum: Integer value determining the range in which the progress is
            tracked (corresponds to 100% progress).
          elapsed_time: If true, show the time from the beginning.
          estimated_time: If true, show the estimated total time.
          remaining_time: If true, show the estimated time to the end.
          time_precision: Elapsed/total/remaining time is by default displayed
            with precision to seconds unless it has non-zero hours, in which
            case it only displays hours and minutes.  Setting this option to
            `'minutes'` (a string literal) will suppress displaying seconds in
            any case.
          can_abort: If true, display the "Abort" button.  Operation abortion
            must be supported by the called operation through the `update`
            callback return value (see the class docstring).

        See the documentation of `pytis.api.Application.run` for more
        information about progress updates and argument relations.

        """
        super(ProgressDialog, self).__init__(parent, message=message or '',
                                             title=title, icon=self.ICON_RUN)
        assert callable(function)
        assert isinstance(args, (tuple, list))
        assert isinstance(kwargs, dict)
        assert show_progress or (not elapsed_time and not estimated_time and
                                 not remaining_time and not can_abort)
        assert time_precision in ('minutes', 'seconds'), time_precision
        self._function = function
        self._args = args
        self._kwargs = kwargs
        self._maximum = maximum
        self._last_progress = 0
        self._show_progress = show_progress
        self._show_elapsed_time = elapsed_time
        self._show_estimated_time = estimated_time
        self._show_remaining_time = remaining_time
        self._time_precision = time_precision
        self._can_abort = can_abort
        self._abort = False
        self._time_display = {}

    def _buttons(self):
        if self._can_abort:
            return (self.BUTTON_ABORT,)
        else:
            return ()

    def _create_main_content(self, sizer):
        super(ProgressDialog, self)._create_main_content(sizer)
        if self._show_progress:
            self._gauge = gauge = wx.Gauge(self._dialog, wx.ID_ANY, range=self._maximum,
                                           style=wx.GA_HORIZONTAL | wx.GA_SMOOTH | wx.GA_PROGRESS)
            gauge.SetMinSize((340, gauge.Size.height))
            gauge.SetValue(0)
            sizer.Add(gauge, 0, wx.EXPAND | wx.LEFT | wx.RIGHT, 16)
            grid = wx.FlexGridSizer(2, 0, 6)
            for display, label, shown in (
                    ('elapsed-time', _("Elapsed time:"), self._show_elapsed_time),
                    ('estimated-time', _("Estimated total time:"), self._show_estimated_time),
                    ('remaining-time', _("Estimated remaining time:"), self._show_remaining_time),
            ):
                if shown:
                    grid.Add(wx.StaticText(self._dialog, wx.ID_ANY, label), 0, wx.ALIGN_RIGHT)
                    ctrl = wx.StaticText(self._dialog, wx.ID_ANY, '', size=(24, 10))
                    self._time_display[display] = ctrl
                    grid.Add(ctrl)
            if grid.ItemCount:
                sizer.Add(grid, 0, wx.LEFT | wx.RIGHT | wx.ALIGN_RIGHT, 20)

    def _show_time(self, display, time):
        try:
            ctrl = self._time_display[display]
        except KeyError:
            pass
        else:
            if time is None:
                formatted = ''
            else:
                minutes, seconds = divmod(int(time), 60)
                hours, minutes = divmod(minutes, 60)
                if hours:
                    fmt = _("{hours} h {minutes} m")
                elif self._time_precision == 'seconds' and not minutes:
                    fmt = _("{seconds} s")
                elif self._time_precision == 'seconds':
                    fmt = _("{minutes} m {seconds} s")
                else:
                    fmt = _("{minutes} m")
                formatted = fmt.format(hours=hours, minutes=minutes, seconds=seconds)
            ctrl.Label = formatted
            size = self._dialog.GetTextExtent(formatted)
            ctrl.SetMinSize((max(size.x, 24), size.y))
            self._dialog.Sizer.Layout()

    def _on_button(self, event):
        if self._button(event.GetId()) == self.BUTTON_ABORT:
            self._abort = True
        else:
            return super(ProgressDialog, self)._on_button(event)

    def _update(self, progress=None, message=None):
        # progress is a number in range from 0 to the 'maximum' passed to the
        # constructor or -1 to switch to indeterminate mode pulsing.
        if message is not None:
            self._set_message(message)
        if progress == -1:
            # Note: Pulsing starts to look good when update is
            # called at least a few times per second.
            self._gauge.Pulse()
        elif progress is not None:
            self._gauge.Value = self._last_progress = max(0, min(progress, self._maximum))
        if self._time_display:
            elapsed_time = time.time() - self._start_time
            self._show_time('elapsed-time', elapsed_time)
            if self._last_progress:
                estimated_time = elapsed_time / self._last_progress * self._maximum
                self._show_time('estimated-time', estimated_time)
                self._show_time('remaining-time', estimated_time - elapsed_time)
        pytis.form.app.wx_yield(full=True)
        return not self._abort

    def _run_dialog(self):
        self._dialog.Show()
        pytis.form.app.wx_yield(full=True)
        if self._time_display:
            self._start_time = time.time()
        args = self._args
        if self._show_progress:
            args = (self._update,) + tuple(args)
        return self._function(*args, **self._kwargs)


class FieldHelp(GenericDialog):
    """Dialog displaying the complete description of a form field.

    The description is displayed formatted as in the help browser, but without
    building the whole help page of the form, so that it is displayed quickly.
    References in the description are links which open the help browser.  The
    button "Show in help browser" opens the field description within the help
    page of the whole form.

    The dialog itself doesn't open the help browser, `run` returns the URI of
    the page to open (None when the dialog was just closed).  Use
    `show_field_help()` to run the dialog and open the page.

    """
    _BUTTON_HELP = GenericDialog.Button(_("Show in help browser"), value='help', icon='help')
    _BUTTON_CLOSE = GenericDialog.Button(_("Close"), icon='cancel', value=None)
    _BUTTONS = (_BUTTON_HELP, _BUTTON_CLOSE)
    _DEFAULT_BUTTON = _BUTTON_CLOSE
    _CONTENT_WIDTH = 84

    class _Exporter(Browser.Exporter):
        _STYLESHEETS = ('default.css', 'pytis-help.css')

    class _Browser(Browser):

        def __init__(self, parent, on_help):
            super(FieldHelp._Browser, self).__init__(parent)
            self._on_help = on_help

        def _help_handler(self, uri, path):
            # Open help links in the help browser, not in the dialog.
            self._on_help(uri)

    def __init__(self, parent, title, content, uri=None):
        """Arguments:

          parent: wx parent; `wx.Frame` or `wx.Dialog` instance.
          title (str): Dialog title (the field label).
          content (lcg.Content): The field description, see
            `pytis.presentation.descriptions.Descriptions.field()`.
          uri (Optional[str]): URI of the field description in the help
            browser, such as 'help:spec/misc.Products#field-price'.  The
            button "Show in help browser" is not displayed when None.

        """
        super(FieldHelp, self).__init__(parent, title=title, content=content)
        self._uri = uri
        self._help_uri = None

    def _buttons(self):
        return self._BUTTONS if self._uri else (self._BUTTON_CLOSE,)

    def _create_content_view(self):
        browser = self._Browser(self._dialog, self._on_help)
        browser.load_content(self._content, exporter_class=self._Exporter)
        browser.SetInitialSize(char2px(browser, self._CONTENT_WIDTH, self._content_height()))
        return browser

    def _on_help(self, uri):
        self._help_uri = uri
        # Not from within the browser navigation event handler.
        wx.CallAfter(self._dialog.EndModal, wx.ID_CANCEL)

    def run(self):
        result = super(FieldHelp, self).run()
        return self._uri if result == 'help' else self._help_uri


def show_field_help(title, content, uri=None):
    """Display the dialog `FieldHelp` and open the help browser when requested by the user.

    The arguments are the same as those of `FieldHelp`.

    """
    help_uri = pytis.form.app.run_dialog(FieldHelp, title, content, uri=uri)
    if help_uri:
        # The help must be opened after 'run_dialog()' returns, as it processes
        # pending events and then passes the focus to the current form, which
        # would cover the help browser.  The delay is needed because the form
        # is activated asynchronously (the dialog is destroyed in idle time).
        wx.CallLater(200, pytis.form.app.help, help_uri)


class Calendar(GenericDialog):
    """Dialog with calendar widget, allowing date selection.

    Date can be preset using constructor argument `date`.  The method `run`
    returns the selected date as a `datetime.datetime` instance or None if the
    dialog was canceled.

    """
    _BUTTONS = (GenericDialog.BUTTON_OK, GenericDialog.BUTTON_CANCEL)
    _DEFAULT_BUTTON = GenericDialog.BUTTON_OK

    def __init__(self, parent, date, title=_("Calendar"), enable_year=True, enable_month=True,
                 monday_first=True):
        """Initialize the dialog.

        If the `date` argument does not contain a string that can be parsed
        using `wx.DateTime.ParseDate`, the date will be set to today's date.

        Arguments:
          parent: As in the parent class.
          title: As in the parent class.
          date: Preset date as a `datetime.datetime` instance.
          enable_year: If true, show the year selector; boolean.
          enable_month: If true, show the month selector; boolean.
          monday_first: If true, Monday is the first day of the week; boolean.

        """
        super(Calendar, self).__init__(parent, title=title)
        # create the calendar
        style = (wx.adv.CAL_SHOW_HOLIDAYS |
                 wx.adv.CAL_SHOW_SURROUNDING_WEEKS)
        if not enable_year:
            style = style | wx.adv.CAL_NO_YEAR_CHANGE
        if not enable_month:
            style = style | wx.adv.CAL_NO_MONTH_CHANGE
        if monday_first:
            style = style | wx.adv.CAL_MONDAY_FIRST
        else:
            style = style | wx.adv.CAL_SUNDAY_FIRST
        self._style = style
        if date is None:
            self._date = pytis.data.Date.datetime()
        else:
            assert isinstance(date, datetime.date), date
            self._date = date

    def _create_main_content(self, sizer):
        cal = wx.adv.GenericCalendarCtrl(self._dialog, -1, style=self._style)
        # This makes year +/- buttons visible, but the calendar is not centered (not nice).
        cal.SetMinSize((cal.Size.width + 40, cal.Size.height))
        wx_date = wx.DateTime()
        if wx_date.ParseDate(str(self._date)) is None:
            wx_date = wx.DateTime_Today()
        wx_callback(wx.adv.EVT_CALENDAR, cal, self._on_calendar)
        self._handle_keys(cal)
        cal.SetDate(wx_date)
        self._cal = cal
        self._want_focus = cal
        sizer.Add(cal, 0, wx.ALL | wx.CENTER, 5)

    def _is_committable_widget(self, widget):
        return super(Calendar, self)._is_committable_widget(widget) or widget == self._cal

    def _customize_result(self, wxid):
        if wxid == self._cal.Id or self._button(wxid) == self.BUTTON_OK:
            date_string = str(self._cal.GetDate().FormatISODate())
            t = pytis.data.Date(format=pytis.data.Date.DEFAULT_FORMAT)
            return t.validate(date_string)[0].value()
        return None

    def _on_calendar(self, event):
        return self._end_modal(self._cal.Id)


class BugReport(GenericDialog):
    """Dialog displaying information about an unhandled exception.

    It is possible to send a bug report by email before closing the dialog.

    The user may close the dialog by choosing between two options:

    - Ignore the exception and try continuing running the program
      (which may not always work).
    - Exit the application.

    The return value of `run` is True if exit is requested or False otherwise.

    """
    BUTTON_IGNORE = GenericDialog.Button(_("Ignore"), value=False, icon='submit',
                                         descr=_("Try to continue as if nothing happened "
                                                 "(may not work)."))
    BUTTON_EXIT = GenericDialog.Button(_("Exit application"), value=True, icon=wx.ART_QUIT,
                                       descr=_("Abort the operation and exit."))

    _BUTTONS = (BUTTON_IGNORE, BUTTON_EXIT)
    _DEFAULT_BUTTON = BUTTON_IGNORE
    _STYLE = GenericDialog._STYLE | wx.RESIZE_BORDER

    def __init__(self, parent, einfo):
        """Initialize the dialog.

        Arguments:
          parent: wx parent window; `wx.Frame` or `wx.Dialog` instance.
          einfo: Exception information as returned by `sys.exc_info`.

        """
        super(BugReport, self).__init__(parent, title=_("Unhandled exception"))
        self._einfo = einfo

    def _create_main_content(self, sizer):
        dialog = self._dialog
        label = wx.StaticText(dialog, -1, _("Program Error"))
        label.SetFont(wx.Font(18, wx.FONTFAMILY_DEFAULT, wx.FONTSTYLE_NORMAL, wx.FONTWEIGHT_BOLD,
                              encoding=wx.FONTENCODING_DEFAULT))
        icon = self._create_icon(Message.ICON_ERROR)
        self._sent = False
        if icon is not None:
            hsizer = wx.BoxSizer(wx.HORIZONTAL)
            hsizer.Add(label, 1, wx.ALIGN_CENTER_VERTICAL)
            hsizer.Add(icon, 0, wx.ALL, 5)
            label = hsizer
        sizer.Add(label, 0, wx.EXPAND | wx.ALL | wx.CENTER, 6)
        sizer.Add(wx.StaticText(dialog, -1, _(
            "Unhandled exception caught. Please, use the button below to report the problem."
        )), 0, wx.EXPAND | wx.ALL | wx.CENTER, 6)

        try:
            # cgitb may fail here resolving attributes...
            html = cgitb.html(self._einfo)
        except Exception:
            html = '<pre>' + ''.join(traceback.format_exception(*self._einfo)) + '</pre>'
        if isinstance(html, bytes):
            # cgitb returns bytes in Python 2...
            html = html.decode('utf-8')

        nb = wx.Notebook(dialog)
        nb.AddPage(wx_text_view(nb, html, format=TextFormat.HTML, width=74, height=14),
                   _("Exception details"))
        nb.AddPage(wx.TextCtrl(nb, value='', name='message', size=(740, 200),
                               style=wx.TE_MULTILINE),
                   _("Your message (optional)"))
        sizer.Add(nb, 1, wx.EXPAND | wx.ALL, 6)

        email_ctrl = wx.TextCtrl(dialog, value=pytis.config.sender_address or '', name='from')
        email_ctrl.SetToolTip(_('Set your address in form "%s" to avoid being asked next time.',
                                _("User interface settings")))
        sizer.Add(wx.StaticText(dialog, -1, _("Your email address:")), 0,
                  wx.TOP | wx.LEFT | wx.RIGHT, 6)
        sizer.Add(email_ctrl, 0, wx.EXPAND | wx.ALL, 6)

        button = wx_button(dialog, label=_("Send error report"), icon='envelope',
                           callback=self._on_send_bug_report)
        button.Bind(wx.EVT_UPDATE_UI, lambda e: e.Enable(bool(
            not self._sent and (pytis.config.sender_address or
                                dialog.FindWindowByName('from').GetValue() != '')
        )))
        hsizer = wx.BoxSizer(wx.HORIZONTAL)
        bitmap = wx.ArtProvider.GetBitmap(wx.ART_TICK_MARK, wx.ART_MESSAGE_BOX, (16, 16))
        icon = wx.StaticBitmap(dialog, -1, bitmap, name='icon')
        icon.Show(False)
        hsizer.Add(icon, 0, wx.ALIGN_CENTER_VERTICAL | wx.RIGHT | wx.LEFT, 6)
        hsizer.Add(wx.StaticText(dialog, -1, "", name='feedback'), 1, wx.ALIGN_CENTER_VERTICAL)
        hsizer.Add(button, 0)
        sizer.Add(hsizer, 0, wx.EXPAND | wx.ALL, 6)
        self._want_focus = button

    def _on_send_bug_report(self, event):
        def get_value(field_name):
            w = self._dialog.FindWindowByName(field_name)
            return  w.GetValue().strip() if w else None
        if not pytis.config.bug_report_address:
            app.message(_("Destination address not known. The configuration option "
                          "`bug_report_address' must be set."))
            return
        sent = pytis.util.send_bug_report(self._einfo, sender=get_value('from'),
                                          message=get_value('message'))
        if sent:
            self._dialog.FindWindowByName('feedback').SetLabel(
                _("The report has been sent successfully.")
            )
            self._dialog.FindWindowByName('icon').Show()
            self._dialog.Sizer.Layout()
            self._sent = True
        else:
            app.error(_("Failed sending error report."))


class CheckListDialog(Message):
    """A question dialog with a list of checkable items.

    The dialog displays a question with a list of items and a checkbox for each
    of the items.  The question is passed as `message` (`content` is allowed too
    as in `Message`).

    When `columns` are given, the items are displayed as a table with one column
    per column label.  Without `columns`, the items are displayed as a plain
    list of labels.

    Table columns are sized to their contents, but never wider than
    `_MAX_COLUMN_WIDTH`.  A value which does not fit is truncated in the
    display and shown in full in a tooltip, so that a single long value (such
    as an error message) doesn't push the remaining columns out of sight.

    The result returned by the `run` method is a sequence of boolean values, one
    for each item of `items` passed to the constructor.  The value is True for
    items which were checked and False for unchecked items.

    """
    _STYLE = GenericDialog._STYLE | wx.RESIZE_BORDER
    _BUTTONS = (GenericDialog.BUTTON_OK, GenericDialog.BUTTON_CANCEL)
    _MAX_COLUMN_WIDTH = 240
    """Maximal width of a table column in pixels."""
    _MAX_SIZE = (1066, 400)
    """Maximal size of the table in pixels; larger contents are scrolled."""
    _CELL_MARGIN = 10
    """Space taken by cell borders in pixels (used to detect truncated values)."""

    def __init__(self, parent, columns=(), items=(), title=_("Select"), message=None,
                 icon=Message.ICON_QUESTION, **kwargs):
        """Initialize the dialog.

        Arguments:
          columns: Sequence of column labels (strings).  When empty, the items
            are displayed as a plain list rather than a table.
          items: A sequence of checkable items.  Each item may be a
            `pytis.presentation.CheckListItem` instance, a string (the item
            label, initially unchecked) or a sequence, where the first value is
            a boolean indicating the initial checkbox state and the following
            values are the displayed item values.  The number of displayed
            values must match the number of `columns` (just one value when
            `columns` are empty).

        """
        super(CheckListDialog, self).__init__(parent, title=title, message=message,
                                              icon=icon, **kwargs)
        assert isinstance(columns, (list, tuple))
        assert isinstance(items, (list, tuple))
        self._columns = columns
        self._items = [self._check_list_item(item) for item in items]
        self._reverting_check = False
        self._tooltip = None

    def _check_list_item(self, item):
        if isinstance(item, basestring):
            item = CheckListItem(item)
        elif not isinstance(item, CheckListItem):
            item = CheckListItem(*item[1:], checked=item[0])
        assert len(item.values) == max(len(self._columns), 1), (item.values, self._columns)
        return item

    def _create_main_content(self, sizer):
        super(CheckListDialog, self)._create_main_content(sizer)
        if self._columns:
            self._checklist = checklist = self._create_check_list_ctrl()
        else:
            self._checklist = checklist = self._create_check_list_box()
        sizer.Add(checklist, 1, wx.EXPAND | wx.ALL, 5)

    def _cell_label(self, value):
        # A multi line value would break the row, so only its first line is displayed.
        # The whole value remains available in the tooltip.
        return unistr(value).split('\n')[0]

    def _create_check_list_ctrl(self):
        checklist = wx.ListCtrl(self._dialog, style=wx.LC_REPORT)
        checklist.EnableCheckBoxes()
        for i, label in enumerate(self._columns):
            checklist.InsertColumn(i, label)
        grayed = wx.SystemSettings.GetColour(wx.SYS_COLOUR_GRAYTEXT)
        for i, item in enumerate(self._items):
            checklist.InsertItem(i, self._cell_label(item.values[0]))
            for j, value in enumerate(item.values[1:]):
                checklist.SetItem(i, j + 1, self._cell_label(value))
            checklist.CheckItem(i, item.checked)
            if not item.enabled:
                checklist.SetItemTextColour(i, grayed)
        for i in range(len(self._columns)):
            # Autosizing to the contents ignores the header label, so use the greater
            # of the two widths to make sure that neither is truncated.
            checklist.SetColumnWidth(i, wx.LIST_AUTOSIZE)
            width = checklist.GetColumnWidth(i)
            checklist.SetColumnWidth(i, wx.LIST_AUTOSIZE_USEHEADER)
            if checklist.GetColumnWidth(i) < width:
                checklist.SetColumnWidth(i, width)
            if checklist.GetColumnWidth(i) > self._MAX_COLUMN_WIDTH:
                checklist.SetColumnWidth(i, self._MAX_COLUMN_WIDTH)
        checklist.SetMinSize(self._check_list_ctrl_size(checklist))
        # Bind the callbacks after the initial setup to avoid reverting the initial states.
        wx_callback(wx.EVT_LIST_ITEM_CHECKED, checklist, self._on_list_item_check)
        wx_callback(wx.EVT_LIST_ITEM_UNCHECKED, checklist, self._on_list_item_check)
        wx_callback(wx.EVT_MOTION, checklist, self._on_list_motion)
        return checklist

    def _on_list_motion(self, event):
        event.Skip()
        checklist = self._checklist
        row, flags, column = checklist.HitTestSubItem(event.Position)
        tooltip = None
        if row >= 0 and column >= 0:
            value = self._items[row].values[column]
            width = checklist.GetTextExtent(self._cell_label(value)).width + self._CELL_MARGIN
            if width > checklist.GetColumnWidth(column):
                tooltip = unistr(value)
        if tooltip != self._tooltip:
            # Setting the tooltip on every motion event would make it blink.
            self._tooltip = tooltip
            if tooltip is None:
                checklist.UnsetToolTip()
            else:
                checklist.SetToolTip(tooltip)

    def _check_list_ctrl_size(self, checklist):
        # Return the size needed to display all items and columns without scrolling,
        # limited to a reasonable maximum for long lists and wide columns.
        if self._items:
            rect = checklist.GetItemRect(0)
            # The top of the first item is just below the column headers.
            height = rect.y + rect.height * len(self._items)
        else:
            height = 80
        width = sum(checklist.GetColumnWidth(i) for i in range(len(self._columns)))
        # Add a few pixels for the control borders.
        height, width = height + 4, width + 4
        max_width, max_height = self._MAX_SIZE
        if height > max_height:
            height = max_height
            width += wx.SystemSettings.GetMetric(wx.SYS_VSCROLL_X)
        return (min(width, max_width), height)

    def _create_check_list_box(self):
        checklist = wx.CheckListBox(
            self._dialog,
            choices=[unistr(item.values[0]) for item in self._items],
        )
        checklist.SetCheckedItems([i for i, item in enumerate(self._items) if item.checked])
        wx_callback(wx.EVT_CHECKLISTBOX, checklist, self._on_list_box_check)
        return checklist

    def _revert_check(self, check, i):
        # The check events are sent after the state is already changed and can not
        # be vetoed, so we revert the state back to the state of a disabled item.
        if not self._items[i].enabled and not self._reverting_check:
            self._reverting_check = True
            try:
                check(i, self._items[i].checked)
            finally:
                self._reverting_check = False

    def _on_list_item_check(self, event):
        self._revert_check(self._checklist.CheckItem, event.GetIndex())

    def _on_list_box_check(self, event):
        self._revert_check(self._checklist.Check, event.GetSelection())

    def _customize_result(self, wxid):
        if self._button(wxid) == self.BUTTON_OK:
            if self._columns:
                is_checked = self._checklist.IsItemChecked
            else:
                is_checked = self._checklist.IsChecked
            return [is_checked(i) for i in range(len(self._items))]
        else:
            return None


class AggregationSetupDialog(GenericDialog):
    """A dialog for setting up an aggregated form.

    The result returned by `run` is a tuple (name, group_by_columns,
    aggregation_columns).

    `name` is a user supplied human readable title of the aggregated view for
    further reference (the values of `group_by_columns` and
    `aggregation_columns` may be stored and further used under this title).

    `group_by_columns` is a sequence of selected group by columns as pairs
    (column_id, function), where function is the name of the grouping function
    from the `grouping_functions` constructor argument or None if the column is
    used directly with no function applied.

    `aggregation_columns` is a sequence of selected aggregation columns as pairs
    (column_id, operation), where operation is the name of the aggregation
    function from the `aggregation_functions` constructor argument.

    """
    _STYLE = GenericDialog._STYLE | wx.RESIZE_BORDER
    _BUTTONS = (GenericDialog.BUTTON_OK, GenericDialog.BUTTON_CANCEL)

    def __init__(self, parent, aggregation_functions, grouping_functions, columns,
                 name, group_by_columns, aggregation_columns, aggregation_valid,
                 title=_("Aggregated view parameters")):
        """Initialize the dialog.

        Arguments:
          parent: wx parent window; `wx.Frame` or `wx.Dialog` instance.
          aggregation_functions: Specification of available aggregation
            functions as a sequence of pairs (operation, label), where operation
            is one of `pytis.data.AGG_*` constants and label is the string title
            of given function.
          grouping_functions: Specification of available functions applicable to
            group by columns in the same format as the
            `pytis.presentation.ViewSpec` argument `grouping_functions`.
          columns: Sequence of available columns as tuples (column_id,
            column_label, column_type).
          aggregation_valid: Function of two arguments (operation, column_type)
            returning true if given aggregation operation is valid for given
            column type and false otherwise.
          name (str): User supplied human readable name as in the result of
            `run` described in the class docstring.
          group_by_columns: Preselected group by columns in the same format as
            in the result of `run` as described in the class docstring.
          aggregation_columns: Preselected aggregation columns in the same
            format as in the result of `run` as described in the class
            docstring.
          title (str): Dialog title.

        """
        super(AggregationSetupDialog, self).__init__(parent, title=title)
        self._aggregation_functions = aggregation_functions
        self._grouping_functions = grouping_functions
        self._columns = columns
        self._aggregation_valid = aggregation_valid
        self._name = name
        self._group_by_columns = group_by_columns
        self._aggregation_columns = aggregation_columns

    def _create_main_content(self, sizer):
        super(AggregationSetupDialog, self)._create_main_content(sizer)
        self._name_control = wx_text_ctrl(self._dialog, value=self._name, length=50,
                                          tooltip=_("Enter the name for saving the view, or "
                                                    "leave empty, if you prefer not to save it."))
        box = wx.BoxSizer(wx.HORIZONTAL)
        box.Add(wx.StaticText(self._dialog, -1, _("Title") + ':'), wx.ALL, 3)
        box.Add(self._name_control)
        sizer.Add(box, 0, wx.EXPAND | wx.ALL, 5)
        panel = wx.ScrolledWindow(self._dialog, style=wx.TAB_TRAVERSAL)
        panel.SetScrollRate(20, 20)
        self._grid = grid = wx.FlexGridSizer(len(self._columns) + 1,
                                             len(self._aggregation_functions) + 2, 2, 6)
        self._grouping_controls = []
        self._aggregation_controls = []
        for label in ['', _("Group by")] + [x[1] for x in self._aggregation_functions]:
            grid.Add(wx.StaticText(panel, -1, label))
        for (column_id, column_label, column_type) in self._columns:
            grid.Add(wx.StaticText(panel, -1, column_label))
            checkbox = wx.CheckBox(panel, -1)
            checkbox.SetValue((column_id, None) in self._group_by_columns)
            self._grouping_controls.append(((column_id, None), checkbox))
            functions = [x for x in self._grouping_functions if isinstance(column_type, x[2])]
            if functions:
                fsizer = wx.BoxSizer(wx.VERTICAL)
                fsizer.Add(checkbox)
                cp = wx.CollapsiblePane(panel, label=_("Function"), style=wx.CP_DEFAULT_STYLE)
                panel.Bind(wx.EVT_COLLAPSIBLEPANE_CHANGED, self._on_collapsiblepane_changed, cp)
                pane = cp.GetPane()
                cpsizer = wx.BoxSizer(wx.VERTICAL)
                collapse = True
                for function, label, input_type, return_type in functions:
                    checkbox = wx.CheckBox(pane, -1, label=label)
                    checked = (column_id, function) in self._group_by_columns
                    checkbox.SetValue(checked)
                    if checked:
                        collapse = False
                    self._grouping_controls.append(((column_id, function), checkbox))
                    cpsizer.Add(checkbox)
                pane.SetSizer(cpsizer)
                cp.Collapse(collapse)
                fsizer.Add(cp)
                grid.Add(fsizer)
            else:
                grid.Add(checkbox)
            for operation, title in self._aggregation_functions:
                checkbox = wx.CheckBox(panel, -1)
                checkbox.SetValue((column_id, operation) in self._aggregation_columns)
                checkbox.Enable(self._aggregation_valid(operation, column_type))
                grid.Add(checkbox)
                self._aggregation_controls.append(((column_id, operation), checkbox))
        panel.SetSizer(grid)
        sizer.Add(panel, 1, wx.EXPAND | wx.ALL, 5)

    def _create_dialog(self):
        dialog = super(AggregationSetupDialog, self)._create_dialog()
        self._resize()
        return dialog

    def _on_collapsiblepane_changed(self, event):
        self._grid.Layout()
        self._resize()

    def _resize(self):
        sizer_size = self._dialog.Sizer.CalcMin()
        grid_size = self._grid.CalcMin()
        size = wx.Size(max(sizer_size.width, grid_size.width + 30),
                       sizer_size.height + grid_size.height)
        size.DecTo(wx.GetDisplaySize() - wx.Size(50, 80))
        self._dialog.SetMinClientSize(size)

    def _on_button(self, event):
        if self._button(event.GetId()) == self.BUTTON_OK:
            self._name = self._name_control.GetValue()
            self._group_by_columns = [spec for spec, checkbox in self._grouping_controls
                                      if checkbox.IsChecked()]
            self._aggregation_columns = [spec for spec, checkbox in self._aggregation_controls
                                         if checkbox.IsChecked()]
            if not self._group_by_columns:
                app.warning(_("You need to select at least one grouping column."))
                return
        return super(AggregationSetupDialog, self)._on_button(event)

    def _customize_result(self, wxid):
        if self._button(wxid) == self.BUTTON_OK:
            return self._name, tuple(self._group_by_columns), tuple(self._aggregation_columns)
        else:
            return None


class ColorSelector(Dialog):
    """Color selection dialog.

    `run` returns the selected color as an `#RRGGBB` string or None if the
    dialog was canceled.

    """

    def __init__(self, parent, color=None):
        """Initialize the dialog.

        Arguments:
          parent: wx parent window; `wx.Frame` or `wx.Dialog` instance.
          color (str): Initial color as an `#RRGGBB` string or None.

        """
        super(ColorSelector, self).__init__(parent)
        assert isinstance(color, basestring) or color is None
        self._color = color

    def run(self):
        if self._color is not None:
            cdata = wx.ColourData()
            cdata.SetColour(self._color)
        else:
            cdata = None
        dialog = wx.ColourDialog(self._parent, cdata)
        self._handle_keys(dialog)
        dialog.SetFocus()
        result = dialog.ShowModal()
        if result == wx.ID_OK:
            color = dialog.GetColourData().GetColour()
        else:
            color = None
        dialog.Destroy()
        if color:
            return '#%02x%02x%02x' % (color.Red(), color.Green(), color.Blue())
        else:
            return None


class FileDialog(Dialog):
    """File selection dialog.

    Displays a dialog with a file browser for selecting one or more files.

    """
    OPEN = 'OPEN'
    """Constant for the 'mode' constructor argument to open an existing file."""
    SAVE = 'SAVE'
    """Constant for the 'mode' constructor argument to enter the name of a file to save."""

    _last_directory = {}

    def __init__(self, parent, title=None, dir=None, file=None, mode=OPEN,
                 wildcards=(_("All files"), "*"),
                 multi=False, overwrite_prompt=True):
        """Initialize the dialog.

        Arguments:
          parent: wx parent; `wx.Frame` or `wx.Dialog` instance.
          title (str): Title to show in the dialog title bar.
          dir (str): Preselected directory name or None.
          file (str): Preselected file name or None.
          mode (str): One of class constants `OPEN` or `SAVE`.
          wildcards: List of file masks and descriptions to filter by; a
            sequence where each odd element is a description and each even
            element is a wildcard string used for filtering when selected; the
            default filtering is by the first pair.  Example: `("BMP files
            (*.bmp)", "*.bmp", "GIF files (*.gif)", "*.gif")`.
          multi (bool): If true, allow selection of multiple files at once
            (returned as a tuple); only relevant when `mode` is `OPEN`.
          overwrite_prompt (bool): If true, selection of an existing file for
            save will invoke an overwrite confirmation dialog; only relevant
            when `mode` is `SAVE`.

        """
        super(FileDialog, self).__init__(parent)
        assert mode in (FileDialog.OPEN, FileDialog.SAVE)
        if title is None:
            title = {(FileDialog.OPEN, False): _("Open file"),
                     (FileDialog.OPEN, True): _("Open files"),
                     (FileDialog.SAVE, False): _("Save file"),
                     (FileDialog.SAVE, True): _("Save files")}[(mode, multi)]
        assert dir is None or isinstance(dir, basestring)
        assert file is None or isinstance(file, basestring)
        self._title = unistr(title)
        self._dir = dir
        self._file = file
        self._mode = mode
        self._wildcards = wildcards
        self._multi = multi
        self._overwrite_prompt = overwrite_prompt

    def run(self):
        directory = self._dir or FileDialog._last_directory.get(self._mode, '')
        style = {FileDialog.OPEN: wx.FD_OPEN,
                 FileDialog.SAVE: wx.FD_SAVE}[self._mode]
        if self._multi and self._mode == FileDialog.OPEN:
            style = style | wx.FD_MULTIPLE
        if self._overwrite_prompt and self._mode == FileDialog.SAVE:
            style = style | wx.FD_OVERWRITE_PROMPT
        dialog = wx.FileDialog(self._parent,
                               message=self._title,
                               defaultDir=directory,
                               defaultFile=self._file or '',
                               # TODO: We may need to construct the wildcards
                               # to be case insensitive, such as '*.[jJ][pP][gG]':
                               wildcard='|'.join(self._wildcards),
                               style=style)
        result = dialog.ShowModal()
        directory = dialog.GetDirectory()
        if self._multi:
            path = tuple(dialog.GetPaths())
        else:
            path = dialog.GetPath()
        dialog.Destroy()
        if result == wx.ID_OK:
            FileDialog._last_directory[self._mode] = directory
            return path
        else:
            return None


class DirDialog(Dialog):
    """Dialog for directory selection.

    Displays a dialog to browse existing directories and also allows creation of
    a new directory.

    """
    _last_directory = None

    def __init__(self, parent, title=_("Directory selection"), path=None):
        """Initialize the dialog.

        Arguments:
          parent: wx parent; `wx.Frame` or `wx.Dialog` instance.
          title (str): Title to show in the dialog title bar.
          path (str): Initial directory or None to use the last selected
            directory.

        """
        super(DirDialog, self).__init__(parent)
        assert isinstance(title, basestring)
        assert path is None or isinstance(path, basestring)
        self._title = unistr(title)
        self._path = path

    def run(self):
        """Show the dialog and return the selected directory path.

        Returns:
          The selected directory path as a string, or None if canceled.

        """
        dialog = wx.DirDialog(self._parent,
                              message=self._title,
                              defaultPath=self._path or DirDialog._last_directory or '',
                              style=wx.DD_DEFAULT_STYLE)
        result = dialog.ShowModal()
        path = dialog.GetPath()
        dialog.Destroy()
        if result == wx.ID_OK:
            DirDialog._last_directory = path
            return path
        else:
            return None
