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

"""Interactive forms for working with data.

The base of all forms is the `Form` class.  This module also contains its
descendants for specific use cases — simple edit forms (for displaying and
editing a single record).  Simple list forms and dual forms are implemented
in separate modules `list` and `dualform`.  See documentation of individual
classes for details.

"""

from __future__ import print_function

from past.builtins import basestring
from builtins import object
from future import standard_library
from future.utils import python_2_unicode_compatible

import codecs
import contextlib
import copy
import functools
import lcg
import re
import sys
import time
import urllib.parse
import wx

import pytis.api
import pytis.data
import pytis.form
import pytis.presentation.references
import pytis.output
import pytis.util

from pytis.api import app
from pytis.presentation import (
    ActionContext, Button, Computer, Editable, Field, FieldSet, GroupSpec,
    Orientation, PresentedRow, PrintAction, Profile, Specification,
    TabGroup, Text, TextFormat, ViewSpec, Menu, MenuItem, MenuSeparator,
    Command, computer, NO_NAVIGATION, SAME_ORIGIN,
)
from pytis.util import (
    ACTION, EVENT, OPERATIONAL, ProgramError, ResolverError, SizedIterator,
    UNDEFINED, find, format_traceback, log, xlist, xtuple,
)

try:
    from typing import Iterator, List, Optional, Union
except ImportError:
    pass

from .event import UserBreakException, wx_callback
from .command import CommandHandler
from .screen import (
    Browser, CallbackHandler, InfoWindow, KeyHandler,
    FileViewer, busy_cursor, dlg2px, char2px, orientation2wx,
    wx_button, wx_focused_window, wx_toolbar, field_size, help_tooltip,
    DEFAULT_WINDOW_BACKGROUND_COLOUR,
)
from .application import (
    Application, db_operation, run_form,
)
from .search import (
    SearchDialog, FilterDialog, SortingDialog,
)
from pytis.dbdefs.db_pytis_statistics import PytisLogForm

# Needed for urllib.parse (urlparse in Python 2).
standard_library.install_aliases()

_ = pytis.util.translations('pytis-wx')

unistr = type(u'')  # Python 2/3 transition hack.


class FormProfile(object):
    """Temporary hack to avoid crashes when unpickling old form profiles."""

    def __init__(self, *args, **kwargs):
        log(OPERATIONAL, "%s instantiated:" % self.__class__.__name__, (args, kwargs))


class FormSettings(FormProfile):
    pass


@pytis.api.implements(pytis.api.Form)
@python_2_unicode_compatible
class Form(pytis.api.APIImplementation, wx.Panel, KeyHandler, CallbackHandler,
           CommandHandler):
    """Common base class for all forms.

    Based on the specification name passed to the constructor, the form asks the
    resolver for the corresponding data and presentation specification. From the
    data specification, a data object is created (an instance of a class derived
    from `pytis.data.Data`).  The data object and the presentation specification
    are stored as instance attributes (`self._view` and `self._data`).

    Instances of classes derived from this class are then created by
    interpreting the presentation specification and operate on data using the
    data object and its API (which is independent of the concrete data source).

    Forms are able to describe their state and later restore it.  The methods
    `save` and `restore` are used for this purpose.

    Used specification functions:

    Attributes:
      print_spec: Sequence of `PrintAction` instances.

    """

    CALL_USER_INTERACTION = 'CALL_USER_INTERACTION'
    """Callback constant for user interaction."""

    _LOG_STATISTICS = True
    DESCR = None

    _focused_form = None

    class InitError(Exception):
        """Exception signalling errors during form initialization."""
        pass

    @classmethod
    def command_handler_instance(cls):
        return pytis.form.app.current_form(inner=False)

    @classmethod
    def descr(cls):
        """Return textual description of the form type as a string."""
        if cls.DESCR is not None:
            return cls.DESCR
        else:
            return cls.__name__

    @classmethod
    def focused_form(cls):
        """Return the currently focused form or None if no form is focused."""
        return cls._focused_form

    def __init__(self, parent, resolver, name, full_init=True, **kwargs):
        """Initialize the instance.

        Arguments:
          parent: Parent wx.Frame instance.
          resolver: Name resolver, instance of `pytis.util.Resolver`.
          name: Resolver specification file name; string.
          guardian: A form (an instance of an arbitrary class) in which this
            form is embedded from the application's structural point of view; if
            not specified, `parent` is used.  This parameter is used, for
            example, when propagating key events "upwards".  Typically, it is
            the form that creates this instance.
          transaction: Transaction to use when manipulating data.
          full_init: If false, don't perform full form initialization.  This
            means performing just necessary wx initialization to make the form
            available without creating its content and data structures.  This is
            useful when you need to define a form and to register it somewhere
            (e.g. as a side form in a wx notebook) without actually showing it
            and without delaying other actions (e.g. because of unnecessary
            expensive querying database views in the hidden form). If this
            option is used, you are fully responsible to call full form
            initialization before the form is actually used for the first time.
            You must do it using `full_init` and you may call the method only
            once for the given form instance.
          **kwargs: See below.

        The resolver is used to obtain the data and presentation specification
        and to subsequently create the data object.  The data object is then
        stored together with the presentation specification as attributes of the
        newly created instance.

        A reference to the resolver itself is also remembered for later use
        (creating additional forms).

        Initialization is split into several steps.  First, all arguments common
        to all form classes are processed.  These are handled by the constructor
        of the base class `Form`.  Their processing should not be overridden in
        derived classes, and no additional arguments should be added.  The
        constructor may be overridden to perform some additional actions, but
        the arguments should not be changed.

        After processing the common arguments, the specifications are loaded and
        the data object is created.

        Then keyword arguments are processed.  Each derived class may define its
        own keyword arguments.  These are processed by overriding the
        `_init_attributes` method.  At that point, it may already use the
        initialized data object and specifications and may initialize additional
        attributes of the class.  The `_init_attributes` method should always
        process only the keyword arguments that are specific to the given class.
        The remaining ones should be passed to the parent class method via
        `**kwargs`.  This should guarantee that all arguments are processed step
        by step.

        Only after processing the constructor arguments and initializing the
        attributes is the actual form content created (see `_create_form`).
        This should be followed in derived classes as well.

        """
        wx.Panel.__init__(self, parent, -1)
        self.SetOwnBackgroundColour(DEFAULT_WINDOW_BACKGROUND_COLOUR)
        self._name = name
        self._hide_form_requested = False
        self._full_init_started = False
        self._full_init_finished = False
        self._full_init_kwargs = dict(kwargs, resolver=resolver, name=name)
        self._restored = True
        if full_init:
            try:
                self.full_init()
            except Exception:
                # Destroy the partially created wx.Panel to avoid leaving a
                # visual remnant (an empty child window) in the parent when
                # form initialization fails (e.g. on a database error).
                self.Destroy()
                raise

    def __str__(self):
        return '<%s for "%s">' % (self.__class__.__name__, self._name)

    def __repr__(self):
        return str(self)

    def _settings_spec_name(self):
        """Return the specification name identifying the stored settings and profiles."""
        return self._name

    def _form_settings_state(self, spec_name):
        """Return the `pytis.form.FormState` instance holding the settings of this form."""
        return pytis.form.app.form_settings_manager.state(spec_name, self._form_name())

    def _form_profiles_accessor(self, spec_name):
        """Return the `pytis.form.FormProfileAccessor` instance of this form."""
        return pytis.form.app.form_profile_manager.accessor(spec_name, self._form_name(),
                                                            self._view, self._data)

    def _full_init(self, resolver, name, guardian=None, transaction=None, **kwargs):
        import pytis.extensions
        start_time = pytis.data.DateTime.now(without_timezone=True)
        self._resolver = resolver
        self._guardian = guardian or self.Parent
        self._governing_transaction = transaction
        KeyHandler.__init__(self)
        CallbackHandler.__init__(self)
        try:
            # Note that some code relies on the order in which these two methods are called.
            self._view = self._create_view_spec()
            self._data = self._create_data_object()
        except (ResolverError, ProgramError):
            log(OPERATIONAL, 'Form initialization error', format_traceback())
            raise self.InitError()
        spec_name = self._settings_spec_name()
        self._settings = self._form_settings_state(spec_name)
        self._saved_profiles = self._form_profiles_accessor(spec_name)
        self._transaction = transaction or self._default_transaction()
        self._init_attributes(**kwargs)
        self._result = None
        try:
            self._create_form()
        except Exception:
            # This is necessary to prevent database connection leaks.
            self._cleanup()
            raise
        show_time = pytis.data.DateTime.now(without_timezone=True)
        if self._LOG_STATISTICS and name and pytis.config.form_statistics:
            pytis.data.dbfunction(PytisLogForm, name, self.__class__.__name__,
                                  info=self._form_log_info(),
                                  t_start=start_time.value(),
                                  t_show=show_time.value(),
                                  )
        wx_callback(wx.EVT_IDLE, self, self._on_idle)
        log(EVENT, 'Form created in %.3fs:' %
            (pytis.data.DateTime.diff_seconds(start_time, show_time),), self)

    def _init_attributes(self):
        """Process constructor keyword arguments and initialize the attributes.

        This method is called in the initial phase of form construction, before
        any UI widget creation, but after initializing specifications and the
        data object.  Derived classes should primarily process their specific
        constructor arguments and initialize instance attributes.  See also the
        constructor documentation for more details.

        """
        pass

    def _create_view_spec(self):
        t = time.time()
        spec = self._resolver.get(self._name, 'view_spec')
        log(EVENT, 'Specification read in %.3fs:' % (time.time() - t), spec)
        assert isinstance(spec, ViewSpec)
        return spec

    def _create_data_object(self):
        return pytis.util.data_object(self._name)

    def _create_form(self):
        # Build the form from its parts.
        sizer = wx.BoxSizer(wx.VERTICAL)
        self.SetSizer(sizer)
        self._create_form_parts()
        sizer.Fit(self)  # Set the size of window `self` to the size of the sizer.

    def _create_form_parts(self):
        pass

    def _form_log_info(self):
        return ''

    def _default_transaction(self):
        return None

    def _open_transaction(self):
        if ((self._transaction is not None and not self._transaction.open() and
             self._transaction is not self._governing_transaction)):
            self._transaction = self._default_transaction()
        return self._transaction

    def _toolbar_commands(self):
        """Return toolbar commands for this form's toolbar as a sequence of command groups.

        The returned sequence of sequences represents command groups which
        should be added to the toolbar with visual separators between individual
        groups.  Items of the inner sequences must be `UICommand` instances.

        """
        # In this class, return those commands from global TOOLBAR_COMMANDS
        # which belong to this form class.
        groups = []
        for group in pytis.form.TOOLBAR_COMMANDS:
            group = [uicmd for uicmd in group if isinstance(self, uicmd.command().definer)]
            if group:
                groups.append(group)
        return groups

    def _create_toolbar(self):
        return wx_toolbar(self, self._toolbar_commands())

    def _form_name(self):
        cls = self.__class__
        module_name = cls.__module__
        if module_name.startswith('pytis.form.'):
            # Make sure the module name is always the same (depending on how
            # modules were imported, it may sometimes be 'pytis.form' and sometimes
            # 'pytis.form.list').
            module_name = 'pytis.form'
        return '%s.%s' % (module_name, cls.__name__)

    def _release_data(self):
        if self._data is not None:
            self._data.sleep()

    def _on_idle(self, event):
        pass

    def _cleanup(self):
        """Perform cleanup before the form is definitively closed."""
        self._cleanup_data()

    def _cleanup_data(self):
        try:
            self._data.close()
        except Exception:
            pass
        self._data = None
        if self._transaction is not None and self._transaction is not self._governing_transaction:
            try:
                self._transaction.rollback()
            except Exception:
                pass

    # Commands

    @Command.define
    def help(self):
        """Show the form help in the help browser."""
        pytis.form.app.help('spec/' + self._name)

    @Command.define
    def leave_form(self):
        """Close the form."""
        def leave():
            pytis.form.app.block_yield(True)
            try:
                return self.close()
            finally:
                pytis.form.app.block_yield(False)
        # We noticed segmentation faults inside wx key event processing
        # when the form had been closed using the Escape key.  Previously,
        # we worked around the problem by executing the leave form command
        # in the idle thread.  As it got a little too complicated, we now
        # try executing it via wx.CallAfter.
        self.Unbind(wx.EVT_IDLE)
        wx.CallAfter(leave)

    # Public methods

    def name(self):
        """Return the form specification name as a string."""
        return self._name

    def _help_text(self, text):
        # Return help text with references replaced by titles, see pytis.help.references.
        if not text:
            return text
        return pytis.presentation.references.plain_text(text, self._name)

    def title(self):
        """Return the form title from the specification as a string."""
        return self._view.title()

    def view_spec(self):
        """Return `ViewSpec` instance corresponding to the form."""
        return self._view

    def guardian(self):
        """Return the key `guardian` passed to the constructor (or `parent`)."""
        return self._guardian

    def check_permission(self, perm, quiet=True):
        """Return true if the current user has given rights to the form's data object.

        Arguments:
          perm: One of the `pytis.data.Permission` class constants.
          quiet: If true, a relevant error message is displayed in the echo area
            when the result is false (the permission is not granted).

        """
        VIEW = pytis.data.Permission.VIEW
        INSERT = pytis.data.Permission.INSERT
        UPDATE = pytis.data.Permission.UPDATE
        DELETE = pytis.data.Permission.DELETE
        EXPORT = pytis.data.Permission.EXPORT
        if perm == DELETE:
            result = app.has_access(self.name(), perm=perm)
        else:
            for col in self._data.columns():
                if app.has_access(self.name(), perm=perm, column=col.id()):
                    result = True
                    break
            else:
                result = False
        if not result and not quiet:
            msg = {
                VIEW: _("You don't have permission to display the form."),
                INSERT: _("You don't have permission to insert a new record."),
                UPDATE: _("You don't have permission to edit the record."),
                DELETE: _("You don't have permission to delete the record."),
                EXPORT: _("You don't have permission to export the table data."),
            }[perm]
            app.echo(msg, kind='error')
        return result

    def set_status(self, field, message):
        """Display the `message` in given `field` of the form's status line.

        Returns:
          True if the form has a status line and it includes the given field.

        """
        return False

    def data(self):
        """Return a new instance of the data object used by the form."""
        return self._create_data_object()

    def full_init(self):
        """Finish initialization of a mostly uninitialized form.

        This must be called before the first use of the form when
        `soft_init=True` was used in the constructor.  It may not be called
        otherwise nor may be called more than once.

        """
        assert not self._full_init_started, "Form initialization called more than once"
        self._full_init_started = True
        kwargs = self._full_init_kwargs
        self._full_init_kwargs = None
        try:
            self._full_init(**kwargs)
        except Exception:
            # The form remains partially initialized for the rest of its life
            # (`initialized()' returns false), so log the cause explicitly.  It
            # is otherwise hard to tell why the form silently does nothing.
            log(OPERATIONAL, "Form initialization failed:", self)
            raise
        self._full_init_finished = True

    def initialization_started(self):
        """Return true iff full form initialization was already attempted.

        If it wasn't, it is necessary to call `full_init` before the form is
        used.  Note that the initialization may still be in progress or it may
        have failed, so a true result doesn't mean that the form may be used
        (see `initialized`).

        """
        return self._full_init_started

    def initialized(self):
        """Return true iff the form is completely initialized and may be used.

        Contrary to `initialization_started()`, which only tells that form
        initialization was already attempted, this method returns true only
        after the initialization successfully finished.  The distinction
        matters, because the form may be only partially initialized even
        though its initialization already started:

          - The initialization is still in progress.  It involves database
            operations during which wx events are processed, so form methods
            may be invoked from event handlers before the form widgets and
            attributes exist.
          - The initialization failed (a database error, a specification
            error, an interruption by the user, ...).  Such a form remains
            partially initialized for the rest of its life.

        Thus only forms for which this method returns true may be used.

        """
        return self._full_init_finished

    def command_enabled(self, command):
        # Prevent tracebacks on Update UI events in uninitialized side forms.
        if not self.initialized():
            return False
        return super(Form, self).command_enabled(command)

    def save(self):
        """Save form state to be able to restore it later when `restore` is called."""
        self._release_data()
        self._restored = False

    def restore(self):
        """Restore form state as previously saved by `save`."""
        # When overriding this method, make sure to only perform any operations
        # when self._restored is False and don't forget to call the parent
        # class method at the end.
        self._restored = True

    def _exit_check(self):
        """Check whether it is ok to close the form.

        Performed on user's attempt to close the form.

        Returns:
          True if the form may be closed or False otherwise.

        """
        return True

    def close(self, force=False):
        """Close the form and destroy all its UI elements.

        If `force` is False, `_exit_check` is performed and closing is only
        really done if it returns True.  If `force` is True, the form is closed
        unconditionally.

        """
        return self._close(force=force)

    def _close(self, force=False):
        if force or self._exit_check():
            self.hide()
            try:
                self._cleanup()
            finally:
                self.Close()
                self.Destroy()
            return True
        else:
            return False

    def show(self):
        """Make the form active for user interaction and display it visually."""
        self.Enable(True)
        self.Show(True)

    def hide(self):
        """Make the form inactive for user interaction and hide it visually."""
        orig_hide_form_requested = self._hide_form_requested
        self._hide_form_requested = True
        try:
            self.defocus()
            self.Enable(False)
            self.Show(False)  # necessary even before closing
        finally:
            self._hide_form_requested = orig_hide_form_requested

    def focus(self):
        """Focus this form."""
        # Ignore focusing of a form which is not (yet) usable.  Focus requests
        # may arrive from event handlers at any time, so see `initialized()'.
        if self.initialized():
            self._focus()

    def _focus(self):
        """Perform the actual form focusing.

        Derived classes should override this method rather than `focus()` to
        keep the guard against operations on partially initialized forms.

        """
        if Form._focused_form:
            Form._focused_form.defocus()
        Form._focused_form = self
        self.SetFocus()

    def defocus(self):
        """Defocus this form."""
        if self.initialized():
            self._defocus()

    def _defocus(self):
        """Perform the actual form defocusing.

        Derived classes should override this method rather than `defocus()` to
        keep the guard against operations on partially initialized forms.

        """
        if Form._focused_form is self:
            Form._focused_form = None

    # Implementation of Public API 'pytis.api.Form'.

    def provider(self):
        # type: () -> pytis.api.Form
        # TODO NOPY2: Remove this override, see the note in 'pytis.api.APIImplementation'.
        return super(Form, self).provider()

    @property
    def api_name(self):
        return self._name

    @property
    def api_title(self):
        return self.title()

    @property
    def api_field(self):
        return None

    @property
    def api_condition(self):
        return None

    @property
    def api_arguments(self):
        return None

    @property
    def api_sorting(self):
        return None

    @property
    def api_profile(self):
        return None

    @property
    def api_query_fields(self):
        return None

    @property
    def api_row(self):
        return None

    @property
    def api_selection(self):
        return None

    def api_refresh(self):
        pass

    @property
    def api_main_form(self):
        return None

    @property
    def api_side_form(self):
        return None

    def api_clear_selection(self):
        pass

    def api_select_row(self, position):
        pass

    def api_activate(self):
        return pytis.form.app.activate_form(self)

    def api_close(self, force=False):
        if self is not pytis.form.app.top_window():
            pytis.form.app.activate_form(self)
        return self.close(force=force)


class InnerForm(Form):
    """A form which handles commands independently even inside a dual form.

    This form class primarily exists to define and dispatch commands.  If the
    current form is a simple form, command processing is delegated to that form.
    If the current form is a dual form, it is necessary to decide whether the
    command should be handled directly by the dual form or by its active
    subform.  Commands defined by the `Form` class are always handled by the
    top-level form (the dual form itself, if the current form is a dual form).

    Commands defined by this class and its derived classes are, however, always
    delegated to the active inner form.

    """
    @classmethod
    def command_handler_instance(cls):
        return pytis.form.app.current_form()

    def _init_attributes(self, **kwargs):
        super(InnerForm, self)._init_attributes(**kwargs)
        # The aggregation menu must be created dynamically, but we can find out just once
        # whether the menu exists for the given form.
        self._has_aggregation_menu = self._aggregation_menu() is not None
        # Print menu is no longer static, so we create it on demand.
        self._print_menu_ = UNDEFINED

    def _on_menu_button(self, items):
        self._run_callback(self.CALL_USER_INTERACTION)
        parent = wx_focused_window()
        if parent:
            pytis.form.app.popup_menu(parent, items, keymap=self._get_keymap())

    def _print_menu(self):
        # Return the list of items for the print menu.
        name = self._name
        try:
            print_spec = list(self._resolver.get(name, 'print_spec') or ())
        except ResolverError:
            print_spec = []
        # Default print currently disabled, since on a huge table it may extensively consume
        # resources and no one is using it anyway...
        # if not print_spec:
        #     print_spec = ((_("Default"), os.path.join('output', name)),)
        db_print_spec = []
        condition = pytis.data.EQ('module', pytis.data.Value(pytis.data.String(), name))
        i = 1
        for row in pytis.extensions.dbselect('printing.UserOutputTemplates', condition=condition):
            template_name = row['specification'].value()
            template_specification = row['module'].value() + '/' + template_name
            print_item = PrintAction('__db_%d' % (i,), template_name, template_specification,)
            print_spec.append(print_item)
            db_print_spec.append((name, template_name,))
            i += 1
        printing_form = 'printing.DirectUserOutputTemplates'
        menu = [MenuItem(p.title(), command=Command(pytis.form.BrowseForm.printout, spec=p))
                for p in print_spec
                if pytis.form.app.action_has_access('print/%s' % (p.dmp_name(),),
                                                    perm=pytis.data.Permission.PRINT)]
        if app.has_access(self.name(), perm=pytis.data.Permission.PRINT):
            menu.append(MenuSeparator())
            menu.append(MenuItem(_("New report"),
                                 command=Command(pytis.form.Application.new_record,
                                                 name=printing_form,
                                                 prefill=dict(module=pytis.data.sval(name)))))
            if db_print_spec:
                mitem = pytis.extensions.run_form_mitem
                edit_submenu = [mitem(label, printing_form, PopupEditForm,
                                      select_row=dict(module=pytis.data.sval(module),
                                                      specification=pytis.data.sval(label)))
                                for module, label in db_print_spec]
                mitem = pytis.extensions.run_procedure_mitem
                delete_submenu = [mitem(label, printing_form, 'delete_template',
                                        module=module, specification=label)
                                  for module, label in db_print_spec]
                menu += [Menu(_("Edit report"), edit_submenu),
                         Menu(_("Delete report"), delete_submenu)]
        return menu

    def _get_print_menu(self):
        if self._print_menu_ is UNDEFINED:
            self._print_menu_ = self._print_menu()
        return self._print_menu_

    def _aggregation_menu(self):
        return None

    def _spec_description(self):
        try:
            description = self._cached_spec_description
        except AttributeError:
            try:
                data = pytis.data.dbtable('e_pytis_help_spec', ('spec_name', 'description', 'help'))
            except pytis.data.DBException:
                description = self._view.description()
            else:
                row = data.row((pytis.data.Value(data.find_column('spec_name').type(),
                                                 self._name),))
                if row:
                    description = row['description'].value()
                else:
                    description = self._view.description()
            self._cached_spec_description = description
        return description

    @Command.define
    def describe(self):
        """Show the form description in a separate window."""
        title = self._view.title()
        description = self._spec_description()
        text = "= " + title + " =\n\n" + description
        InfoWindow(title, text=text, format=TextFormat.LCG)

    def _can_describe(self):
        return self._spec_description() is not None

    @Command.define
    def aggregation_menu(self):
        """Show the aggregation menu for the current form."""
        self._on_menu_button(self._aggregation_menu())

    def _can_aggregation_menu(self):
        return self._has_aggregation_menu

    @Command.define
    def print_menu(self):
        """Show the print menu for the current form."""
        self._on_menu_button(self._get_print_menu())

    def _can_print_menu(self):
        return bool(self._get_print_menu())


class Refreshable(object):
    """Abstract class defining the method `refresh`.

    All forms that can be refreshed from their data source should derive from
    this class and implement the `_refresh` method.

    """
    _block_refresh = 0
    _block_own_refresh = False

    class _BlockRefreshDescriptor(object):
        """Descriptor making block_refresh() behave differently on class vs. instance access.

        Python descriptors intercept attribute lookup via __get__: when `obj is None`,
        the attribute was accessed through the class; otherwise through an instance.

        """
        def __get__(self, obj, objtype=None):
            if obj is None:
                @contextlib.contextmanager
                def block():
                    Refreshable._block_refresh += 1
                    try:
                        yield
                    finally:
                        Refreshable._block_refresh -= 1
                return block
            else:
                @contextlib.contextmanager
                def block():
                    obj._block_own_refresh = True
                    try:
                        yield
                    finally:
                        obj._block_own_refresh = False
                return block

    block_refresh = _BlockRefreshDescriptor()
    block_refresh.__doc__ = """Context manager blocking form refresh within its scope.

        When called on the class (Refreshable.block_refresh()), blocks refresh globally
        for all existing forms. When called on an instance (form.block_refresh()), blocks
        refresh only for that particular form — other forms continue to refresh normally.

        """

    def refresh(self, interactive=False):
        """Refresh form data from its data source.

        Arguments:
          interactive: Indicates whether the refresh was invoked by an explicit
            user request.

        Returns:
          True iff the refresh has been performed.

        """
        if self._block_own_refresh:
            log(OPERATIONAL, "Refresh blocked for this form")
            return
        level = Refreshable._block_refresh
        if level == 0:
            self._refresh(interactive=interactive)
        elif level > 0:
            log(OPERATIONAL, "Refresh blocked:", level)
        else:
            raise ProgramError("Invalid _block_refresh level:", level)

    def _refresh(self, interactive=False):
        """Perform refresh.

        This method should be overridden in derived classes to implement the
        refresh itself.

        """
        pass

    def api_refresh(self):
        self.refresh()


class PopupForm(object):
    """Mixin class displaying the form in a separate (pop-up) frame."""

    def _popup_frame(self, parent):
        """Return the frame instance, creating it if it does not exist yet.

        Arguments:
          parent: Parent window, instance of `wx.Window`.

        """
        try:
            frame = self._popup_frame_
        except AttributeError:
            frame = wx.Dialog(parent, style=self._popup_frame_style())
            self._popup_frame_ = frame
            wx_callback(wx.EVT_CLOSE, frame, self._on_frame_close)
        return frame

    def _popup_frame_style(self):
        return wx.DEFAULT_DIALOG_STYLE

    def _on_frame_close(self, event):
        if self:
            if self._exit_check():
                self.defocus()
                event.Skip()
            else:
                event.Veto()

    def close(self, force=False):
        # This triggers _on_frame_close(), and we finish the rest there.
        return self._popup_frame_.Close(force=force)

    def run(self, lock_key=None):
        """Show the form as a modal dialog.

        Arguments:
          lock_key: Lock the row with the given key.

        """
        if (lock_key is not None and
            (not isinstance(self._data, pytis.data.DBDataDefault) or
             self._data.arguments() is not None)):
            lock_key = None
        try:
            busy_cursor(True)
            try:
                if lock_key is not None:
                    if not self._lock_record(lock_key):
                        return None
                pytis.form.unlock_callbacks()
                frame = self.Parent
                frame.SetTitle(self.title())
                frame.SetClientSize(self.GetSize())
            finally:
                busy_cursor(False)
            frame.ShowModal()
        finally:
            if ((self._governing_transaction is None and self._transaction is not None and
                 self._result is None)):
                db_operation(self._transaction.rollback)
            self._governing_transaction = None
            self._transaction = None
        result = self._result
        self._close(force=True)
        return result


class LookupForm(InnerForm):
    """Form with searching and sorting."""

    UNSORT = 'UNSORT'

    def _init_attributes(self, filter=None, sorting=None, columns=None, grouping=None,
                         profile_id=None, condition=None, arguments=None,
                         query_field_values=None, **kwargs):
        """Process constructor keyword arguments and initialize the attributes.

        Arguments:
          filter: Initial filter condition as a `pytis.data.Operator` instance.
            This filter is indicated to the user and can be modified as any
            other user-defined filter (as opposed to the `condition` defined
            below).  If not None, overrides the filter of the default form
            profile.
          sorting: Specification of initial form sorting in the same format as
            the argument `sorting` of the `Profile` constructor. If not None,
            overrides the sorting of the default form profile.
          columns: Specification of initial form columns in the same format as
            the argument `columns` of the `Profile` constructor. If not None,
            overrides the columns of the default form profile. Columns are
            actually used only by some derived classes (table forms).
          grouping: Specification of initial visual grouping of table rows in
            the same format as the argument `grouping` of the `Profile`
            constructor.  If not None, overrides the grouping of the default
            form profile.  Grouping is actually used only by some derived
            classes (table forms).
          profile_id: Id of the initial profile to be loaded.  If not None, it
            must be one of the available system profiles (defined in
            specification) and the arguments `filter`, `sorting`, `columns`, and
            `grouping` must be None (they are all determined by the profile).
          condition: `pytis.data.Operator` instance filtering the rows of the
            underlying data object.  This filter is not indicated to the user
            nor is there a chance to turn it off.
          arguments: Dictionary of table function call arguments, with function
            argument identifiers as keys and `pytis.data.Value` instances as
            values.  Useful only when the table is actually a row returning
            function, otherwise ignored.
          query_field_values: Sequence of name/value pairs or a dictionary
            containing initial values to be used for query fields (as inner
            Python values, not pytis.data.Value instances).  Only makes sense if
            the form specification defines `query_fields`.  Query fields which
            don't have their initial values defined by this argument will use
            their default value from the query field specification.
          **kwargs: Arguments passed to the parent class.

        If one of `filter`, `sorting`, `columns` or `grouping` is set, an
        additional profile named "Initial Profile" is added to form profiles
        with given parameters and this profile becomes the initial profile
        regardless the default profile specification or user settings.  It is
        not possible to save this profile and no parameters are influenced by
        previous user specific form settings.

        """
        super(LookupForm, self)._init_attributes(**kwargs)
        assert columns is None or isinstance(columns, (list, tuple))
        self._transaction_close_scheduled = False
        # Create a Profile instance representing the form constructor
        # arguments.  Note, that the default profile is not necessarily the
        # initially selected profile.
        self._default_profile = Profile('__default_profile__', _(u"Default profile"))
        self._profiles = self._saved_profiles.load_profiles(self._default_profile)
        if filter or sorting or columns or grouping:
            assert profile_id is None
            # When profile parameters were passed to the constructor, create an
            # additional profile according to these parameters.
            initial_profile = Profile('__constructor_profile__', _(u"Initial profile"),
                                      filter=filter, sorting=sorting, columns=columns,
                                      grouping=grouping)
            self._profiles.insert(0, initial_profile)
        else:
            # Note, that the profile 0 may not be the same as
            # self._default_profile, but a saved user customized version.
            default_profile = self._profiles[0]
            if profile_id:
                assert profile_id in [p.id() for p in self._profiles], profile_id
            else:
                profile_id = (self._settings.initial_profile or
                              self._view.profiles().default())
            if profile_id:
                initial_profile = (find(profile_id, self._profiles, key=lambda p: p.id()) or
                                   default_profile)
            else:
                initial_profile = default_profile
            if initial_profile.errors():
                # This may actually happen only for user defined profiles,
                # because invalid user customized system profiles are replaced
                # by the original system profiles automatically by profile
                # manager when loaded.
                wx.CallAfter(self._handle_invalid_profile, initial_profile)
                initial_profile = self._default_profile
        self._initial_profile = initial_profile
        # Profile instances may contain None values to denote default
        # values.  We need to remember the corresponding real values
        # to be able to compare profiles with the current form state
        # in '_current_profile_changed()'.  We rely on the fact that
        # '_apply_profile_parameters()' substitutes None values by
        # their corresponding default values and we don't want to
        # repeat this logic anywhere else.  Thus we apply the default
        # profile first and store the resulting profile parameters.
        # The user visible initial profile is applied in the later
        # call if necessary.
        self._apply_profile_parameters(self._default_profile)
        self._default_profile_parameters = self._profile_parameters_to_save()
        if initial_profile is not self._default_profile:
            self._apply_profile_parameters(initial_profile)
        self._lf_initial_sorting = self._lf_sorting
        # _lf_condition represents a static condition given by the constructor
        # argument, whereas _lf_filter represents the filtering condition,
        # which is part of the current user profile.  There is also a third
        # condition -- the one defined by the specification, but this one is
        # not visible to the form at all -- it is applied at the level of the
        # data object.
        self._lf_condition = condition
        self._lf_search_condition = None
        self._lf_provider_condition = None
        self._arguments = arguments
        self._query_field_values = query_field_values and dict(query_field_values) or None
        self._apply_providers(initial=True)
        self._lf_select_count_ = None
        self._init_select(async_count=True)

    def _lf_count(self, min_value=None, timeout=None):
        if self._lf_select_count_ is None or isinstance(self._lf_select_count_, int):
            result = self._lf_select_count_
        else:
            count, finished = self._lf_select_count_.count(min_value=min_value, timeout=timeout)
            if finished:
                self._lf_select_count_ = count
            result = count
        return result

    def _new_form_kwargs(self):
        return dict(condition=self._lf_condition, sorting=self._lf_sorting,
                    arguments=self._current_arguments())

    def _form_log_info(self):
        return 'sort=%s, filter=%s' % (self._lf_sorting, self._lf_filter,)

    def _default_sorting(self):
        sorting = self._view.sorting()
        if sorting is None:
            sorting = tuple([(k.id(), pytis.data.DESCENDANT)
                             for k in self._data.key()
                             if self._view.field(k.id()) is not None])
        return sorting

    def _current_condition(self, filter=None, display=False):
        conditions = (self._lf_condition,
                      filter or self._lf_filter,
                      self._lf_provider_condition)
        conditions = [c for c in conditions if c is not None]
        if len(conditions) == 0:
            return None
        elif len(conditions) == 1:
            return conditions[0]
        else:
            return pytis.data.AND(*conditions)

    def _current_arguments(self):
        return self._arguments

    def _query_fields_row(self):
        # This class doesn't support query fields UI.  If the specification
        # defines query fields, their values may be passed to the form
        # constructor as 'query_field_values' argument, otherwise the default
        # field value is used.  See list.py for an overloaded version, which
        # supports query fields UI.
        values = self._query_field_values or {}

        def value(f):
            t = f.type() or pytis.data.String()
            try:
                v = values[f.id()]
            except KeyError:
                v = f.default()
                if callable(v):
                    v = v()
            return pytis.data.Value(t, v)
        return pytis.data.Row([(f.id(), value(f)) for f in self._view.query_fields().fields()])

    def _provider_kwargs(self):
        kwargs = {}
        if self._view.query_fields():
            kwargs['query_fields'] = self._query_fields_row()
        return kwargs

    def _apply_providers(self, initial=False):
        kwargs = self._provider_kwargs()
        if 'query_fields' in kwargs and kwargs['query_fields'] is None:
            # If _query_fields_row() returns None, it means that the
            # query fields are not initialized yet and autoinit is off.
            # This happens during form initialization.  In this case we
            # want to display an empty form without calling the provider
            # functions at all.
            # Note that we want to show empty form even if neither
            # condition_provider nor argument_provider is defined as
            # the application may solely rely on on_apply or use query
            # fields in side form conditions, row styles etc.
            # UNKNOWN_ARGUMENTS result in an empty dummy select without
            # calling the underlying database function.
            self._arguments = self._data.UNKNOWN_ARGUMENTS
            # We use an empty OR() condition (always false) to make the
            # select return no data.  It might seem better to have
            # something like self._data.UNKNOWN_CONDITION, but it doesn't
            # really make much difference in case of tables/views.
            self._lf_provider_condition = pytis.data.OR()
        else:
            argument_provider = self._view.argument_provider()
            if argument_provider:
                self._arguments = argument_provider(**kwargs)
                if initial and self._arguments is None:
                    raise Form.InitError()
            condition_provider = self._view.condition_provider()
            if condition_provider:
                self._lf_provider_condition = condition_provider(**kwargs)
            else:
                # Make sure to unset pytis.data.OR() set above.
                self._lf_provider_condition = None

    def _on_idle(self, event):
        super(LookupForm, self)._on_idle(event)
        if not self._transaction_close_scheduled and not pytis.form.app.headless:
            self._on_idle_close_transactions()
            self._transaction_close_scheduled = True

    def _on_idle_close_transactions(self):
        pytis.data.DBTransactionDefault.close_transactions()
        if self:
            wx.CallLater(1000, self._on_idle_close_transactions)

    def _init_transaction_timeouts(self, data):
        if self._governing_transaction is None:
            def timeout_callback():
                f = pytis.form.app.current_form(inner=False)
                if isinstance(f, pytis.form.CodebookForm) and f is not self:
                    f.close()
                try:
                    data.close()
                    if self._transaction is not None:
                        db_operation(self._transaction.rollback)
                        self._transaction = None
                except pytis.data.DBException:
                    pass
        else:
            timeout_callback = None
        self._transaction_timeout_callback = timeout_callback

    def _init_data_select(self, data, async_count=False):
        self._init_transaction_timeouts(data)
        return data.select(condition=self._current_condition(display=True),
                           columns=self._select_columns(),
                           sort=self._lf_sorting,
                           arguments=self._current_arguments(),
                           transaction=self._open_transaction(), reuse=False,
                           async_count=async_count,
                           timeout_callback=self._transaction_timeout_callback)

    def _init_select(self, async_count=False):
        success, self._lf_select_count_ = db_operation(self._init_data_select, self._data,
                                                       async_count)
        if not success:
            log(EVENT, 'DB operation failed.')
            raise self.InitError()
        # Make sure at least one line is returned (if any is actually present),
        # otherwise segfault may happen when committing an edited line.
        return self._lf_count(timeout=0, min_value=1)

    def _sorting_columns(self):
        return [cid for cid, direction in self._lf_sorting]

    def _sorting_position(self, cid):
        try:
            return self._sorting_columns().index(cid)
        except ValueError:
            return None

    def _sorting_direction(self, cid):
        pos = self._sorting_position(cid)
        if pos is not None:
            return self._lf_sorting[pos][1]
        else:
            return None

    def _lf_sfs_columns(self):
        return pytis.form.sfs_columns(self._view.fields(), self._data)

    def _search(self, condition, direction, row_number=None, report_failure=True,
                initial_shift=False):
        if initial_shift:
            if direction == pytis.data.FORWARD:
                start_row_number = max(row_number - 1, 0)
            else:
                start_row_number = min(row_number + 1, self._lf_count(min_value=(row_number + 1)))
        else:
            start_row_number = row_number
        self._search_adjust_data_position(start_row_number)
        data = self._data
        skip = data.search(condition, direction=direction, transaction=self._open_transaction())
        if skip == 0:
            log(EVENT, 'Record not found')
            if report_failure:
                app.echo(_(u"Record not found"), kind='error')
            result = None
        else:
            if initial_shift:
                if direction == pytis.data.FORWARD:
                    skip = skip + (start_row_number - row_number)
                else:
                    skip = skip + (row_number - start_row_number)
            result = skip
            log(EVENT, 'Record found:', skip)
            self._search_skip(result, direction)
        return result

    def _search_adjust_data_position(self, row_number):
        pass

    def _search_skip(self, skip, direction):
        data = self._data
        data.skip(skip - 1, direction=direction)
        row = data.fetch(direction)
        self._select_row(row)

    @Command.define
    def jump(self):
        """Jump to record."""
        max_value = self._lf_count()
        if max_value > 0:
            result = app.input_form(title=_(u"Jump to record"), fields=(
                Field('row', _("Row number"),
                      type=pytis.data.Integer(not_null=True, minimum=1, maximum=max_value),
                      descr=_("Row number between 1 and %d", max_value)),
            ))
            if result:
                self.select_row(result['row'].value() - 1)

    @Command.define
    def first_record(self):
        """Jump to the first record."""
        self.select_row(0)

    @Command.define
    def last_record(self):
        """Jump to the last record."""
        self.select_row(self._lf_count() - 1)

    @Command.define
    def search(self, next=False, back=False):
        """Search record."""
        condition = self._lf_search_condition
        if condition is not None and next:
            direction = back and pytis.data.BACKWARD or pytis.data.FORWARD
        else:
            with Refreshable.block_refresh():
                direction, condition = pytis.form.app.run_dialog(
                    SearchDialog, self._lf_sfs_columns(), self.current_row(),
                    col=self._current_column_id(),
                    condition=self._lf_search_condition,
                )
        if direction is not None:
            self._lf_search_condition = condition
            self._search(condition, direction)

    def _compute_aggregate(self, operation, column_id, condition):
        condition = self._current_condition(filter=condition)
        return self._data.select_aggregate((operation, column_id), condition,
                                           transaction=self._open_transaction())

    def _filtered_columns(self):
        columns = []

        def analyze(operator):
            for a in operator.args():
                if isinstance(a, pytis.data.Operator):
                    analyze(a)
                elif isinstance(a, basestring) and a not in columns:
                    columns.append(a)
        if self._lf_filter is not None:
            analyze(self._lf_filter)
        return columns

    def _apply_filter(self, condition):
        self._lf_filter = condition
        self._init_select(async_count=False)
        self.select_row(self._current_key())

    def _apply_profile_parameters(self, profile):
        """Set the form state attributes according to given `Profile` instance.

        This method doesn't actually refresh the form display.  It only sets the
        profile related form attributes to match the parameters of given
        profile.  Only the attributes recognized by the class are set in the
        base class.  Derived classes, which also have attributes for other
        profile parameters should override this method to set their specific
        attributes too.

        Note: The attribute `_current_profile` always contains the `Profile`
        instance passed to the last `_apply_profile_parameters` call. It is not
        updated when the form state later changes due to user actions.

        """
        sorting = profile.sorting()
        if sorting is None:
            sorting = self._default_sorting()
        self._current_profile = profile
        self._lf_filter = profile.filter()
        self._lf_sorting = sorting

    def _apply_profile(self, profile, refresh=True):
        """Change the current form state according to given `Profile` instance.

        Call `_apply_profile_parameters` and redraw the form to match the new
        state.

        """
        # BEWARE!  This method is overridden in ListForm without calling the
        # super class method.
        self._apply_profile_parameters(profile)
        self._init_select(async_count=False)
        self.select_row(self._current_key())

    def _create_profile(self, id, title):
        return Profile(id, title, **self._profile_parameters_to_save())

    def _profile_parameters_to_save(self):
        """Return the profile parameters representing the current state of the form.

        The returned dictionary is passed to `Profile` constructor as keyword
        arguments when saving a profile.  Note, that the profile instance stored
        in `self._current_profile` may not have the same parameters if the user
        changed them since he switched to that profile (`self._current_profile`
        instance is not updated when the form state changes, it represents the
        previously saved state).

        """
        return dict(filter=self._lf_filter, sorting=self._lf_sorting)

    def _current_profile_changed(self):
        for param, current_value in self._profile_parameters_to_save().items():
            original_value = getattr(self._current_profile, param)()
            if original_value is None:
                original_value = self._default_profile_parameters[param]
            if self._profile_parameter_changed(param, current_value, original_value):
                return True
        return False

    def _profile_parameter_changed(self, param, current_value, original_value):
        # Allow overriding the comparison in derived classes.
        return current_value != original_value

    def _is_user_defined_profile(self, profile):
        return profile.id().startswith(pytis.form.FormProfileManager.USER_PROFILE_PREFIX)

    def _handle_invalid_profile(self, profile):
        keep, remove = (_(u"Keep"), _(u"Remove"))
        answer = app.question(
            _("User profile \"%s\" is invalid.\n"
              "The form specification has probably changed and the saved\n"
              "profile is incompatible now. You can either remove the profile,\n"
              "or keep it and ask the administrator to update it.", profile.title()),
            title=_("Invalid profile"),
            #icon=Question.ICON_ERROR,
            answers=(keep, remove), default=keep,
            content='\n'.join(['%s: %s' % (param, error) for param, error in profile.errors()]),
        )
        if answer == remove:
            if self._is_user_defined_profile(profile):
                self._profiles.remove(profile)
            else:
                index = self._profiles.index(profile)
                if profile.id() == self._default_profile.id():
                    profile = self._default_profile
                else:
                    profile = find(profile.id(), self._view.profiles().unnest(),
                                   key=lambda p: p.id())
                self._profiles[index] = profile
            self._saved_profiles.delete_profile(profile.id())

    @Command.define
    def apply_profile(self, profile_id):
        """Apply the profile given by profile_id.

        Arguments:
          profile_id (str): Id of the profile to be loaded.  It must be one of
            the available profiles (defined in specification or user defined
            profiles).

        """
        profile = find(profile_id, self._profiles, key=lambda p: p.id())
        if not profile:
            raise ProgramError("Unknown profile '%s'" % profile_id)
        elif profile.errors():
            self._handle_invalid_profile(profile)
        else:
            orig_profile = self._current_profile
            try:
                self._apply_profile(profile)
            except UserBreakException:
                self._apply_profile(orig_profile)
        self.focus()

    @Command.define
    def save_new_profile(self, title):
        """Save the current form state as a new profile."""
        if title in [profile.title() for profile in self._profiles]:
            app.echo(_(u"Profile of this name already exists."), kind='error')
            return
        profile = self._saved_profiles.insert_profile(title, **self._profile_parameters_to_save())
        self._profiles.append(profile)
        self._current_profile = profile
        app.echo(_(u"Profile saved as '%s'.") % title)
        self.focus()

    @Command.define
    def rename_profile(self, title):
        if title in [p.title() for p in self._profiles if p is not self._current_profile]:
            app.echo(_(u"Profile of this name already exists."), kind='error')
            return
        index = self._profiles.index(self._current_profile)
        profile = self._create_profile(self._current_profile.id(), title)
        self._current_profile = self._profiles[index] = profile
        self._saved_profiles.update_profile(self._current_profile)
        app.echo(_(u"Profile saved as '%s'.") % title)
        self.focus()

    def _can_rename_profile(self, title):
        return self._is_user_defined_profile(self._current_profile)

    @Command.define
    def update_profile(self):
        """Update the existing profile according to the current form state."""
        current = self._current_profile
        index = self._profiles.index(current)
        profile = self._create_profile(current.id(), current.title())
        self._profiles[index] = profile
        self._saved_profiles.update_profile(profile)
        self._current_profile = profile

    def _can_update_profile(self):
        return (self._current_profile.id() != '__constructor_profile__' and
                self._current_profile_changed())

    @Command.define
    def delete_profile(self):
        """Delete the current saved profile (only for user profiles)."""
        self._saved_profiles.delete_profile(self._current_profile.id())
        self._profiles.remove(self._current_profile)
        self._apply_profile(self.initial_profile())

    def _can_delete_profile(self):
        return self._is_user_defined_profile(self._current_profile)

    @Command.define
    def reload_profile(self):
        """Reinitialize the form to the last saved state of the current profile."""
        self._apply_profile(self._current_profile)

    def _can_reload_profile(self):
        return self._current_profile_changed()

    @Command.define
    def reset_profile(self):
        """Discard all saved profile changes and load the original settings.

        Only for predefined profiles (defined in specifications).

        """
        index = self._profiles.index(self._current_profile)
        profile_id = self._current_profile.id()
        if profile_id == self._default_profile.id():
            profile = self._default_profile
        elif profile_id == '__constructor_profile__':
            profile = self._initial_profile
        else:
            profile = find(profile_id, self._view.profiles().unnest(), key=lambda p: p.id())
        self._saved_profiles.delete_profile(profile_id)
        self._profiles[index] = profile
        self._apply_profile(profile)

    def _can_reset_profile(self):
        return not self._is_user_defined_profile(self._current_profile)

    @Command.define
    def set_initial_profile(self):
        """Use the current profile as the initial profile on next form startup."""
        self._settings.initial_profile = self._current_profile.id()

    def _can_set_initial_profile(self):
        return self._current_profile.id() not in (self._settings.initial_profile,
                                                  '__constructor_profile__')

    @Command.define
    def export_profiles(self):
        user_profiles = [p for p in self._profiles if self._is_user_defined_profile(p)]
        result = app.checklist(
            _("Select the profiles to be exported:"), title=_("Export profiles"),
            items=[(True, p.title()) for p in user_profiles],
        )
        if result:
            selected_profiles = [p for (checked, p) in zip(result, user_profiles) if checked]
            data = self._saved_profiles.export_profiles(selected_profiles)
            filename = self._name.replace('.', '-') + '-profiles.json'
            app.write_selected_file(data.encode('ascii'), filename, mode='wb')

    def _can_export_profiles(self):
        return any(self._is_user_defined_profile(p) for p in self._profiles)

    @Command.define
    def import_profiles(self):
        f = app.open_selected_file(mode='rb')
        if f:
            with f:
                data = f.read()
            error, profiles = self._saved_profiles.import_profiles(data)
            if error:
                app.error(error)
            else:
                titles = [p.title() for p in self._profiles if self._is_user_defined_profile(p)]
                result = app.checklist(
                    _("Select the profiles to be imported:"), title=_("Import profiles"),
                    items=[(kwargs['title'] not in titles,
                            kwargs['title'] + ((' ' + _("(duplicate title)"))
                                               if kwargs['title'] in titles else ''))
                           for kwargs in profiles],
                )
                if result:
                    for checked, kwargs in zip(result, profiles):
                        if checked:
                            self._profiles.append(self._saved_profiles.insert_profile(**kwargs))

    @Command.define
    def select_filter(self):
        """Open the filtering dialog."""
        perform, condition = pytis.form.app.run_dialog(
            FilterDialog, self._lf_sfs_columns(),
            self.current_row(), self._compute_aggregate,
            col=self._current_column_id(),
            condition=self._lf_filter,
        )
        if perform and condition != self._lf_filter:
            self.apply_filter(condition)

    @Command.define
    def unfilter(self):
        """Discard the active filtering condition."""
        self.apply_filter(None)

    def _can_unfilter(self):
        return self._lf_filter is not None

    @Command.define
    def filter_by_value(self, column_id, value):
        """Filter the form by value of given column on the current row."""
        if column_id not in [c.id() for c in self._lf_sfs_columns()]:
            app.echo(_(u"This column can not be used for filtering."), kind='error')
        else:
            self.apply_filter(pytis.data.EQ(column_id, value), append=True)

    @Command.define
    def sort(self, col=None, direction=None, primary=False):
        """Change sorting.

        Arguments:
          col (str): Column id to add/remove from current sorting or None for
            global changes such as switching sorting completely.
          direction: Sorting direction as one of constants
            `pytis.data.ASCENDENT`, `pytis.data.DESCENDANT` or
            `LookupForm.UNSORT` (remove given column from sorting). If None, a
            dialog is displayed to select sorting interactively.
          primary (bool): If true, given column will be selected as the primary
            (and the only) sorting column.  Otherwise it will be just added to
            the end of current sorting specification.

        """
        sorting = self._determine_sorting(col, direction, primary)
        if sorting is not None and sorting != self._lf_sorting:
            self._lf_sorting = sorting
            self.select_row(self._current_key())
        return sorting

    def _can_sort(self, col=None, direction=None, primary=False):
        # `col` is column identifier.
        sorting_columns = tuple(self._sorting_columns())
        if direction == self.UNSORT:
            return bool(sorting_columns) and (col is None or col in sorting_columns)
        elif direction is not None and col is not None:
            position = self._sorting_position(col)
            current_direction = self._sorting_direction(col)
            if primary:
                return position != 0 or direction != current_direction
            else:
                return position != 0 and direction != current_direction and bool(sorting_columns)
        else:
            return True

    def _determine_sorting(self, col, direction, primary):
        if col is None and direction == self.UNSORT:
            sorting = ()
        elif col is None or direction is None:
            columns = self._lf_sfs_columns()
            if col is None and self._lf_sorting:
                col = self._sorting_columns()[0]
            sorting = pytis.form.app.run_dialog(SortingDialog, columns, self._lf_sorting,
                                                col=col, direction=direction)
            if sorting is None:
                return None
            elif sorting == ():
                sorting = self._lf_initial_sorting
        elif col is not None:
            if ((not self._data.find_column(col) or
                 not self._data.permitted(col, pytis.data.Permission.VIEW))):
                app.echo(_(u"This column can not be used for sorting."), kind='error')
                return None
            position = self._sorting_position(col)
            sorting = xlist(self._lf_sorting)
            if direction == self.UNSORT:
                del sorting[position]
            else:
                assert direction in (pytis.data.ASCENDENT, pytis.data.DESCENDANT)
                new_sort_spec = (col, direction)
                if primary and position != 0:
                    sorting = (new_sort_spec,)
                elif position is None:
                    sorting.append(new_sort_spec)
                else:
                    sorting[position] = new_sort_spec
            sorting = tuple(sorting)
        else:
            raise ProgramError("Invalid sorting arguments:", (col, direction))
        return sorting

    # Regular public methods

    def apply_filter(self, condition, append=False):
        """Apply given filtering condition.

        If `append` is True, add the condition to the current filter, otherwise
        replace the current filter by given condition.

        """
        if append and self._lf_filter:
            condition = pytis.data.AND(self._lf_filter, condition)
        old_filter = self._lf_filter
        start_time = time.time()
        success = False
        try:
            self._apply_filter(condition)
            success = True
        except UserBreakException:
            self._lf_filter = old_filter
            self._apply_filter(self._lf_filter)
        if not self._is_user_defined_profile(self._current_profile) \
                and condition != self._current_profile.filter():
            title = _(u"Unnamed profile")
            profile = find(title, self._profiles, key=lambda p: p.title())
            if profile:
                self._saved_profiles.delete_profile(profile.id())
                self._profiles.remove(profile)
            self.save_new_profile(title)
        log(EVENT, "%s filter application in %.3f seconds" %
            ("Successful" if success else "Unsuccessful", time.time() - start_time,))

    def data(self, init_select=True):
        """Return a new instance of the data object used by the form.

        The instance will have the data select initialized with the current
        profile parameters (filter condition, sorting etc).  This is often
        practical within application defined procedures, which retrieve this
        data object through `RecordForm.Record.data`.

        Arguments:
          init_select (bool): If true the instance will have the data select
            initialized with the current filter condition and all its
            attributes, such as sorting etc.

        """
        data = super(LookupForm, self).data()
        if init_select:
            self._init_data_select(data)
        return data

    def condition(self):
        """Return the specification of the current data selection condition.

        The condition is returned in the format expected by the `condition`
        argument of `pytis.data.Data.select`.

        """
        return self._current_condition()

    def sorting(self):
        """Return the current sorting specification."""
        return self._lf_sorting

    def view(self):
        """Return the form's presentation specification as a `ViewSpec` instance."""
        return self._view

    def profiles(self):
        """Return the current form profiles as a list."""
        return self._profiles

    def current_profile(self):
        """Return the current form profile as a `pytis.presentation.Profile` instance."""
        return self._current_profile

    def initial_profile(self):
        profile_id = self._settings.initial_profile or self._view.profiles().default()
        return find(profile_id, self._profiles, key=lambda p: p.id()) or self._profiles[0]

    # Implementation of Public API 'pytis.api.Form'.

    @property
    def api_condition(self):
        return self._current_condition()

    @property
    def api_arguments(self):
        return self._current_arguments()

    @property
    def api_sorting(self):
        return self._lf_sorting

    @property
    def api_profile(self):
        return self._current_profile

    @property
    def api_query_fields(self):
        @pytis.api.implements(pytis.api.QueryFields)
        class QueryFields(pytis.api.APIImplementation):
            def __init__(self, row):
                self._row = row

            def provider(self):
                # type: () -> pytis.api.QueryFields
                # TODO NOPY2: Remove this override, see 'pytis.api.APIImplementation'.
                return super(QueryFields, self).provider()

            @property
            def api_row(self):
                return self._row
        # TODO: Probably makes sense to keep one QueryFields instance for form life.
        if self._view.query_fields():
            return QueryFields(self._query_fields_row()).provider()
        else:
            return None


class RecordForm(LookupForm):
    """A form capable of displaying the current record in some way."""

    _SINGLE_LINE = False

    CALL_SELECTION = 'CALL_SELECTION'
    """Callback constant for record selection (change of the current record).

    The callback function receives the newly selected record as a
    `RecordForm.Record` instance.

    """
    class Record(PresentedRow):
        """`pytis.presentation.PresentedRow` extension allowing access to the public form API from application code."""

        def __init__(self, form, *args, **kwargs):
            self._form = form
            super(RecordForm.Record, self).__init__(*args, **kwargs)

        @property
        def form(self):
            """Return a pytis.api.Form representation of the form this row comes from."""
            return self._form.provider()

        def data(self, init_select=True):
            # Return a new instance rather than exposing the internally used data object.
            # This instance will also have the select initialized in LookupForm.
            return self._form.data(init_select=init_select)


    class Selection(object):
        """Iterator over a set of selected form rows.

        Concrete subclasses (such as `ListForm.Selection`) implement row
        retrieval via `_next_record`.  The base implementation is always empty
        and serves as a stub for forms that do not support selection.

        Write operations performed by an action handler must use a separate
        data object (obtained via `PresentedRow.data` or `Form.data`) to avoid
        closing the underlying cursor.

        """

        def __init__(self, form, length):
            # type: (RecordForm, int) -> None
            self._form = form
            self._length = length
            self._processed = 0
            self._invalidated = False

        def __iter__(self):
            # type: () -> Iterator[PresentedRow]
            return self

        def __len__(self):
            # type: () -> int
            return self._length

        def __next__(self):
            # type: () -> PresentedRow
            raise StopIteration

        next = __next__  # for Python 2

        @property
        def processed(self):
            # type: () -> int
            """Number of rows successfully yielded so far."""
            return self._processed

        @property
        def invalidated(self):
            # type: () -> bool
            """True if iteration was cut short by a database connection loss.

            When the server closes an idle transaction (e.g. due to
            `idle_in_transaction_session_timeout`), pytis transparently
            reopens the connection but the original cursor is gone.  The
            selection is then invalidated: iteration stops, an error is
            displayed, and this property is set to `True`.

            Handlers can use this to distinguish a system interruption from
            an intentional early exit (e.g. user cancelling via a dialog):

            ```python
            for row in selection:
                ...
            if selection.invalidated:
                # system error — cursor was lost
            elif selection.processed != len(selection):
                # handler exited early intentionally
            ```

            """
            return self._invalidated

        @property
        def form(self):
            # type: () -> pytis.api.Form
            """Return the `pytis.api.Form` representation of the originating form.

            This allows action handlers to access the form API when this
            iterator is passed as an argument (e.g. for
            `pytis.presentation.ActionContext.SELECTION`).

            """
            return self._form.provider()


    def _init_attributes(self, prefill=None, select_row=None, _new=False, **kwargs):
        """Process constructor keyword arguments and initialize the attributes.

        Arguments:
          prefill: A dictionary of values used to prefill the current form row.
            The meaning is the same as for the same `PresentedRow` constructor
            argument.
          select_row: The initially selected row.  Same as the argument
            `position` of `select_row`.
          **kwargs: Arguments passed to the parent class.

        """
        assert prefill is None or isinstance(prefill, dict)
        self._prefill = prefill
        self._select_row_argument = select_row
        self._initial_select_row_called = False
        self._action_access_groups_cache = {}
        super(RecordForm, self)._init_attributes(**kwargs)
        if select_row is not None:
            row = self._find_row(select_row)
            # assert row is not None, select_row
            if not row:
                # TODO: This has not been caught in the past, but it may lead to some
                # non-trivial debugging when select_row is invalid for some reason.
                # It seems an assertion would be appropriate here, but that might also
                # break things.  So for now we at least log the problem.
                log(OPERATIONAL, "Record referenced by select_row not found:", select_row)
        else:
            row = None
        self._row = self.record(row, prefill=prefill, new=_new)

    def _on_idle(self, event):
        super(RecordForm, self)._on_idle(event)
        if not self._initial_select_row_called:
            self._initial_select_row_called = True
            self._initial_select_row()

    def _initial_select_row(self):
        # The initial select_row() call is important mainly for the case
        # that the row corresponding to the 'select_row' argument does
        # not exist (which is ignored by self._find_row() called from
        # _init_attributes()).  This method must be called from _on_idle()
        # because it may call _apply_profile() which requires the grid
        # to be fully initialized in BrowseForm.
        if self._select_row_argument is not None:
            self.select_row(self._select_row_argument)

    def _signal_update(self):
        pass

    def _select_columns(self):
        return None

    def _find_row_by_number(self, row_number):
        # row_number starts at 0
        data = self._data
        current_row_number = data.last_row_number()

        def find():
            data.rewind()
            data.skip(row_number)
            return data.fetchone()

        def cleanup():
            data.rewind()
            data.skip(current_row_number + 1)

        success, row = db_operation(find)
        db_operation(cleanup)
        if not success or not row:
            return None
        else:
            return row

    def _find_row_by_values(self, values):
        data = self._data
        current_row_number = data.last_row_number()

        def find():
            try:
                data.rewind()
                position = data.search(pytis.data.AND(*[pytis.data.EQ(key, value)
                                                        for key, value in values]),
                                       transaction=self._open_transaction(),
                                       arguments=self._current_arguments())
                if position == 0:
                    return None
                else:
                    data.skip(position - 1)
                    return data.fetchone()
            finally:
                data.rewind()
                data.skip(current_row_number + 1)

        success, row = db_operation(find)
        if not success or not row:
            return None
        else:
            return row

    def _get_row_number(self, row):
        """Return the row number corresponding to the given `pytis.data.Row` instance.

        If no matching row is found, return `None`.

        """
        data = self._data
        key = data.key()[0].id()

        def dbop():
            data.rewind()
            return data.search(pytis.data.EQ(key, row[key]),
                               transaction=self._open_transaction(),
                               arguments=self._current_arguments())
        try:
            success, result = db_operation(dbop)
        except pytis.data.Data.UnsupportedOperation:    # MemData
            key_value = row[key].value()
            with data.rows(arguments=self._current_arguments()) as rows:
                for i, r in enumerate(rows):
                    if r[key].value() == key_value:
                        success, result = True, i + 1
                        break
                else:
                    success, result = False, 0
        if not success or result == 0:
            return None
        else:
            return result - 1

    def _find_row(self, position):
        # Return the data row instance corresponding to the given 'select_row()' argument.
        if position is None or isinstance(position, pytis.data.Row):
            row = position
        elif isinstance(position, int):
            row = self._find_row_by_number(position)
        elif isinstance(position, (tuple, pytis.data.Value)):
            row = self._find_row_by_values(zip([c.id() for c in self._data.key()],
                                               xtuple(position)))
        elif isinstance(position, dict):
            row = self._find_row_by_values(position.items())
        else:
            raise ProgramError("Invalid 'position':", position)
        return row

    def _select_row(self, row):
        # Set the form data according to the given *data* row.
        self._row.set_row(row)
        self._run_callback(self.CALL_SELECTION, self._row)
        return True

    def _current_key(self):
        the_row = self.current_row()
        if the_row is not None:
            data_row = the_row.original_row(initialized=False)
            if data_row is None:
                data_row = the_row.row()
            return data_row.columns([c.id() for c in self._data.key()])
        return None

    def _current_column_id(self):
        return None

    def _new_form_kwargs(self):
        return dict(arguments=self._current_arguments())

    def _lock_record(self, key):
        success, locked = db_operation(self._data.lock_row, key,
                                       transaction=self._open_transaction())
        if success and locked is not None:
            log(EVENT, 'Record is locked')
            app.message(title=_(u"The record is locked."),
                        message=(_(u"The record is locked.") + '\n\n' +
                                 _(u"Another user is currently editing this record.\n"
                                   u"Please, try repeating the action later.")))
            return False
        else:
            return True

    def _on_closed_connection(self):
        app.error(_("The database connection was closed because of long inactivity.") +
                  "\n" + _("Please close the form using the Cancel button."))

    def _check_record(self, row):
        # Perform integrity checks for the given PresentedRow instance.
        fields = [f.id() for f in self._view.fields()]
        for check in self._view.check():
            try:
                result = check(row)
            except (pytis.data.DBRetryException, pytis.data.DBSystemException):
                self._on_closed_connection()
                return False, None, None
            if result is not None:
                if isinstance(result, (tuple, list)):
                    # ViewSpec.check may return a pair (field_id, message).
                    field_id, msg = result
                elif result in fields:
                    # An older ViewSpec.check definition allowed printing the
                    # message inside the check function and returning only
                    # field_id, so we don't print anything to avoid overwriting
                    # the already displayed message.
                    field_id, msg = result, None
                else:
                    # Otherwise ViewSpec.check returns an error message.
                    field_id, msg = None, result
                log(EVENT, 'Integrity check failed:', field_id)
                return False, field_id, msg
        return True, None, None

    def _record_data(self, row, permission=None, updated=False):
        # We must retrieve all the values first in order to recompute all
        # fields, even those that are not present in the form. Only then we
        # can filter them to keep only those that actually changed.
        rdata = [(f.id(), pytis.data.Value.reconceal(row[f.id()])) for f in row.fields()
                 if self._data.find_column(f.id()) is not None and
                 (permission is None or self._data.permitted(f.id(), permission))]
        if updated:
            original_row = row.original_row(initialized=False)
            rdata = [(key, value) for (key, value) in rdata
                     if original_row[key].value() != value.value()]
        return pytis.data.Row(rdata)

    def _row_copy_prefill(self, the_row):
        # Create a copy of the row, but exclude key columns and computed
        # columns which depend on key columns.
        if the_row:
            keys = [c.id() for c in self._data.key()]
            prefill = {}
            for cid in the_row.keys():
                fspec = self._view.field(cid)
                if cid in keys or fspec.nocopy():
                    continue
                comp = fspec.computer()
                if comp:
                    skip = False
                    for dep in comp.depends():
                        if dep in keys:
                            skip = True
                            break
                    if skip:
                        continue
                prefill[cid] = the_row[cid]
        else:
            prefill = {}
        return prefill

    def _dualform(self):
        # If the form is part of a dual form, return it; otherwise return None.
        top = pytis.form.app.top_window()
        if isinstance(top, pytis.form.DualForm):
            main, side = top.main_form(), top.side_form()
            if self in (main, side):
                return top
            if isinstance(side, pytis.form.MultiForm) and self in side.forms():
                return top
        return None

    def _secondary_context_form(self):
        dual_form = self._dualform()
        if dual_form:
            if dual_form.main_form() is self:
                form = dual_form.side_form()
                if isinstance(form, pytis.form.MultiForm):
                    form = form.active_form()
            else:
                form = dual_form.main_form()
        else:
            form = None
        if isinstance(form, RecordForm):
            return form
        else:
            return None

    def _context_action_args(self, context, secondary_context=None):
        if context == ActionContext.RECORD:
            args = (self.current_row(),)
        elif context == ActionContext.SELECTION:
            args = (self.selected_rows(fallback_to_current_row=True),)
        elif context == ActionContext.GLOBAL:
            args = (self.provider(),)
        else:
            raise ProgramError("Unsupported action context:", context)
        if secondary_context is not None:
            form = self._secondary_context_form()
            if form is None:
                args += (None,)
            elif secondary_context == ActionContext.RECORD:
                args += (form.current_row(),)
            elif secondary_context == ActionContext.SELECTION:
                args += (form.selected_rows(fallback_to_current_row=True),)
            else:
                raise ProgramError("Unsupported action secondary context:", secondary_context)
        return args

    def _cleanup(self):
        super(RecordForm, self)._cleanup()
        # PresentedRow may contain references to data objects.
        self._row = None

    # Commands

    @Command.define
    def new_record(self, copy=False, prefill=None):
        """Insert a new record using a popup form."""
        if not self.check_permission(pytis.data.Permission.INSERT, quiet=False):
            return False
        layout_field_ids = self._view.layout().order()
        for field in self._view.fields():
            if field is None:
                continue
            fid = field.id()
            if fid not in layout_field_ids:
                continue
            codebook = field.codebook()
            if codebook and not app.has_access(codebook) and field.computer() is None:
                editable = field.editable()
                if callable(editable):
                    editable = editable(self._row)
                if not editable:
                    continue
                if self._row[fid].type().not_null():
                    app.error(_(u"This form contains the mandatory field %s,\n"
                                u"but you don't have access to its codebook values.",
                                field.label()) + '\n' +
                              _(u"Please contact the access rights administrator."))
                    return False
                else:
                    app.warning(_(u"This form contains the field %s,\n"
                                  u"but you don't have access to its codebook values.",
                                  field.label()) + '\n' +
                                _(u"Please contact the access rights administrator."))
            crypto_name = field.crypto_name()
            if ((crypto_name and self._row[fid].type().not_null() and
                 crypto_name not in app.decrypted_areas())):
                app.error(_(u"This form contains the mandatory field %s,\n"
                            u"but this field is encrypted and the encryption "
                            u"area '%s' has not been unlocked.",
                            field.label(), crypto_name))
                return False

        import copy as copy_
        if prefill is None:
            prefill = self._prefill and copy_.copy(self._prefill) or {}
        if copy:
            copied_row = self.current_row()
            prefill.update(self._row_copy_prefill(copied_row))
        else:
            copied_row = None
        result = app.new_record(self._name, prefill=prefill, copied_row=copied_row)
        if result:
            if not self.select_row(result.row(), quiet=True):
                app.warning(_(u"The inserted record didn't appear in the current view."))

    @Command.define
    def edit_record(self):
        """Edit the current record in a popup form."""
        if not self.check_permission(pytis.data.Permission.UPDATE, quiet=False):
            return
        row = self.current_row()
        app.edit_record(self._name, row, transaction=row.transaction())
        # TODO: This is here only for the case that 'on_edit_record()'
        # was processed without actually opening an edit form. Maybe we
        # should require 'on_edit_record()' to call 'app.refresh()' manually
        # if needed, because in most cases it is redundant and only causes
        # an unnecessary delay.
        self._signal_update()

    def _can_edit_record(self):
        return self.current_row() is not None

    @Command.define
    def delete_record(self):
        """Delete the current record from the database."""
        # The return value is used in derived classes!
        if not self.check_permission(pytis.data.Permission.DELETE, quiet=False):
            return False
        if app.delete_record(self._name, self.current_row(), transaction=self._transaction):
            self._signal_update()
            return True
        else:
            return False

    def _can_delete_record(self):
        return self.current_row() is not None

    @Command.define
    def refresh_db(self):
        """Refresh the underlying database object."""
        self._data.refresh()
        self.refresh()

    @Command.define
    def context_action(self, action):
        """Invoke a context menu action on the current form record."""
        args = self._context_action_args(action.context(), action.secondary_context())
        kwargs = action.kwargs()
        log(EVENT, 'Calling context action handler:', (args, kwargs))
        # Block own refresh during handler execution: displaying a form or
        # performing a database write can trigger a refresh, which resets the
        # data cursor (selection_id) and invalidates any row iterator the
        # handler might be holding across the action's lifetime
        # (see ListForm.Selecton).
        with self.block_refresh():
            action.handler()(*args, **kwargs)
        if action.context() == ActionContext.SELECTION:
            # Clear row selection to avoid problems when the context action modifies
            # selected rows and some of them disappear from the form because
            # they no longer match the current filter. In that case the grid behaves
            # inconsistently: the selection sometimes moves to other rows and
            # sometimes it contains invalid row numbers.
            self.clear_selection()
        dual = self._dualform()
        if dual:
            # If we are part of a dual form, refresh the whole form (a bit hacky).
            dual.refresh()
        else:
            self.refresh()
        return True

    def _can_context_action(self, action):
        if pytis.config.use_dmp_rights:
            try:
                access_groups = self._action_access_groups_cache[action.id()]
            except KeyError:
                rights = Specification.data_access_rights('action/%s/%s' % (action.id(),
                                                                            self._name))
                if rights is None:
                    access_groups = None
                else:
                    access_groups = rights.permitted_groups(pytis.data.Permission.CALL, None)
                    if None in access_groups:
                        access_groups = None
                self._action_access_groups_cache[action.id()] = access_groups
        else:
            access_groups = action.access_groups()
        if not pytis.data.is_in_groups(access_groups):
            return False
        enabled = action.enabled()
        if callable(enabled):
            args = self._context_action_args(action.context(), action.secondary_context())
            kwargs = action.kwargs()
            return enabled(*args, **kwargs)
        else:
            return enabled

    @Command.define
    def import_interactive(self):
        """Interactively import data from a CSV file (confirm each record in an edit form)."""
        class Separators(pytis.presentation.Enumeration):
            enumeration = (
                ('|', _("Pipe")),
                (',', _("Comma")),
                (';', _("Semicolon")),
                ('TAB', _("TAB")),
                ('OTHER', _("Other")),
            )
            default = '|'
            selection_type = pytis.presentation.SelectionType.RADIO

        def is_valid_encoding(encoding):
            try:
                codecs.lookup(encoding)
            except (LookupError, TypeError):
                return False
            return True

        if not self._data.permitted(None, pytis.data.Permission.INSERT):
            app.echo(_(u"Insufficient permissions to insert records to this table."),
                     kind='error')
            return False
        order = self._view.layout().order()
        content = lcg.container(
            lcg.p(_("You will be able to choose the file containing the imported "
                    "data in the next step.  You will be prompted to check and "
                    "confirm each record separately afterwards.")),
            lcg.Section(title=_("Input file format"), content=(
                lcg.p(_("Each row contains a sequence of values separated by the "
                        "separator selected below.")),
                lcg.p(_("The first row must contain a sequence of column "
                        "identifiers. The following rows contain sequences "
                        "of data values for the columns named in the first "
                        "row.")),
                lcg.p(_("Possible column identifiers for this form are:")),
                lcg.fieldset([(lcg.strong(f.column_label()), lcg.code(f.id()))
                              for f in [self._view.field(fid) for fid in order]
                              if f.editable() is not False]),
            )),
        )
        result = app.input_form(title=_(u"Batch import"), fields=(
            Field('sel', '', enumerator=Separators, not_null=True),
            Field('separator', _("Separator"), not_null=True,
                  computer=computer(lambda r, sel: '' if sel == 'OTHER' else sel),
                  editable=computer(lambda e, sel: sel == 'OTHER'),
                  descr=_("The character used to separate column values in each input row. "
                          "Select one of the predefined options, "
                          "or choose Other to enter a custom character.")),
            Field('encoding', _("Encoding"), default='UTF-8', not_null=True,
                  check=computer(lambda r, encoding: _("Unsupported encoding.")
                                 if not is_valid_encoding(encoding) else None)),
        ), layout=(
            content,
            FieldSet(_("Separator character selection"), ('sel', 'separator')),
            'encoding',
        ))
        if not result:
            return False
        separator = '\t' if result['separator'].value() == 'TAB' else result['separator'].value()
        encoding = result['encoding'].value()
        fh = app.open_selected_file(mode='rb', filetypes=('csv', 'txt'))
        if not fh:
            app.echo(_(u"No file given. Import aborted."), kind='warning')
            return False
        with fh:
            # Read the entire file into memory. This is required in remote
            # mode for efficiency (line-by-line reads are slow), and doing
            # otherwise in local mode is not worth the added complexity,
            # since the operation is not intended for large datasets — the
            # user confirms each row interactively — so this should be safe.
            # Decoding all lines upfront also ensures that encoding errors
            # are detected before data entry begins, not in the middle of it.
            data = fh.read()
        try:
            lines = data.decode(encoding).splitlines()
        except UnicodeDecodeError:
            app.error(_("The file is not encoded in {encoding}.\n"
                        "Please choose the correct encoding for this file,\n"
                        "or save it using {encoding} and try again.")
                      .format(encoding=encoding))
            return
        if not lines:
            app.error(_("The file is empty."))
            return

        columns = [cid.strip() for cid in lines[0].rstrip('\r\n').split(separator)]
        try:
            types = [self._row[cid].type() for cid in columns]
        except KeyError as e:
            app.error(_("Invalid column id in CSV file, line 1: '{}'").format(e))
            return
        labels = [self._view.field(cid).column_label() for cid in columns]

        def inserted_data():
            for i, line in enumerate(lines[1:]):
                values, errors = {}, []
                for cid, t, label, val in zip(columns, types, labels,
                                              line.rstrip('\r\n').split(separator)):
                    kwargs = {'format': t.DEFAULT_FORMAT} if isinstance(t, pytis.data.DateTime) else {}
                    value, error = t.validate(val, strict=False, **kwargs)
                    if error:
                        errors.append((label, val[:30] + ('...' if len(val) > 30 else ''),
                                       error.message()))
                    else:
                        values[cid] = value
                if errors:
                    answer = app.question(
                        _("Invalid data in CSV file line {}:").format(i + 2) + '\n' +
                        '\n'.join(_("• {}: {}: {}").format(label, val, err)
                                  for label, val, err in errors),
                        answers=(
                            dict(label=_("Insert anyway"), icon='ok', value='insert',
                                 descr=_("Insert this row despite validation errors.")),
                            dict(label=_("Skip row"), icon='go-forward', value='skip',
                                 descr=_("Do not import this row and continue.")),
                            dict(label=_("Abort"), icon='cancel', value='abort',
                                 descr=_("Stop the import process.")),
                        )
                    )
                    if answer == 'abort':
                        # TODO NOPY2: return 'aborted' (Syntax error in Python 2)
                        # See _load_next_row()...
                        yield 'aborted'
                        return
                    elif answer == 'skip':
                        yield None
                        continue
                yield values
        app.new_record(self._name, prefill=self._prefill,
                       inserted_data=SizedIterator(inserted_data(), len(lines) - 1))

    @Command.define
    def open_editor(self, field_id):
        """Open a standalone edit form for the current row and the given field.

        It is assumed that structured text editing may take a "long time" and it
        is not desired to block the database with a long-running transaction.
        This method runs the editor in a virtual form (avoiding locking and the
        transaction of the ordinary edit form). The database is checked for
        possible conflicting changes before saving the result and the situation
        is resolved interactively.

        """
        key = self.current_key()
        row = self.current_row()
        field = self._view.field(field_id)
        original_version = edited_version = row[field_id].export()
        while True:
            edited_version = app.input_text(self.title() + ' - ' + field.label(),
                                            label=None,
                                            not_null=row[field_id].type().not_null(),
                                            default=edited_version,
                                            width=100, height=35,
                                            noselect=True, compact=True,
                                            text_format=field.text_format(),
                                            attachment_storage=field.attachment_storage())
            if edited_version is None:
                break
            # Check for possible conflicting changes made since the record was
            # last saved. If the current value in the database doesn't match the
            # value before editing, someone else has probably changed it. The
            # resolution is left to the user.
            db_row = self._data.row(key, columns=self._select_columns(),
                                    arguments=self._current_arguments())
            competing_version = db_row[field_id].export()
            if competing_version != original_version:
                diff = pytis.util.html_diff(original_version, competing_version,
                                            _("Original version"), _("Competing version"))
                answer = app.question(
                    _("Someone else has changed the same text while you made your "
                      "modifications. You can see the overview of the changes below.\n"
                      "The safest resolution is to discard your changes and start "
                      "over with the new version of the text. If your modifications\n"
                      "were too extensive, you can try incorporating the below listed "
                      "changes into your version."),
                    title=_(u"Conflicting modifications"),
                    content=pytis.util.content(diff, format=TextFormat.HTML),
                    answers=(
                        dict(value='edit-other', label=_("Edit the competing version"), icon='undo',
                             descr=_("Resume editing, switching to the competing version.")),
                        dict(value='edit-mine', label=_(u"Edit my version"), icon='no',
                             descr=_("Resume editing my version.")),
                        dict(value='save-mine', label=_(u"Save my version"), icon='yes',
                             descr=_("Overwrite the competing version with my version.")),
                        # TODO: Add merge button.
                        # dict(value='merge', label=_("Merge"), icon=''),
                    ),
                )
                original_version = competing_version  # Don't resolve this change again.
                if answer == 'edit-other':
                    edited_version = competing_version
                    continue
                elif answer in ('edit-mine', None):
                    continue
                elif answer == 'save-mine':
                    pass
                else:
                    raise ProgramError('Unexpected answer!')
            self._data.update(key, pytis.data.Row((((field_id, pytis.data.sval(edited_version)),))))
            return edited_version

    @Command.define
    def view_field_pdf(self, field_id):
        """Open a PDF viewer with the current exported content of the given field."""
        import lcg.export.pdf
        row = self.current_row()
        storage = row.attachment_storage(field_id)
        if storage:
            resources = storage.resources(transaction=row.transaction())
        else:
            resources = ()
        content = lcg.Container(lcg.Parser().parse(row[field_id].value() or ''))
        if len(content.sections()) == 1:
            section = content.sections()[0]
            title = section.title()
            content = section.content()
        else:
            field = find(field_id, self._row.fields(), key=lambda f: f.id())
            title = field.label()
        node = lcg.ContentNode('preview', title=title, content=content,
                               resource_provider=lcg.ResourceProvider(dirs=(), resources=resources))
        exporter = lcg.export.pdf.PDFExporter()  # translations=cfg.translation_path)
        context = exporter.context(node, 'cs')
        pdf = exporter.export(context)
        app.launch_file(data=pdf, suffix='.pdf')

    def _can_view_field_pdf(self, field_id):
        field = find(field_id, self._row.fields(), key=lambda f: f.id())
        return field and field.text_format() == TextFormat.LCG

    # Regular public methods

    def record(self, row, **kwargs):
        """Create a new `RecordForm.Record` instance bound to this form."""
        fields = self._view.fields()
        data = self._create_data_object()
        return self.Record(self, fields, data, row, transaction=self._open_transaction(),
                           singleline=self._SINGLE_LINE, **kwargs)

    def select_row(self, position, quiet=False, retry=True):
        """Select a row according to `position`.

        The `position` argument may have one of the following values:

        - None: no row will be selected. - A non-negative integer: the row at
        the given position will be
          selected; rows are numbered from 0.
        - A data key: the row with this key will be selected; the key is a
          `pytis.data.Value` instance or a tuple of them.
        - A dictionary of values: the first matching row will be selected,
          i.e. a row that contains the given values (as `pytis.data.Value`
          instances) in columns specified by the dictionary keys.
        - A `pytis.data.Row` instance: it will be converted to a data key and
          the corresponding row will be displayed. The instance must be
          compatible with the form's data object.

        If no such record exists, display an error dialog. The `quiet` argument
        suppresses the error dialog. This allows silently ignoring a missing row
        or handling it in a custom way based on the return value.

        "Selection" means the action relevant for the given form type (derived
        classes), e.g. highlighting a row in a table, showing the record in a
        preview form, etc.

        Returns:
          True if the record was successfully found and selected; False
          otherwise.

        """
        row = self._find_row(position)
        if row is None and not quiet and not (position is None or
                                              (isinstance(position, tuple) and
                                               len(position) == 1 and
                                               position[0].value() is None)):
            if self._lf_filter and retry:
                profile = find(True, self._profiles, lambda p: p.filter() is None)
                if profile:
                    if app.question(_("The searched record was not found. "
                                      "It may be caused by the active filter.\n"
                                      "Do you want to activate the unfiltered "
                                      "profile %s and try searching again?",
                                      profile.title()),
                                    title=_("Record not found")):
                        self._apply_profile(profile)
                        return self.select_row(position, retry=False)
                    else:
                        return False
            app.warning(_("Record not found"))
        return self._select_row(row)

    def current_row(self):
        """Return the `PresentedRow` instance of the currently active row.

        If no row is selected, return `None`.

        """
        return self._row

    def selected_rows(self, fallback_to_current_row=False):
        # type: (bool) -> Selection
        """Return an iterator over all currently selected rows.

        The iterator returns all rows present in the current selection as
        `PresentedRow` instances in the order of their appearance in the form.

        Arguments:
          fallback_to_current_row: If `True` and there is no selection,
            return an iterator over the current row.

        Returns:
          A `Selection` iterator over the selected rows.

        """
        return self.Selection(self, 0)

    def clear_selection(self):
        """Completely clear the current selection of rows in the form."""
        pass

    def current_key(self):
        """Return the key of the currently selected row.

        Returns:
          A sequence of `pytis.data.Value` instances, or None if no row is
          selected.

        """
        return self._current_key()

    def readonly(self):
        return False

    def prefill(self):
        """Return the data used to prefill a new record."""
        return self._prefill

    def presented_rows(self):
        """Return an iterator over all rows currently contained in the form."""
        class Iterator(object):

            def __init__(self, table):
                self._table = table
                self._row_number = 0

            def __iter__(self):
                return self

            def __next__(self):
                if self._row_number >= self._table.GetNumberRows():
                    raise StopIteration
                record = self._table.record(self._row_number)
                self._row_number += 1
                return record

            next = __next__  # for Python 2

        return Iterator(self._table)

    # Implementation of Public API 'pytis.api.Form'.

    @property
    def api_row(self):
        return self.current_row()

    @property
    def api_selection(self):
        return self.selected_rows()

    def api_clear_selection(self):
        self.clear_selection()

    def api_select_row(self, position):
        self.select_row(position)


# Edit form


class EditForm(RecordForm, Refreshable):
    """Form for editing a single record.

    The form consists of all fields defined by the specification.  These fields
    are arranged according to the `layout` specification.

    Particular interactive fields in the UI are represented by
    `pytis.form.InputField` instances (actually instances of a subclass given by
    field type and specification).

    The form is primarily designed for editing data for insert or update, but
    can be also used in read-only mode for viewing the records in their natural
    layout.  See the constructor argument `mode`.

    """

    _LOG_STATISTICS = False

    MODE_INSERT = 'MODE_INSERT'
    """Form mode for insertion of new records."""
    MODE_EDIT = 'MODE_EDIT'
    """Form mode for updating existing records."""
    MODE_VIEW = 'MODE_VIEW'
    """Form mode for viewing existing records."""

    def _full_init(self, *args, **kwargs):
        super(EditForm, self)._full_init(*args, **kwargs)
        if isinstance(self.Parent, wx.Dialog):
            wx_callback(wx.EVT_INIT_DIALOG, self.Parent, self._set_focus_field)
        else:
            self._set_focus_field()

    def _init_attributes(self, mode=MODE_EDIT, focus_field=None, set_values=None, layout=None,
                         inserted_data=None, on_commit_record=None, **kwargs):
        """Process constructor keyword arguments and initialize the attributes.

        Arguments:
          mode: One of the `MODE_*` constants.  Determines whether the form is
            primarily for viewing, editing or insertion of records.
          focus_field: Identifier of the field which should be activated for
            user input on form startup.  If None, the first field is the
            default.  It is also possible to pass a function of one argument --
            the `PresentedRow` instance representing the current record. This
            function must return a field identifier or None.
          set_values: Dictionary of row values to set in the newly opened form.
            If not None, the dictionary keys are field identifiers and values
            are either the corresponding internal Python values valid for the
            field's data type or `pytis.data.Value` instances directly.  These
            values will not affect the initial row state (unlike the `prefill`
            argument of the parent class) and thus will appear as changed to the
            user.
          layout: Custom layout of the form overriding the specification defined
            layout.  Instance of `pp.GroupSpec` or a sequence of items to be
            passed to a vertical `GroupSpec`.
          inserted_data: Iterable providing items for batch insertion.  Each
            item may be a `pytis.data.Row` instance or a dictionary as in
            `set_values`.  If not null, the form is gradually prefilled by given
            data and the user can individually accept or skip each row.
          on_commit_record: Callback to be called when the record is
            successfully saved after the submit button is pressed.  Similar to
            `cleanup` in form specification and called just after cleanup when
            both defined.
          **kwargs: Arguments passed to the parent class.

        """
        assert mode in (self.MODE_EDIT, self.MODE_INSERT, self.MODE_VIEW)
        assert inserted_data is None or mode == self.MODE_INSERT, (inserted_data, mode)
        new = mode == self.MODE_INSERT
        super(EditForm, self)._init_attributes(_new=new, **kwargs)
        self._mode = mode
        self._focus_field = focus_field or self._view.focus_field()
        self._edit_form_timeout = (None if self._transaction is None
                                   else pytis.config.edit_form_timeout)
        # Other attributes
        self._fields = []
        self._tab_navigated_widgets = []
        if set_values:
            for key, value in set_values.items():
                type = self._row.type(key)
                if isinstance(value, pytis.data.Value):
                    value = value.retype(type)
                else:
                    value = pytis.data.Value(type, value)
                self._row[key] = value
        self._layout = layout
        self._closed_connection_handled = False
        if inserted_data is not None:
            self._inserted_data = iter(enumerate(inserted_data))
            try:
                self._inserted_data_len = len(inserted_data)
            except TypeError:
                self._inserted_data_len = None
            self._inserted_data_index = 0
        else:
            self._inserted_data = None
        self._inserted_data_loaded = False
        self._on_commit_record = on_commit_record

    def _disable_buttons(self, w):
        for c in w.GetChildren():
            if isinstance(c, wx.Button):
                if c.GetId() != wx.ID_CANCEL:
                    c.Enable(False)
            else:
                self._disable_buttons(c)

    def _on_idle_close_transactions(self):
        if self:
            age = pytis.form.last_event_age()
            if ((self._edit_form_timeout is not None and age > self._edit_form_timeout)):
                edit = app.question(_("The time limit for editing the form has elapsed.") + '\n' +
                                    _("Would you like to continue editing?"),
                                    title=_("Continue editing?"),
                                    timeout=20)
                if not edit:
                    self._disable_buttons(self.Parent)
                    callback = self._transaction_timeout_callback
                    if callback is not None:
                        callback()
                    self._edit_form_timeout = None
                    if edit is None:
                        app.error(_("The time limit for editing the form has elapsed."))
            if self._open_transaction() is not None:
                self._transaction.set_max_age(age)
        super(EditForm, self)._on_idle_close_transactions()

    def _set_focus_field(self, event=None):
        field = None
        if self._focus_field:
            if callable(self._focus_field):
                field_id = self._focus_field(self._row)
                assert field_id is None or isinstance(field_id, basestring), \
                    "Invalid result of focus_field() function: %s" % field_id
            else:
                field_id = self._focus_field
            if field_id:
                field = find(field_id, self._fields, key=lambda f: f.id())
                if field is None:
                    log(OPERATIONAL, "Unknown field returned by focus_field:", field_id)
        if not field and self._fields:
            field = find(True, self._fields, key=lambda f: f.enabled()) or self._fields[0]
        if field:
            field.set_focus()

    def _create_form_parts(self):
        # Create all parts and add them to top-level sizer.
        self.Sizer.Add(self._create_form_controls(), 1, wx.EXPAND)

    def _create_form_controls(self):
        self._fields = []
        if isinstance(self._layout, GroupSpec):
            group = self._layout
        elif self._layout:
            group = GroupSpec(self._layout, orientation=Orientation.VERTICAL)
        else:
            group = self._view.layout()
        order = group.order()
        for field_id in order:
            nested_rows = self._view.field(field_id).nested_rows()
            footer = [x for x in (nested_rows and nested_rows.footer() or ()) if x in order]
            if footer:
                # The footer fields are created by the nested rows field.
                raise ProgramError("Nested rows footer field present also in the form layout:",
                                   field_id, footer[0])
        if isinstance(group, TabGroup):
            window = wx.Notebook(self)
            wx_callback(wx.EVT_CHILD_FOCUS, window, self._on_notebook_child_focus)
            for item in group.items():
                if len(item.items()) == 1 and isinstance(item.items()[0], GroupSpec):
                    group = item.items()[0]
                else:
                    group = GroupSpec(list(item.items()), orientation=Orientation.VERTICAL)
                panel = self._create_group_panel(window, group)
                panel.SetOwnBackgroundColour(DEFAULT_WINDOW_BACKGROUND_COLOUR)
                window.AddPage(panel, item.label())
        else:
            window = self._create_group_panel(self, group)
        return window

    def _select_notebook_page(self, window):
        # Select the notebook pages containing given window (if any).
        while window is not None and window is not self:
            parent = window.Parent
            if isinstance(parent, wx.Notebook):
                index = parent.FindPage(window)
                if parent.GetSelection() != index:
                    parent.SetSelection(index)
            window = parent

    def _on_notebook_child_focus(self, event):
        # Switch to the page containing the focused window, which would be focused
        # invisibly otherwise (such as when moved there by the native navigation).
        self._select_notebook_page(event.Window)
        event.Skip()

    def _create_group_panel(self, parent, group, growable=False):
        if growable:
            panel = wx.Panel(parent)
        else:
            panel = wx.ScrolledWindow(parent, style=wx.TAB_TRAVERSAL)
            panel.SetScrollRate(20, 20)
        # Create the form controls first, according to the order.
        fields = [pytis.form.InputField.create(panel, self._row, id, guardian=self,
                                               readonly=self.readonly())
                  for id in group.order() if self._view.field(id).width() != 0]
        self._fields.extend(fields)
        # Create the layout groups.
        group_sizer = self._create_group(panel, group, growable=growable)
        if growable:
            panel.SetSizer(group_sizer)
        else:
            # Add outer sizer with margins and alignment.
            sizer = wx.BoxSizer(wx.HORIZONTAL)
            sizer.Add(group_sizer, 0, wx.LEFT | wx.RIGHT, 8)
            panel.SetSizer(sizer)
            # SetMinSize is necessary here in order to get correct results from
            # form.GetVirtualSize(), especially when wx.Notebook is involved.
            panel.SetMinSize(panel.Sizer.CalcMin())
        wx_callback(wx.EVT_KEY_DOWN, panel, self.on_key_down)
        return panel

    def _field(self, id):
        f = find(id, self._fields, key=lambda f: f.id())
        if f is None:
            raise ProgramError("Unknown field: %s" % id)
        return f

    def _create_button(self, parent, button):
        if button.handler():
            def handler(row):
                button.handler()(row)
                busy_cursor(False)
            label = button.label()
            tooltip = button.tooltip()
            command = Command(app.call, handler, self._row, enabled=button.enabled())
        else:
            action = find(button.action(), self._view.actions(unnest=True), key=lambda a: a.name())
            label = button.label() or action.title()
            tooltip = button.tooltip() or help_tooltip(action.descr(), self._name)
            command = Command(self.context_action, action=action)
        return wx_button(
            parent, label, command=command, tooltip=tooltip,
            enabled=(
                (button.active_in_popup_form() or not isinstance(self, PopupForm)) and
                (button.active_in_readonly_form() or not self.readonly()) and
                command.enabled
            ),
            width=button.width() and dlg2px(parent, 4 * button.width()))

    def _create_text(self, parent, text, label=None):
        # Create the widget of a layout text.  The 'label' is the empty label widget
        # of the text within an aligned pack, which is hidden along with empty text.
        content = text.text()
        if isinstance(content, Computer):
            widget = wx.StaticText(parent, -1, '', style=wx.ALIGN_LEFT)
            widgets = [w for w in (widget, label) if w]
            self._row.register_computed(text, content)
            self._row.register_callback(self._row.CALL_COMPUTED_CHANGE, text,
                                        lambda: self._update_dynamic_text(text, widgets))
            self._update_dynamic_text(text, widgets, initial=True)
        else:
            widget = wx.StaticText(parent, -1, content, style=wx.ALIGN_LEFT)
        return widget

    def _update_dynamic_text(self, text, widgets, initial=False):
        # Update the widgets of a dynamic layout text (see _create_text()).  Empty
        # text is hidden to take no space in the layout.
        widget = widgets[0]
        value = self._row.computed(text) or ''
        if initial or value != widget.GetLabel():
            widget.SetLabel(value)
            for w in widgets:
                w.Show(bool(value))
            if not initial:
                panel = widget.Parent
                panel.Layout()
                panel.FitInside()

    def _create_lcg_content(self, parent, content):
        browser = Browser(parent)
        browser.load_content(content)
        browser.SetMinSize(char2px(parent, 72, 18))
        return browser

    def _add_to_sizer(self, sizer, item, flags=0, border=0, growable=False):
        if growable:
            sizer.Add(item, 1, flags | wx.EXPAND, border)
        else:
            sizer.Add(item, 0, flags, border)

    def _create_group(self, parent, group, aligned=False, growable=False):
        # Each continuous sequence of fields is first stored in an array and
        # finally packed into a grid sizer by self._pack_fields() and added to
        # this group's sizer.  'aligned' is True if this group is aligned
        # within a vertical pack.  In this case the first field label is
        # omitted, since it was already placed within the pack's labels column
        # and the outer borders around this group are suppressed.
        orientation = orientation2wx(group.orientation())
        if group.label() is not None:
            box = wx.StaticBox(parent, -1, group.label())
            sizer = wx.StaticBoxSizer(box, orientation)
        else:
            sizer = wx.BoxSizer(orientation)
        pack = []
        gap = dlg2px(parent, group.gap())
        border = dlg2px(parent, group.border())
        for i, item in enumerate(group.items()):
            if callable(item):
                # A layout item may be a function of the current record (see GroupSpec).
                item = item(self._row)
            if isinstance(item, basestring):
                if self._view.field(item).width() == 0:
                    continue
                item = self._field(item)
            if group.orientation() == Orientation.VERTICAL:
                if isinstance(item, (Button, Text)) \
                        or isinstance(item, pytis.form.InputField) \
                        and not item.spec().compact() \
                        or isinstance(item, GroupSpec) \
                        and item.label() is None \
                        and item.orientation() == Orientation.HORIZONTAL \
                        and isinstance(item.items()[0], basestring) \
                        and not self._field(item.items()[0]).spec().compact() \
                        and self._field(item.items()[0]).label() is not None:
                    # This item will become a part of the current aligned pack.
                    # Nested horizontal groups are aligned if they start with a labeled field.
                    pack.append(item)
                    continue
            if len(pack) != 0:
                # Add the latest aligned pack into the sizer (if there was one).
                packed = self._pack_fields(parent, pack, gap, growable=growable)
                self._add_to_sizer(sizer, packed, wx.ALIGN_TOP | wx.ALL, growable=growable)
                pack = []
            if isinstance(item, GroupSpec):
                x = self._create_group(parent, item, growable=growable)
            elif isinstance(item, pytis.form.InputField):
                if item.spec().compact():
                    # This is a compact field (not a part of the aligned pack).
                    x = wx.BoxSizer(wx.VERTICAL)
                    label = item.label()
                    if label:
                        x.Add(label, 0, wx.ALIGN_LEFT)
                    self._add_to_sizer(x, item.widget(), growable=growable)
                else:
                    # Fields in a HORIZONTAL group are packed separately (label and ctrl).
                    x = self._pack_fields(parent, (item,), gap, growable=growable,
                                          suppress_label=(i == 0 and aligned))
            elif isinstance(item, Button):
                x = self._create_button(parent, item)
            elif isinstance(item, Text):
                x = self._create_text(parent, item)
            elif isinstance(item, lcg.Content):
                x = self._create_lcg_content(parent, item)
            else:
                raise ProgramError("Unsupported layout item!", item)
            if aligned:
                border_style = wx.RIGHT
            else:
                border_style = wx.ALL
            self._add_to_sizer(sizer, x, wx.ALIGN_TOP | border_style, border, growable=growable)
        if len(pack) != 0:
            # Add remaining fields pack, if any.
            packed = self._pack_fields(parent, pack, gap, growable=growable)
            self._add_to_sizer(sizer, packed, wx.ALIGN_TOP | wx.ALL, border, growable=growable)
        # If this is a labeled group, add small top margin, otherwise it is too tight.
        if group.label() is not None:
            s = wx.BoxSizer(orientation)
            self._add_to_sizer(s, sizer, wx.TOP, 2, growable=growable)
            sizer = s
        return sizer

    def _pack_fields(self, parent, items, gap, suppress_label=False, growable=False):
        # Pack the sequence of fields and/or buttons aligned vertically into a grid.
        #  items -- sequence of InputField, GroupSpec or Button instances.
        #  gap -- space between the fields in dlg units; integer
        #  suppress_label -- True if the field label should be suppressed.  Used
        #    for vertically aligned horizontal groups (the label is placed in
        #    the parent pack)
        grid = wx.FlexGridSizer(len(items), 2, gap, 2)
        if growable:
            grid.AddGrowableCol(1, 1)
        for i, item in enumerate(items):
            if growable:
                grid.AddGrowableRow(i, 1)
            if isinstance(item, GroupSpec):
                field = self._field(item.items()[0])
                label = field.label()
                if label:
                    grid.Add(label, 0, wx.ALIGN_RIGHT | wx.ALIGN_CENTER_VERTICAL, 2)
                grid.Add(self._create_group(parent, item, aligned=True))
            elif isinstance(item, (Button, Text)):
                style = wx.ALIGN_RIGHT | wx.ALIGN_CENTER_VERTICAL
                label = wx.StaticText(parent, -1, "", style=wx.ALIGN_RIGHT)
                grid.Add(label, 0, style, 2)
                if isinstance(item, Button):
                    grid.Add(self._create_button(parent, item))
                else:
                    # Small bottom margin to separate the text from the field below.
                    # The margin of hidden (empty) text takes no space.
                    grid.Add(self._create_text(parent, item, label=label), 0, wx.BOTTOM,
                             dlg2px(parent, 0, 2)[1])
            else:
                if not suppress_label:
                    label = item.label() or wx.StaticText(parent, -1, '')
                    if item.height() and item.height() > 1:
                        style = wx.ALIGN_RIGHT | wx.ALIGN_TOP | wx.TOP
                    else:
                        style = wx.ALIGN_RIGHT | wx.ALIGN_CENTER_VERTICAL
                    grid.Add(label, 0, style, 2)
                self._add_to_sizer(grid, item.widget(), growable=growable)
        return grid

    def _signal_update(self):
        app.refresh()

    def _refresh(self, interactive=False):
        if interactive:
            self._apply_providers()
        self.Refresh()

    def _commit_data(self, op, args):
        if op is not None:
            success, result = db_operation(op, *args, **dict(transaction=self._open_transaction()))
        else:
            success, result = True, (None, True)
        return success, result

    def _saved_nested_rows(self):
        # Return the identifiers of the fields with nested rows saved with the record.
        return [f.id() for f in self._row.fields()
                if f.nested_rows() and f.nested_rows().name()]

    def _commit_nested_rows(self, result):
        # Save the nested rows after the main record was successfully saved
        # with given result of the data operation.  Return the pair (success,
        # result) as '_commit_data()'.
        keys = self._saved_nested_rows()
        if not keys:
            return True, result
        new_row = result[0]
        if new_row is not None:
            # Make the key of the inserted record available to the nested rows.
            key = self._data.key()[0].id()
            if key in new_row and self._row[key].value() != new_row[key].value():
                self._row[key] = new_row[key]
        for key in keys:
            for method, args in self._row.nested(key).operations():
                success, nested_result = db_operation(method, *args,
                                                      transaction=self._open_transaction())
                if not success:
                    return False, nested_result
                elif isinstance(nested_result, tuple) and not nested_result[1]:
                    return True, nested_result
        return True, result

    def _do_check_record(self, row):
        # Check record integrity (the global 'check' function).
        success, field_id, msg = self._check_record(row)
        if msg:
            if field_id:
                msg = self._view.field(field_id).label() + ": " + msg
            app.error(msg, title=_("Integrity check failed"))
        if field_id:
            f = self._field(field_id)
            if f:
                f.set_focus()
            else:
                log(OPERATIONAL, "Unknown field returned by check():", field_id)
        return success

    def _on_closed_connection(self):
        super(EditForm, self)._on_closed_connection()
        self._disable_buttons(self.Parent)

    def _on_idle(self, event):
        super(EditForm, self)._on_idle(event)
        if not self._closed_connection_handled and any(f.connection_closed() for f in self._fields):
            self._closed_connection_handled = True
            self._on_closed_connection()
        if self._inserted_data and not self._inserted_data_loaded:
            self._inserted_data_loaded = True
            self._load_next_row()

    def _batch_position(self):
        return '{}{}'.format(
            self._inserted_data_index + 1,
            '/{}'.format(self._inserted_data_len) if self._inserted_data_len else '',
        )

    def _load_next_row(self, report_success=False):
        row = None
        prefill = self._prefill
        if self._inserted_data:
            if report_success:
                # Get the batch position before performing next iteration!
                success = _("The record {} has been saved successfully."
                            ).format(self._batch_position())
            else:
                success = None
            try:
                i, item = next(self._inserted_data)
                while item is None:
                    i, item = next(self._inserted_data)
                # TODO NOPY2: Remove when import_interactive() does return 'abort'
                # (Syntax error in Python 2) instead of yield 'abort'.
                if item == 'aborted':
                    raise StopIteration('aborted')
            except StopIteration as e:
                self.set_status('progress', '')
                # TODO NOPY2: Replace by: if e.value != 'aborted' (see above).
                if not (e.args and e.args[0] == 'aborted'):
                    app.message('\n\n'.join([m for m in (
                        success,
                        _("All records have been processed.")
                    ) if m]))
                self._inserted_data = None
                self.close()
            else:
                if report_success:
                    # TODO: Buttons "Next", "Cancel", instead of "Ok"?
                    app.message(success)
                if isinstance(item, pytis.data.Row):
                    row = item
                else:
                    prefill = dict(prefill or {}, **item)
                self._inserted_data_index = i
                self.set_status('progress', self._batch_position())
        self._row.set_row(row, reset=True, prefill=prefill, new=self._mode == self.MODE_INSERT)
        self._set_focus_field()

    def _commit_form(self, close=True):
        # Re-validate all fields.
        for f in self._fields:
            fid = f.id()
            if ((self._mode == self.MODE_EDIT and
                 not self._row.permitted(fid, pytis.data.Permission.VIEW) and
                 fid in self._row and not self._row[fid].value())):
                self._row[fid] = self._row.original_row()[fid]
            elif (self._mode == self.MODE_INSERT and
                  not self._row.permitted(fid, pytis.data.Permission.VIEW)):
                for fspec in self._row.fields():
                    if fspec.id() == fid:
                        type_ = self._row.type(fid)
                        default = fspec.default()
                        if default is not None:
                            if callable(default):
                                default = default()
                            value = pytis.data.Value(type_, default)
                        else:
                            value = type_.default_value()
                        self._row[fid] = value
                        break
            elif (self._mode == self.MODE_INSERT or self._row.field_changed(fid) or
                  # Nested rows fields validate the changed nested rows and footer fields.
                  f.spec().nested_rows()):
                if f.enabled() and not f.validate():
                    f.set_focus()
                    return False
        # Check record integrity (the global 'check' function).
        if not self._do_check_record(self._row):
            return False
        # Create the data row.
        if self._mode == self.MODE_INSERT:
            permission = pytis.data.Permission.INSERT
        elif self._mode == self.MODE_EDIT:
            permission = pytis.data.Permission.UPDATE
        else:
            permission = None
        try:
            rdata = self._record_data(self._row, permission=permission,
                                      updated=(self._mode == self.MODE_EDIT))
        except (pytis.data.DBRetryException, pytis.data.DBSystemException):
            self._on_closed_connection()
            return False
        if not rdata.keys():
            # We don't want to insert/update the form row when it was not
            # changed, but we still want to commit the transaction, because it
            # may contain uncommitted changes invoked through various form
            # actions.
            log(ACTION, 'Record unchanged')
            op, args = None, ()
        elif self._mode == self.MODE_INSERT:
            log(ACTION, 'Inserting record...')
            op, args = self._insert_op_args(rdata)
        elif self._mode == self.MODE_EDIT:
            log(ACTION, 'Updating record...')
            op, args = self._update_op_args(rdata)
        else:
            raise ProgramError("Can't commit in this mode:", self._mode)
        # Perform the DB operation.
        state = self._row.save_state()
        transaction = self._open_transaction()
        if transaction is not None:
            success, result = db_operation(transaction.set_point, 'commitform',
                                           allow_retry=False, quiet=True)
        else:
            success = True
        if success:
            success, result = self._commit_data(op, args)
            if success and result[1]:
                success, result = self._commit_nested_rows(result)
        else:
            result = (None, False)
        if success and result[1]:
            new_row = result[0]
            if new_row is None:
                new_row = self._row.row()
            try:
                # The copy shares the data containers with self._row, which is
                # going to be changed below, so they must be replaced by copies.
                original_row = copy.copy(self._row)
                original_row.restore_state(self._row.save_state())
                # Refresh the form values from the saved DB row (the DB operation may
                # actually change some values (triggers, rules, views, ...) but preserve
                # virtual fields.  We can't use set_row(), because it would reset all
                # virtual fields to their default values.  Only virtual fields depending
                # on changed DB values must be recomputed.
                # Doing this carefully is particularly necessary in InputForm, where
                # we need to preserve the values in the returned row.
                for k in new_row.keys():
                    if self._row[k].value() != new_row[k].value():
                        self._row[k] = new_row[k]
                # Calling set_row() after previous cycle is needed just to mark the row
                # as unchanged without actually changing any field values (reset=True).
                # The saved nested rows are not preserved, but loaded again on demand.
                self._row.set_row(
                    self._row.row(), reset=True, new=False,
                    prefill={k: self._row[k] for k in self._row.keys()
                             if k not in new_row.keys() and k not in self._saved_nested_rows()}
                )
                self._signal_update()
                if op is not None:
                    if self._mode == self.MODE_INSERT:
                        log(ACTION, 'Record inserted')
                    else:
                        log(ACTION, 'Record updated')
                cleanup = self._view.cleanup()
                if cleanup is not None:
                    cleanup(self._row, original_row)
                if self._on_commit_record:
                    self._on_commit_record(self._row)
            except Exception:
                # The record is not saved if the cleanup fails.  The form stays in
                # the state before saving, so that the user can try again.
                if self._transaction is not None:
                    self._rollback_commit(state)
                raise
            if close:
                self._result = self._row
                self.close()
            if self._governing_transaction is None and self._transaction is not None:
                db_operation(self._transaction.commit, allow_retry=False, quiet=True)
                if close:
                    self._transaction = None
                else:
                    self._transaction = self._default_transaction()
                self._row.set_transaction(self._transaction)
                log(ACTION, 'Transaction committed')
            return True
        else:
            if self._transaction is not None:
                success = self._rollback_commit(state)
            else:
                success = True
            if success:
                msg = _("Record update failed")
            else:
                msg = _("Transaction aborted, unable to continue")
            if ((isinstance(result, tuple) and
                 isinstance(result[0], basestring))):
                msg = "%s\n\n%s" % (result[0], msg)
            app.error(msg)
            return False

    def _rollback_commit(self, state):
        # Roll back the database changes of an unsuccessful commit and restore the
        # form row to the given state saved before.  Return True on success.
        success, __ = db_operation(self._transaction.cut, 'commitform',
                                   allow_retry=False, quiet=True)
        if success:
            self._row.restore_state(state)
        return success

    def _insert_op_args(self, rdata):
        return self._data.insert, (rdata,)

    def _update_op_args(self, rdata):
        return self._data.update, (self._current_key(), rdata)

    def _exit_check(self):
        if self.changed():
            if not app.question(_(u"Unsaved changes in form data!") + "\n" +
                                _(u"Do you really want to quit without saving?")):
                return False
        if self._inserted_data:
            if self._inserted_data_len is not None:
                remaining = self._inserted_data_len - (self._inserted_data_index + 1)
            else:
                remaining = None
            if remaining == 0:
                question = (
                    _(u"You are leaving the form without saving the current record\n"
                      u"while at the last record of batch insertion.") + '\n\n' +
                    _(u"Do you really want to quit without saving?")
                )
                answers = (
                    dict(label=_("Abort without saving"), icon='no', value=True,
                         descr=_("Abort insertion without saving the current record.")),
                    dict(label= _("Back"), icon='undo', value=False,
                         descr=_("Return to the current record.")),
                )
            else:
                answers = (
                    dict(label=_("Next record"), icon='go-forward', value='next',
                         descr=_("Advance to the next record in the batch")),
                    dict(label=_("Abort batch"), icon='no', value=True,
                         descr=_("Skip the rest of the batch")),
                    dict(label= _("Back"), icon='undo', value=False,
                         descr=_("Return to the current record")),
                )
                question = (
                    _(u"You are leaving the form without saving the current record\n"
                      u"during batch insertion.") + "\n\n" +
                    (_.ngettext(
                        u"There is %d more record after the current one until "
                        u"the end of the batch.",
                        u"There are %d more records after the current one until "
                        u"the end of the batch.",
                        remaining) + "\n\n" if remaining is not None else '') +
                    _(u"Do you want to:") + "\n" +
                    ',\n'.join([u"  • {descr} ({label})".format(**a) for a in answers]) + '?'
                )
            result = app.question(question, answers=answers)
            if result == 'next':
                self._load_next_row()
                return False
            else:
                return result
        return True

    # Commands

    @Command.define
    def commit_record(self, close=True, advance=False):
        try:
            # TODO: Busy cursor doesn't work over X2Go!
            busy_cursor(True)
            result = self._commit_form(close=close)
            if result:
                app.refresh()
                if advance:
                    self._load_next_row(report_success=True)
            return result
        finally:
            busy_cursor(False)

    def _can_commit_record(self, close=True, advance=False):
        return self._mode != self.MODE_VIEW

    @Command.define
    def navigate(self, back=False):
        widgets = (
            functools.reduce(lambda w, f: w + (f.tab_navigated_widgets() if f.enabled() else ()),
                             self._fields, ()) +
            tuple(self._tab_navigated_widgets)
        )
        order = [w for w in widgets if w.IsEnabled()]
        current = self.FindFocus()
        if current in order:
            i = (order.index(current) + (-1 if back else 1)) % len(order)
            target = order[i]
            # Select the tab first, the widgets of hidden tabs can't get the focus.
            self._select_notebook_page(target)
            target.SetFocus()
        elif current:
            # The focus is out of the navigated widgets, such as in a non-editable
            # field.  Use the native navigation to get back to them.
            current.Navigate(wx.NavigationKeyEvent.IsBackward if back
                             else wx.NavigationKeyEvent.IsForward)

    def _can_navigate(self, back=False):
        return self._mode != self.MODE_VIEW

    # Regular public methods

    def title(self):
        """Return the form title as a string."""
        return self._view.singular()

    def field(self, id):
        """Return the `InputField` instance for the field `id`.

        Raises `ProgramError` if the field of given id does not exist.

        """
        return self._field(id)

    def fields(self):
        """Return all form fields as a tuple of `InputField` instances."""
        return self._fields

    def changed(self):
        """Return true iff the form data was changed since last saved."""
        return self._row.changed()

    def readonly(self):
        """Return true iff the form is read only."""
        return self._mode == self.MODE_VIEW

    # Implementation of Public API 'pytis.api.Form'.

    @property
    def api_field(self):
        class FieldAccess(object):
            def __init__(self, fields):
                self._fields = fields

            def __getattr__(self, name):
                f = find(name, self._fields, key=lambda f: f.id())
                if f:
                    return f.provider()
                else:
                    raise AttributeError("Form has no field '{}'".format(name))

            def __call__(self, name):
                return self.__getattr__(name)

        return FieldAccess(self._fields)


class PopupEditForm(PopupForm, EditForm):
    """Same as `EditForm`, but displayed as a popup form."""

    DESCR = _(u"edit form")

    def __init__(self, parent, *args, **kwargs):
        parent = self._popup_frame(parent)
        EditForm.__init__(self, parent, *args, **kwargs)

    def _full_init(self, *args, **kwargs):
        EditForm._full_init(self, *args, **kwargs)
        # Set the popup window size according to the ideal form size limited to
        # the screen size.  If the form size exceeds the screen, scrollbars
        # will appear.
        size = self.GetVirtualSize()
        size.height += 14  # Necessary empiric adjustment since wx 4.0.
        size.DecTo(wx.GetDisplaySize() - wx.Size(50, 80))
        self.SetClientSize(size)

    def _init_data_select(self, data, async_count=False):
        if ((isinstance(data, pytis.data.MemData) or
             isinstance(self._select_row_argument, (int, dict)))):
            # Virtual forms need opening the data select to initialize their data, but:
            # TODO: We shouldn't really care here.  Such MemData initialization should
            # be done in its constructor.
            # Also for the theoretical case that the constructor argument 'select_row'
            # contains a row number (int) or a dictionary of values, we need to
            # initialize the select in order to be able to perform _find_row() for
            # that position.  This would be, however, better to avoid this because
            # of the risk of slow selects when big binary data are present.  Pytis
            # never passes int or dict here, but we are not sure about the apps so we
            # keep this option, but:
            # TODO: Consider disabling int/dict position for PopupEditForm select_row.
            return super(PopupEditForm, self)._init_data_select(data, async_count=async_count)
        else:
            # Otherwise opening the select just delays opening the form (particularly
            # when it contains big (binary) data).
            self._init_transaction_timeouts(data)

    def _find_row(self, position):
        if isinstance(position, (tuple, pytis.data.Value)):
            # Using data.row() is faster and doesn't require the (potentially slow)
            # data select to be opened at form startup.  It also ignores any
            # conditions given by the current profile etc, which is desirable here.
            success, row = db_operation(self._data.row, position,
                                        columns=self._select_columns(),
                                        transaction=self._open_transaction(),
                                        arguments=self._current_arguments())
            return row if success and row else None
        else:
            return super(PopupEditForm, self)._find_row(position)

    def _initial_select_row(self):
        # Suppress the initial select_row() call in popup forms.  We don't really
        # need it here as we rely on self._row being initialized according to
        # the select_row argument already.  The additional select_row() would
        # reset the values initialized by the 'set_values' argument.
        pass

    def _default_transaction(self):
        if isinstance(self._data, pytis.data.MemData):
            return None
        try:
            connection_name = pytis.config.resolver.get(self._name, 'data_spec').connection_name()
        except ResolverError:
            connection_name = None
        return pytis.data.transaction(connection_name=connection_name, ok_rollback_closed=True)

    def _init_attributes(self, multi_insert=True, **kwargs):
        """Process constructor keyword arguments and initialize the attributes.

        Arguments:
          multi_insert: Boolean flag indicating whether inserting multiple
            values is permitted.  This option is only relevant in insert mode.
            False value will disable this feature and the "Next" button will not
            be present on the form.
          **kwargs: Arguments passed to the parent class.

        """
        EditForm._init_attributes(self, **kwargs)
        assert isinstance(multi_insert, bool), multi_insert
        self._multi_insert = multi_insert

    def _create_form_parts(self):
        def add(widget, proportion, flags, border=0):
            if widget:
                self.Sizer.Add(widget, proportion, flags, border)
        add(self._create_form_title(), 0, wx.ALIGN_CENTER | wx.ALL, 8)
        add(self._create_form_controls(), 1, wx.EXPAND)
        add(self._create_buttons(), 0, wx.ALIGN_CENTER)
        add(self._create_status_bar(), 0, wx.EXPAND)

    def _create_form_title(self):
        # Create the title text as 'wxStaticText' instance.
        caption = wx.StaticText(self, -1, self.title(), style=wx.ALIGN_CENTER)
        caption.Font = wx.Font(18, wx.FONTFAMILY_DEFAULT, wx.FONTSTYLE_NORMAL,
                               wx.FONTWEIGHT_BOLD, encoding=wx.FONTENCODING_DEFAULT)
        caption.MinSize = caption.GetFullTextExtent(self.title())[:2]
        return caption

    def _create_status_bar(self):
        # We use our own "statusbar implementation".
        spec = (('message', None, _(u"Notification area")),)
        if self._inserted_data:
            spec += (('progress', 9, _(u"Batch insertion progress indicator")),)
        box = wx.BoxSizer()
        self._status_fields = dict(
            [(id, self._create_status_bar_field(box, width, descr))
             for id, width, descr in spec])
        return box

    def _create_status_bar_field(self, sizer, width, descr):
        panel = wx.Panel(self, -1, style=wx.SUNKEN_BORDER)
        panel.SetToolTip(descr)
        panel.SetAutoLayout(True)
        box = wx.BoxSizer()
        field = wx.StaticText(panel, -1, '', style=wx.ALIGN_LEFT)
        box.Add(field, 1, wx.EXPAND | wx.ALL, 2)
        if width is not None:
            width = dlg2px(field, 4 * width)
            height = field.GetSize().GetHeight()
            field.SetMinSize((width, height))
            expansion = 0
        else:
            expansion = 1
        sizer.Add(panel, expansion, wx.EXPAND)
        panel.SetSizer(box)
        box.Fit(panel)
        return field

    def _create_buttons(self):
        buttons = (
            wx_button(self, label=_("Ok"), icon='submit',
                      tooltip=(_("Save the current record and advance to the next one.")
                               if self._inserted_data else
                               _("Save the record and close the form.")),
                      command=Command(self.commit_record, close=self._inserted_data is None,
                                      advance=self._inserted_data is not None)),
            wx_button(self, label=_("Cancel"), icon='cancel', id=wx.ID_CANCEL,
                      tooltip=_("Close the form without saving"),
                      command=Command(self.leave_form)),
        )
        if self._mode == self.MODE_INSERT and self._multi_insert and not self._inserted_data:
            buttons += (
                wx_button(self, label=_("Next"), icon='forward', id=wx.ID_FORWARD,
                          tooltip=_("Save the current record without closing the form "
                                    "to allow next record insertion."),
                          command=Command(self.commit_record, close=False, advance=True)),
            )
        sizer = wx.BoxSizer(wx.HORIZONTAL)
        for button in buttons:
            wx_callback(wx.EVT_KEY_DOWN, button, self.on_key_down)
            sizer.Add(button, 0, wx.ALL, 20)
        self._tab_navigated_widgets.extend(buttons)
        buttons[0].SetDefault()
        return sizer

    def _apply_profile(self, profile, refresh=True):
        # Popup forms ignore profiles.  It doesn't make much sense and they
        # were not designed for something like that.  It would be more logical
        # to change the inheritance hierarchy so that single record forms don't
        # inherit profiles at all but that's a little too complicated for now.
        pass

    def _can_commit_record(self, close=True, advance=False):
        if advance and not self._inserted_data and (self._mode != self.MODE_INSERT or
                                                    not self._multi_insert):
            return False
        return super(PopupEditForm, self)._can_commit_record(close=close, advance=advance)

    @Command.define
    def leave_form(self):
        # Leaving the form in wx.CallAfter (as in the parent method) causes
        # recursion in popup forms. Closing the form immediately seems to
        # work fine, on the other hand.
        self.Unbind(wx.EVT_IDLE)
        pytis.form.app.block_yield(True)
        try:
            return self.close()
        finally:
            pytis.form.app.block_yield(False)

    def command_enabled(self, command):
        if ((command.definer in (LookupForm, RecordForm) and
             command.name not in ('RecordForm.context_action',
                                  'RecordForm.view_field_pdf'))):
            return False
        return super(PopupEditForm, self).command_enabled(command)

    def run(self):
        if self._mode == self.MODE_EDIT:
            key = self._current_key()
        else:
            key = None
        return PopupForm.run(self, lock_key=key)

    def set_status(self, field, message):
        if field in self._status_fields:
            self._status_fields[field].SetLabel(unistr(message or ''))
            return True
        else:
            return False

    def set_row(self, row):
        if self._transaction is None:
            self._transaction = pytis.data.transaction()
        super(PopupEditForm, self).set_row(row)


class _VirtualEditForm(EditForm):
    """Edit form defined at runtime by constructor arguments.

    Forms derived from this class don't need to have a statically defined
    Specification class.  The specification is created at runtime according to
    keyword arguments passed to the form constructor and the data object is
    created as a `pytis.data.MemData` object so no "real" database objects are
    needed as well.

    Arguments:
      avoid_initial_selection: The initial value of the initially focused input
        field (determined by `focus_field`) is by default also selected (when
        this is an editable text field).  This results in overwriting the whole
        value when the user starts typing.  Passing False here avoids this
        initial selection.

    """
    def _form_settings_state(self, spec_name):
        return pytis.form.VirtualFormState()

    def _form_profiles_accessor(self, spec_name):
        return pytis.form.VirtualFormProfileAccessor()

    def _full_init(self, resolver, name, guardian=None, transaction=None,
                   prefill=None, avoid_initial_selection=False,
                   inserted_data=None, on_commit_record=None, **kwargs):
        self._specification = Specification.create_from_kwargs(
            resolver,
            data_cls=pytis.data.RestrictedMemData,
            **kwargs
        )
        self._avoid_initial_selection = avoid_initial_selection
        if isinstance(self, PopupEditForm):
            additional_kwargs = dict(multi_insert=False)
        else:
            additional_kwargs = dict()
        super(_VirtualEditForm, self)._full_init(resolver, name, guardian=guardian,
                                                 mode=self.MODE_INSERT, prefill=prefill,
                                                 transaction=transaction,
                                                 inserted_data=inserted_data,
                                                 on_commit_record=on_commit_record,
                                                 **additional_kwargs)

    def _set_focus_field(self, event=None):
        super(_VirtualEditForm, self)._set_focus_field(event=event)
        if self._avoid_initial_selection:
            w = wx_focused_window()
            if isinstance(w, wx.TextCtrl):
                w.SetSelection(0, 0)

    def _create_view_spec(self):
        return self._specification.view_spec()

    def _create_data_object(self):
        factory = self._specification.data_spec()
        return factory.create()

    def _default_transaction(self):
        return None

    def _print_menu(self):
        return []

    def _exit_check(self):
        if self._inserted_data:
            return super(_VirtualEditForm, self)._exit_check()
        else:
            return True


class InputForm(_VirtualEditForm, PopupEditForm):
    """Dynamically created virtual form.

    This form is not bound to a specification acquired from the resolver, but
    the specification is created on the fly based on keyword arguments passed to
    the form constructor.  All keyword arguments passed to the constructor,
    except for `guardian` and `transaction` (which have the same meaning as in
    the parent class) are used as attributes of the
    `pytis.presentation.Specification` class.  The default `data_cls` of the
    specification is `pytis.data.RestrictedMemData` so the form will by default
    work with a virtual data object which is not bound to any database object.

    This form is mainly intended to be used as a single purpose input form when
    it is necessary to query the user for several values and the fields can be
    easily described as standard pytis input fields.  All the features supported
    by pytis input fields are available and can be defined through standard
    pytis specification options.

    Example usage:

    ```
    result = run_form(InputForm, title=_("Enter the values"),
                      fields=(Field('title', _(u"Title"), not_null=True),
                              Field('date', _(u"Date"), type=pytis.data.Date)))
    ```

    The `result` is None if the form was escaped without confirmation.  If
    confirmed, the `result` is a `pytis.presentation.PresentedRow` instance
    containing the entered values.  Other specification attributes, such as
    `layout`, `check`, etc. may be used.

    However the form should rather be used through `app.input_form` Pytis API
    method.

    """
    pass


class ResizableInputForm(InputForm):
    """Resizable `InputForm` where the text field grows when the form is resized."""
    # Now only used with app.input_text() with height > 1.

    def _popup_frame_style(self):
        return super(ResizableInputForm, self)._popup_frame_style() | wx.RESIZE_BORDER

    def _create_group_panel(self, parent, group):
        return super(ResizableInputForm, self)._create_group_panel(parent, group, growable=True)

    def _create_form_title(self):
        return None


class QueryFieldsForm(_VirtualEditForm):
    """Virtual form to be used internally for query fields (see list.py)."""

    def _full_init(self, resolver, name, query_fields, callback, **kwargs):
        self._refresh_form_data = callback
        self._autoapply = autoapply = query_fields.autoapply()
        self._autoinit = autoinit = query_fields.autoinit()
        self._get_last_refresh = query_fields.last_refresh()
        self._unapplied_query_field_changes = not autoinit
        self._unapplied_query_field_changes_after_restore = False
        self._initialized = autoinit
        self._save = query_fields.save()
        self._on_apply = query_fields.on_apply()
        self._on_refresh = query_fields.on_refresh()
        self._last_refresh = None
        self._last_refresh_last_updated = None
        materialized_view = self._materialized_view = kwargs.pop('materialized_view', None)
        load = query_fields.load()
        kwargs.update(query_fields.view_spec_kwargs())
        fields = kwargs.pop('fields')
        fields += (
            # Add hidden virtual field just for tracking changes of other fields.
            Field('__changed', type=pytis.data.Boolean(), default=False, virtual=True,
                  editable=Editable.NEVER,
                  computer=Computer(lambda r: True, depends=[f.id() for f in fields])),
        )
        _VirtualEditForm._full_init(self, resolver, name, fields=fields, **kwargs)
        self._row.register_callback(self._row.CALL_CHANGE, '__changed',
                                    self._on_query_fields_changed)
        if not materialized_view and not autoapply and autoinit:
            self._query_fields_apply_button.Enable(False)
        # Set the popup window size according to the ideal form size limited to
        # the screen size.  If the form size exceeds the screen, scrollbars
        # will appear.
        size = self.GetVirtualSize()
        size.DecTo(wx.GetDisplaySize() - wx.Size(50, 80))
        self.SetClientSize(size)
        if load:
            load(self._row)

    def _create_form_parts(self):
        self.Sizer.Add(self._create_form_controls(), 1, wx.EXPAND)

    def _create_group_panel(self, parent, group):
        panel = super(QueryFieldsForm, self)._create_group_panel(parent, group)
        if self._materialized_view:
            self._query_fields_refresh_button = button = wx_button(
                panel, _("Refresh view"), height=field_size(parent, 1, 1)[1],
                callback=self._refresh_materialized_view,
                tooltip=_("Refresh the underlying database view."),
            )
            panel.Sizer.Add(button, 0, wx.ALIGN_BOTTOM | wx.LEFT | wx.TOP | wx.BOTTOM | wx.RIGHT, 6)
            self._last_refresh_label = label = wx.StaticText(
                panel, -1, '',
                size=(250, 18), style=wx.ALIGN_LEFT | wx.ST_NO_AUTORESIZE,
            )
            self._update_last_refresh(initial=True)
            panel.Sizer.Add((6, 0), 0)
            panel.Sizer.Add(label, 0, wx.ALIGN_BOTTOM | wx.BOTTOM, 9)
        elif not self._autoapply:
            self._query_fields_apply_button = button = wx_button(
                panel, _("Apply"), height=field_size(parent, 1, 1)[1],
                callback=lambda e: self._apply_query_fields(self._row),
                tooltip=_("Reload form data with current query field values."),
            )
            panel.Sizer.Add(button, 0, wx.ALIGN_BOTTOM | wx.BOTTOM, 6)
        panel.SetMinSize(panel.Sizer.CalcMin())
        return panel

    def _set_focus_field(self, event=None):
        # Avoid moving focus to the fields when autoinit is true
        # as we prefer having focus in the grid.  Also when the
        # query fields belong to a side form, don't focus the
        # fields to leave focus in the main form.
        if not self._autoinit and not isinstance(self.GetParent().GetParent(),
                                                 pytis.form.SideBrowseForm):
            super(QueryFieldsForm, self)._set_focus_field(event=event)

    def _on_idle(self, event):
        super(QueryFieldsForm, self)._on_idle(event)
        if self._materialized_view and self._last_refresh:
            # Update the last refresh displayed time each 10 seconds.
            now, last_updated = int(time.time()), self._last_refresh_last_updated
            if not last_updated or now - last_updated > 10:
                self._last_refresh_last_updated = now
                self._update_last_refresh_delta()
        if not self._autoapply and not self._materialized_view:
            enabled = self._unapplied_query_field_changes and all(f.valid() for f in self._fields)
            self._query_fields_apply_button.Enable(enabled)
        if self._unapplied_query_field_changes_after_restore:
            self._unapplied_query_field_changes_after_restore = False
            if app.question(_("Query fields contain unapplied changes. Apply now?")):
                self._apply_query_fields(self._row)

    def _on_query_fields_changed(self):
        # Due to the CALL_CHANGE definition, this callback is called only after
        # all fields become at least non-strictly valid (they can be converted
        # to an internal value of their type).  They may, however still not be
        # strictly valid, so further constraints (such as not_null or codebook)
        # may not be fulfilled.
        # Thus we can not immediately enable the Apply button here.  We do it
        # in _on_idle if the flag is set here and all fields are valid.
        if self._autoapply:
            self._apply_query_fields(self._row, interactive=False)
        else:
            self._unapplied_query_field_changes = True
            self._initialized = True

    def _apply_query_fields(self, row, interactive=True, refresh_form=True):
        if ((all(f.validate(interactive=interactive) for f in self._fields) and
             self._do_check_record(row))):
            self._initialized = True
            if self._save:
                self._save(row)
            if self._on_apply:
                self._on_apply(row)
            if refresh_form:
                self._refresh_form_data(row, autoapply=self._autoapply)
            self._unapplied_query_field_changes = False

    def _update_last_refresh(self, initial=False):
        if self._get_last_refresh:
            last_refresh = self._get_last_refresh()
        elif not initial:
            last_refresh = pytis.data.LocalDateTime.datetime()
        else:
            last_refresh = None
        self._last_refresh = last_refresh
        value = pytis.data.Value(pytis.data.LocalDateTime(), last_refresh)
        self._last_refresh_label.SetToolTip(value.export())
        self._update_last_refresh_delta()

    def _update_last_refresh_delta(self):
        if self._last_refresh is None:
            value = _('unknown')
        else:
            now = pytis.data.LocalDateTime.datetime()
            interval = pytis.data.Value(pytis.data.TimeInterval(), now - self._last_refresh)
            value = _("%s ago", interval.export(format=pytis.data.TimeInterval.NATURAL_FORMAT))
        self._last_refresh_label.SetLabel(_("Last refreshed:") + ' ' + value)

    def _refresh_materialized_view(self, row):
        busy_cursor(True)
        self._query_fields_refresh_button.Enable(False)
        pytis.form.app.wx_yield(full=True)
        try:
            self._materialized_view.refresh()
            if self._on_refresh:
                self._on_refresh(row)
            self._refresh_form_data(row)
            if not self._autoapply:
                self._apply_query_fields(row, interactive=True, refresh_form=False)
            self._update_last_refresh()
        finally:
            busy_cursor(False)
            self._query_fields_refresh_button.Enable(True)

    def restore(self):
        if not self._restored and not self._autoapply and self._unapplied_query_field_changes:
            self._unapplied_query_field_changes_after_restore = True
        return super(QueryFieldsForm, self).restore()

    def run(self):
        raise Exception("This form cannot be run.")

    def row(self):
        if self._initialized:
            return self._row
        else:
            return None


class PopupInsertForm(PopupEditForm):

    DESCR = _(u"insert form")

    def _init_attributes(self, **kwargs):
        super(PopupInsertForm, self)._init_attributes(mode=EditForm.MODE_INSERT, **kwargs)


class ShowForm(EditForm):
    """Form for viewing a record preview.

    The layout is the same as in the edit form (i.e. `EditForm`), only the title
    has the same appearance as titles in forms of type `ListForm`.  Intended for
    use within a dual form.

    """

    DESCR = _(u"view form")

    def _init_attributes(self, mode=EditForm.MODE_VIEW, select_row=0, **kwargs):
        super(ShowForm, self)._init_attributes(mode=mode, select_row=select_row, **kwargs)

    def changed(self):
        # Since the row is not reset when the current record changes, it would report a change...
        return False

    def _select_columns(self):
        big_field_ids = []
        for f in self._view.fields():
            t = f.type()
            if isinstance(t, pytis.data.Type):
                if isinstance(t, pytis.data.Big):
                    big_field_ids.append(f.id())
            elif t is not None and issubclass(t, pytis.data.Big):
                big_field_ids.append(f.id())
        result = [c.id() for c in self._data.columns()
                  if not isinstance(c.type(), pytis.data.Big) and c.id() not in big_field_ids]
        return result


class BrowsableShowForm(ShowForm):
    """Browsable form for viewing a record preview.

    The form is not editable, but it allows navigation across table records,
    searching, etc.  From the user's perspective, it is essentially a reduction
    of the browsing capabilities of `BrowseForm` down to a single record shown
    using the edit form layout.

    """

    @Command.define
    def next_record(self, back=False):
        current_row = self.current_row()
        if current_row:
            row_number = self._get_row_number(current_row.row())
        else:
            row_number = 0
        if not back:
            row_number += 1
            if row_number == self._lf_count(min_value=(row_number + 1)):
                app.echo(_("Last record"), kind='error')
                return
        else:
            if row_number == 0:
                app.echo(_("First record"), kind='error')
                return
            row_number -= 1
        self._select_row(self._find_row_by_number(row_number))

    def _select_row(self, row):
        result = super(BrowsableShowForm, self)._select_row(row)
        current_row = self.current_row()
        total = self._lf_count(timeout=0)
        if not isinstance(self._lf_select_count_, int):
            total = '%s?' % (total,)
        if current_row and total:
            n = self._get_row_number(current_row)
            self._list_position = "%d/%s" % (n is not None and n + 1 or 0, total)
        return result

    def list_position(self):
        # list_position() may be called on idle from Application._refresh_list_position()
        # before the form is fully initialized. Note that ListForm defines the same
        # method, but the _list_position attribute is managed differently and there
        # is no common base class that recognizes _list_position.  Here the attribute
        # is only assigned in _select_row() above and only when the current row and
        # the total number of rows are known, so it may not exist even in a completely
        # initialized form.  Thus getattr() rather than an initialized() check.
        return getattr(self, '_list_position', None)


class ViewerForm(Form, Refreshable):
    """Generic base class for forms viewing content."""

    def _create_view_spec(self):
        # This is quite a hack.  The base Form class should be independent of
        # pytis specifications and data objects as it shows, that we want also
        # forms which don't deal with the database at all.
        return None

    def _create_data_object(self):
        return None

    def _init_attributes(self, title=None, content=None, **kwargs):
        super(ViewerForm, self)._init_attributes(**kwargs)
        assert (content is not None) == (title is not None), \
            "When 'content' specified, 'title' must be set too (and vice versa)."
        self._title = title
        self._content = content

    def _can_help(self):
        return False

    def title(self):
        return self._title or _("Document")


class WebForm(ViewerForm):
    """Web browser embedded in a Pytis form.

    The form shows a browser window as its main content.

    """
    DESCR = _(u"document view")
    # A scheme followed by a non blank character (RFC 3986 syntax).  The scheme
    # alone would also match plain text, such as 'Note: ...' in an HTML string.
    # Note that '//' can not be required -- 'help:pytis/intro' is an URI too.
    _URI_MATCHER = re.compile(r'[a-z][a-z0-9+.-]*:[^\s]', re.IGNORECASE)

    def _init_attributes(self, restrict_navigation=NO_NAVIGATION, on_navigation=None,
                         **kwargs):
        super(WebForm, self)._init_attributes(**kwargs)
        self._restrict_navigation = restrict_navigation
        self._on_navigation = on_navigation

    def _create_form_parts(self):
        self._browser = browser = Browser(self, guardian=self)
        self.Sizer.Add(browser.toolbar(self), 0, wx.EXPAND)
        self.Sizer.Add(browser, 1, wx.EXPAND)
        content = self._content
        if content is not None:
            self.load(content, restrict_navigation=self._restrict_navigation,
                      on_navigation=self._on_navigation)

    def _refresh(self, interactive=False):
        self._browser.reload()

    def load(self, content, restrict_navigation=NO_NAVIGATION, on_navigation=None,
             base_uri='', resource_provider=None, row=None):
        """Display given content in the browser.

        The single place which decides how a content value is displayed.  Used
        for the main form defined by `pytis.api.Application.web_view` as well as
        for the side forms defined by `pytis.presentation.WebContent`, which
        only describe what to display (see `MultiSideForm.TabbedWebForm`).

        Arguments:
          content: The content to be displayed -- an URI, an HTML string or an
            `lcg.Content` instance.  A string is recognized as an URI when it
            starts with a scheme, such as `https://`, so an URI must always
            include one.  None displays an empty page.
          restrict_navigation: Restriction of further navigation, as described
            in `pytis.api.Application.web_view`.  `pytis.presentation.SAME_ORIGIN`
            requires `content` to be an URI -- `ProgramError` is raised
            otherwise, as there is no origin to restrict to.
          on_navigation: Navigation hook, as described in
            `pytis.api.Application.web_view`.
          base_uri: Base URI of the document, as described in
            `pytis.presentation.WebContent`.
          resource_provider: Resource provider of the document, as described in
            `pytis.presentation.WebContent`.
          row: The main form `PresentedRow` instance when this form is used as a
            side form, None otherwise.  Only decides whether it is passed to
            `on_navigation`.

        """
        browser = self._browser.provider()
        if content is None:
            # No navigation from an empty page (and 'SAME_ORIGIN' has no origin here).
            browser.load_html('', restrict_navigation=NO_NAVIGATION)
            return
        if on_navigation is None:
            hook = None
        elif row is not None:
            def hook(uri):
                return on_navigation(uri, browser, row=row)
        else:
            def hook(uri):
                return on_navigation(uri, browser)
        is_uri = isinstance(content, basestring) and bool(self._URI_MATCHER.match(content))
        if restrict_navigation == SAME_ORIGIN and not is_uri:
            # Reported rather than ignored -- passing the value on would deny any
            # navigation (no URI matches the prefix 'SAME_ORIGIN') with no hint why.
            raise ProgramError("SAME_ORIGIN only applies to an URI, which must include "
                               "a scheme (such as 'https://'):", content)
        if is_uri:
            if restrict_navigation == SAME_ORIGIN:
                restrict_navigation = self._same_origin_restriction(content)
            browser.load_uri(content, restrict_navigation=restrict_navigation,
                             on_navigation=hook)
        elif isinstance(content, basestring):
            browser.load_html(content, base_uri=base_uri,
                              restrict_navigation=restrict_navigation, on_navigation=hook,
                              resource_provider=resource_provider)
        else:
            browser.load_content(content, base_uri=base_uri,
                                 restrict_navigation=restrict_navigation, on_navigation=hook)

    def _same_origin_restriction(self, uri):
        """Return a `restrict_navigation` function allowing the origin of `uri` only.

        The origin is the scheme and the authority (host and port) of the URI,
        compared case insensitively.  Comparing the parsed values rather than
        matching a prefix matters -- a prefix of 'https://example.com' would
        also match the unrelated host 'https://example.com.attacker.net'.

        """
        origin = self._uri_origin(uri)

        def same_origin(uri):
            return self._uri_origin(uri) == origin
        return same_origin

    def _uri_origin(self, uri):
        parsed = urllib.parse.urlsplit(uri)
        return (parsed.scheme.lower(), parsed.netloc.lower())

    def _focus(self):
        super(WebForm, self)._focus()
        self._browser.SetFocus()


class FileViewerForm(ViewerForm):
    """File Viewer embedded in a Pytis form."""
    DESCR = _(u"file preview")

    def _create_form_parts(self):
        self._viewer = viewer = FileViewer(self)
        self.Sizer.Add(viewer.buttons(), 0, wx.EXPAND)
        self.Sizer.Add(viewer, 1, wx.EXPAND)
        if self._content is not None:
            self.load_file(self._content)

    def load_file(self, data):
        """Display preview of given file-like object in the form."""
        self._viewer.load_file(data)
