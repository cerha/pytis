# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2001-2017 OUI Technology Ltd.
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

"""Classes for specification of presentational propertis of pytis data views.

The class `Specification` defines the actual properties of the view. Other
classes of this module (`Field`, `Binding`, `GroupSpec`, ...) are mostly
used for specification of particular attributes of the `Specification`.

Form instances of particular backends (wx forms, web forms) then interpret
the properties defined in specifications.

All classes of this module are of specificational nature and can be
considered immutable.  Thus they can be shared as needed.

"""
from __future__ import print_function

from past.builtins import basestring
from builtins import range
from future import standard_library
from future.utils import with_metaclass, python_2_unicode_compatible

import http.server
import copy
import functools
import inspect
import os
import re
import string
import sys
import types
import weakref
import io

import pytis
import pytis.data
import pytis.presentation

from pytis.util import (
    argument_names, camel_case_to_lower, find, is_sequence, sameclass,
    public_attributes, public_attr_values, split_camel_case, xtuple, nextval,
    log, EVENT, OPERATIONAL, ProgramError, UNDEFINED, translations,
)

try:
    from typing import Any, Callable, Dict, List, Optional, Sequence, Tuple, Union
except ImportError:
    pass

# Needed for urllib.request, urllib.error (urllib2 in Python 2).
standard_library.install_aliases()
unistr = type(u'')  # Python 2/3 transition hack.

_ = translations('pytis-data')


def specification_path(specification_name):
    """Return specification path and the relative specification name.

    Given the fully qualified specification name, return pair (PATH, NAME) where
    PATH is the search path (one of `pytis.config.search_modules` members) of
    the specification name and NAME is the specification name without the path.
    If no path is identified then PATH is empty and NAME is specification_name.

    Arguments:
      specification_name (basestring): Name of the specification.

    Returns:
      A pair (path, name) where path is the matched search module prefix (or
      empty string) and name is the specification name without the prefix.

    """
    path = ''
    for prefix in pytis.config.search_modules:
        prefix = prefix + '.'
        if specification_name.startswith(prefix) and len(specification_name) > len(prefix):
            n = len(prefix)
            specification_name = specification_name[n:]
            path = specification_name[:n - 1]
    return path, specification_name


class TextFormat(object):
    """Constants for definition of text format.

    Not all formats defined below must be supported at all places where
    `TextFormat` is specified.  The documentation of each such place should
    specify the behavior for each of the supported text formats.

    """
    PLAIN = 'plain'
    """Plain text

    Indicates that no further formatting should be expected within the text and
    the text can be displayed as is.

    """
    HTML = 'html'
    """HTML text

    No particular HTML version is defined at this level.  The expected HTML
    version and the range of supported elements depends strictly upon the
    consumer of this text.  This constant only indicates, that the text is in
    HTML and should be treated as such.

    """
    LCG = WIKI = 'lcg'
    """LCG Structured Text

    Indicates that the text uses the markup described in LCG's Structured Text
    Formatting manual.  Such text should normally be processed by LCG before
    displaying.

    """


class Color(object):
    """Independent definition of generic named colors to be used within `Style` specs."""
    WHITE = (255, 255, 255)
    BLACK = (0, 0, 0)
    RED = (255, 0, 0)
    RED20 = (255, 200, 200)
    GREEN = (0, 255, 0)
    BLUE = (0, 0, 255)
    YELLOW = (255, 255, 160)
    GRAY = (50, 50, 50)
    GRAY90 = (25, 25, 25)
    GRAY80 = (50, 50, 50)
    GRAY70 = (75, 75, 75)
    GRAY60 = (100, 100, 100)
    GRAY50 = (125, 125, 125)
    GRAY40 = (150, 150, 150)
    GRAY30 = (175, 175, 175)
    GRAY20 = (200, 200, 200)
    GRAY10 = (225, 225, 225)
    BLANCHETALMOND = (255, 235, 205)
    LIGHTYELLOW = (255, 255, 224)
    PEACHPUFF2 = (238, 203, 173)
    SLATEGRAY2 = (185, 211, 238)
    LIGHTSALMON = (255, 160, 122)


@python_2_unicode_compatible
class Style(object):
    """Text style specification.

    Style instance is returned by the `style` attribute of `Field` or
    `row_style` attribute of `ViewSpec`.  Both specifiers may be functions and
    compute the style based on the values of the current row. They may also
    return None to indicate the default style.  Field style has a higher
    precedence, so all properties not defined by field style default to those
    defined by row style and if they are not defined by row style, global
    defaults are used.

    The conditions under which a style is used may also be given
    declaratively by a sequence of `StyleRule` instances (see `when()`), which
    also document the meaning of the styles in the help.

    """
    _COLOR_RE = re.compile(r'^\#[0-9a-fA-F]{3,3}([0-9a-fA-F]{3,3})?$')

    def __init__(self, foreground=None, background=None, bold=None, slanted=None,
                 overstrike=None, underline=None, name=None, label=None, descr=None):
        """Initialize the instance.

        Font flags bold, slanted, overstrike, and underline may be set to True,
        False or None, where None (the default) is the same as False, but is
        less aggressive when composing styles together (such as for cell/row
        styles).  Setting False explicitly will override True, while None will
        not.

        Arguments:
          foreground: Foreground color as one of `Color` constants, a tuple of
            three integers (RGB), or a hexadecimal string representation (such
            as '#ff0000').
          background: Background color in the same format as the foreground
            color.
          bold: Flag indicating bold text.
          slanted: Flag indicating slanted (italics) text.
          overstrike: Flag indicating that the text should be stroked through.
          underline: Flag indicating that the text should be underlined.
          name (str): Style name refering to a common style definition in a
            stylesheet.
          label (str): Brief name of the style for the user (such as
            "Inactive") displayed in the help together with a sample of the
            style.  Useful for the styles shared within the application to
            highlight records of the same meaning in different views.
          descr (str): Description of the meaning of the style for the user
            (LCG structured text).  See also `StyleRule` for the description of
            the conditions under which the style is used.

        The label and description don't affect the look, so they are ignored
        when styles are compared and they are not inherited by the result of
        adding styles together.

        """
        def color(c):
            if c is None:
                return c
            elif isinstance(c, list):
                return color(tuple(c))
            elif (isinstance(c, tuple) and len(c) == 3 and
                  all(isinstance(x, int) and 0 <= x <= 255 for x in c)):
                return c
            elif (isinstance(c, basestring) and c.startswith('#') and len(c) in (4, 7) and
                  all(x in string.hexdigits for x in c[1:])):
                if len(c) == 4:
                    return color('#' + ''.join(x + x for x in c[1:]))
                return tuple(int(c[i:i + 2], 16) for i in (1, 3, 5))
            elif isinstance(c, basestring) or isinstance(c, tuple) and all(isinstance(x, int)
                                                                           for x in c):
                raise ValueError('Invalid color representation: %r' % (c,))
            else:
                raise TypeError('Invalid color representation: %r' % (c,))
        assert bold is None or isinstance(bold, bool), bold
        assert slanted is None or isinstance(slanted, bool), slanted
        assert overstrike is None or isinstance(overstrike, bool), overstrike
        assert underline is None or isinstance(underline, bool), underline
        assert name is None or isinstance(name, basestring), name
        self._label = label
        self._descr = descr
        self._foreground = color(foreground)
        self._background = color(background)
        self._bold = bold
        self._slanted = slanted
        self._overstrike = overstrike
        self._underline = underline
        self._name = name

    def __str__(self):
        return "%s(%s)" % (self.__class__.__name__, ', '.join([
            k[1:] + '=' + repr(v)
            for k, v in self.__dict__.items()
            if v is not None
        ]))

    def __repr__(self):
        return str(self)

    def _values(self):
        return tuple(getattr(self, attr)() for attr in (
            'background', 'bold', 'foreground', 'name', 'overstrike', 'slanted', 'underline',
        ))

    def __hash__(self):
        return hash(self._values())

    def __eq__(self, other):
        if isinstance(other, Style):
            return self._values() == other._values()
        else:
            return NotImplemented

    def __ne__(self, other):
        # Implied automatically in Python 3 so can be removed when dropping Python 2 support.
        return not self == other

    def __radd__(self, other):
        if other is None:
            return self
        else:
            return other + self

    def __add__(self, other):
        def coalesce(x, y):
            return x if x is not None else y
        if other is None:
            return self
        else:
            return Style(foreground=coalesce(self._foreground, other._foreground),
                         background=coalesce(self._background, other._background),
                         bold=coalesce(self._bold, other._bold),
                         slanted=coalesce(self._slanted, other._slanted),
                         overstrike=coalesce(self._overstrike, other._overstrike),
                         underline=coalesce(self._underline, other._underline),
                         name=coalesce(self._name, other._name))

    def foreground(self):
        return self._foreground

    def background(self):
        return self._background

    def bold(self):
        return bool(self._bold)

    def slanted(self):
        return bool(self._slanted)

    def overstrike(self):
        return bool(self._overstrike)

    def underline(self):
        return bool(self._underline)

    def name(self):
        return self._name

    def label(self):
        return self._label

    def descr(self):
        return self._descr

    def when(self, condition, descr=None):
        """Return a `StyleRule` using this style when 'condition' is met.

        Shorthand for `StyleRule(self, condition, descr=descr)`, see
        `StyleRule` for the description of the arguments.

        """
        return StyleRule(self, condition, descr=descr)


class StyleRule(object):
    """Use of a style under a condition.

    The rules are given as a sequence by the specification attribute
    `row_styles` (see `ViewSpec`) or by the argument `style` of `Field`
    instead of a function computing the style.  The style of the first rule
    whose condition is met by the record is used.  Unlike a function, the
    rules make it possible to list all the variants of the style with their
    meaning in the help.

    """

    def __init__(self, style, condition=None, descr=None):
        """Initialize the instance.

        Arguments:
          style (Style): The style used when the condition is met.
          condition: The condition as a `pytis.data.Operator` instance
            evaluated in Python for the current record (see
            `pytis.data.Operator.evaluator()`) or a function of the current
            record (automatically wrapped by `computer()`).  The rule with no
            condition (None) is always used, so it may serve as the last
            default rule.
          descr (str): Description of the case when the style is used for the
            user (LCG structured text).  If None, the help describes the rule
            by the help of the condition (see `help()`), the automatic
            description of a simple condition given as an operator or the
            description of the style (in this order).

        """
        assert isinstance(style, Style), style
        assert condition is None or isinstance(condition, pytis.data.Operator) \
            or callable(condition), condition
        self._style = style
        if isinstance(condition, pytis.data.Operator):
            # Fail early when the condition can not be evaluated.
            self._function = condition.evaluator()
        elif condition is not None:
            condition = computer(condition)
            self._function = condition
        else:
            self._function = None
        self._condition = condition
        self._descr = descr

    def __repr__(self):
        return '<StyleRule %s %s>' % (self._style, self._condition)

    def style(self):
        return self._style

    def condition(self):
        """Return the condition as an `Operator`, a `Computer` instance or None."""
        return self._condition

    def descr(self):
        return self._descr

    def matches(self, row):
        """Return true if the rule applies to given 'PresentedRow' instance."""
        return self._function is None or bool(self._function(row))


def _style_function(rules):
    # Return a function computing the style of a row from given style rules.
    def style(row):
        for rule in rules:
            if rule.matches(row):
                return rule.style()
        return None
    return style


class Orientation(object):
    """Definition of constants for orientation specification."""
    HORIZONTAL = 'HORIZONTAL'
    """Horizontal orientation."""
    VERTICAL = 'VERTICAL'
    """Vertical orientation."""


class Text(object):
    """Specification of a text embedded within form layout.

    Instances of this class may be included within form layout (in `GroupSpec`
    constructor) to place arbitrary text to forms.

    The text may be static (a string) or dynamic (computed from the current
    record).  Dynamic text is recomputed when the fields it depends on change
    (in wx forms; web forms compute it once when the form is displayed).  When
    the computed text is empty, the item takes no space in the layout.

    """

    def __init__(self, text):
        """Initialize the instance.

        Arguments:
          text (str | callable): The text as a string or a computer function of
            the current record (`PresentedRow` instance) returning the text as
            a string (an empty string or `None` for no text).  The function is
            automatically wrapped by `computer`, so the fields it depends on
            may be given as its arguments or it may be a `Computer` instance
            with explicit dependencies.

        """
        assert isinstance(text, basestring) or callable(text), text
        self._text = text if isinstance(text, basestring) else computer(text)

    def text(self):
        """Return the text as a string or a `Computer` instance for dynamic text."""
        return self._text


class Button(object):
    """Specification of a button embedded within form layout.

    Instances of this class may be included within form layout (in `GroupSpec`
    constructor) to place action buttons into forms.  These buttons may invoke
    actions (defined by `Action`) or a user defined function.

    """

    def __init__(self,
                 label=None,  # type: Optional[str]
                 handler=None,  # type: Optional[Callable[..., Any]]
                 enabled=None,  # type: Optional[Union[bool, Callable[..., bool]]]
                 action=None,  # type: Optional[str]
                 width=None,  # type: Optional[int]
                 tooltip=None,  # type: Optional[str]
                 active_in_popup_form=True,  # type: bool
                 active_in_readonly_form=False,  # type: bool
                 ):
        """Initialize the instance.

        Arguments:
          label (str): Button label.  Can be None when action is specified — in
            this case the action title is used.
          handler: Function of one argument — the `PresentedRow` instance
            representing the current state of the form.  If None, action must be
            specified.
          enabled: Function of one argument — the `PresentedRow` instance
            representing the current state of the form — which returns True if
            the button is enabled or False otherwise.  This function will be
            called periodically on each user interface update, so the result may
            change during form editing.  Only relevant if handler is used. For
            action the button state depends on the referred action and its
            enabled parameter.
          action (str): Name of an `Action` specification.  This allows to
            handle the button press by invoking one of actions defined in the
            same `ViewSpec` instead of passing the handler function directly. If
            used, handler must be None; if None, handler must be specified.
          width (int): Button width (number of characters).  The default width
            is set automatically to fit the label, but this argument may
            override this default.
          tooltip (str): Button's tooltip text.
          active_in_popup_form (bool): False value deactivates the button in
            popup (modal) forms.  This may be particularly useful when the
            button opens a new form, which is impossible in modal forms.
          active_in_readonly_form (bool): Buttons are inactive in read-only
            forms by default, since they often modify form data.  True value
            will activate the button even for readonly forms.  This may be
            particularly useful when the button performs some action which
            doesn't modify the data.

        """
        if action is None:
            assert isinstance(label, basestring), label
            assert callable(handler), handler
            assert enabled is None or callable(enabled), enabled
        else:
            assert isinstance(action, basestring), action
            assert label is None or isinstance(label, basestring), label
            assert handler is None, handler
            assert enabled is None, enabled
        assert width is None or isinstance(width, int)
        assert tooltip is None or isinstance(tooltip, basestring), tooltip
        assert isinstance(active_in_popup_form, bool), active_in_popup_form
        assert isinstance(active_in_readonly_form, bool), active_in_readonly_form
        self._label = label
        self._handler = handler
        self._enabled = enabled
        self._action = action
        self._width = width
        self._tooltip = tooltip
        self._active_in_popup_form = active_in_popup_form
        self._active_in_readonly_form = active_in_readonly_form

    def label(self):
        return self._label

    def handler(self):
        return self._handler

    def enabled(self):
        return self._enabled

    def action(self):
        return self._action

    def width(self):
        return self._width

    def tooltip(self):
        return self._tooltip

    def active_in_popup_form(self):
        return self._active_in_popup_form

    def active_in_readonly_form(self):
        return self._active_in_readonly_form


class ActionContext(object):
    """Enumeration class defining available constants for `Action` context specification."""

    RECORD = 'RECORD'
    """Action is performed on the current record (table row, show form record etc.).

    The action handler will receive the record as a `PresentedRow` instance as
    its first positional argument.

    """
    CURRENT_ROW = RECORD
    """Depracated: Use RECORD instaed."""

    SELECTION = 'SELECTION'
    """Action is performed on the current selection (records selected in the UI).

    The action handler receives the selection as its first positional argument.
    The selection is the same object as `pytis.api.Form.selection` — see its
    documentation for the full API description including cursor stability,
    connection loss handling, and the `processed` attribute.

    The `enabled` and `visible` callables receive the same selection object.

    ```python
    def handler(selection):
        for row in selection:
            data = row.data()
            data.update(row.key(), ...)
        if selection.invalidated:
            pass  # connection lost; consider rolling back the transaction
        elif selection.processed != len(selection):
            pass  # handler exited early (e.g. user cancelled via a dialog)
    ```

    """
    GLOBAL = 'GLOBAL'
    """Action is global for the view it belongs to.

    Global actions don't operate on particular records, they either don't
    operate on records at all or they operate on all records or they implement
    their own method of selecting the record(s) for the operation (e.g. pop-up a
    dialog).

    In wx forms, the action handler receives the form as a `pytis.api.Form`
    instance as its first positional argument.  The `enabled` callable
    receives the same form object.

    In web forms, the `enabled` and `visible` callables receive the current
    request as their first positional argument.

    """
    # TODO: There could be another value here to define universal actions that
    # operate implicitly on the current row, but on the selection if it exists.


class Action(object):
    """User action specification.

    Actions typically appear in the user interface as action buttons or menu
    items and instances of this class define their properties, such as label,
    identifier, description, context in which they appear etc.  Instances of
    this class are used to define the `actions` argument of `ViewSpec`.

    """

    def __init__(self,
                 id,  # type: str
                 title,  # type: str
                 handler=None,  # type: Optional[Callable[..., Any]]
                 context=ActionContext.RECORD,  # type: str
                 secondary_context=None,  # type: Optional[str]
                 enabled=True,  # type: Union[bool, Callable[..., bool]]
                 visible=True,  # type: Union[bool, Callable[..., bool]]
                 access_groups=None,  # type: Optional[Sequence[str]]
                 descr=None,  # type: Optional[str]
                 hotkey=None,  # type: Optional[Union[str, Sequence[str]]]
                 icon=None,  # type: Optional[str]
                 kwargs=None,  # type: Optional[Dict[str, Any]]
                 form_content=None,  # type: Optional[Callable[..., Any]]
                 **kwargs_):
        """Initialize the instance.

        Arguments:
          id (str): Action identifier.  It must be unique among all objects
            identifiers within a given form.
          title (str): Action title displayed in the user interface.
          descr (str): Description of the action for the user (LCG structured
            text) displayed in the help and in tooltips (the beginning of the
            text).  The help of the handler function defined by `help()` or its
            docstring is used when not given.
          handler: Callable object implementing the action.  This argument is
            only applicable for wx forms (fat client).  Web interface (based on
            Wiking) implements actions as Wiking module's methods of the name
            determined by the action id.  The handler will be called on action
            invocation and will receive the arguments according to the context
            and secondary_context (see below).  This argument may also be
            specified as positional.
          context: Action context as one of `ActionContext` constants.
            Determines the context in which the action is available and the
            first positional argument passed to the context sensitive methods
            (handler, enabled and visible).  See `ActionContext` constants for
            description of what is passed for which kind of context.
          secondary_context: Secondary action context in dual form as one of
            `ActionContext` constants or None.  Certain actions may need also a
            contextual information from another form of a dual form.  If this
            argument is not None, the action is only available in dual forms and
            context sensitive methods (handler, enabled, visible) will receive a
            second positional argument representing the second form's context
            (current record or selection).
          enabled: A boolean value determining action availability in the user
            interface or a callable object (function) determining action
            availability dynamically.  The function receives arguments according
            to the context (see above) and returns true iff the action should be
            available or false otherwise.  Unavailable actions are still present
            in the user interface, but they are inactive (grayed out).  See
            visible for hiding the action completely under certain conditions.
          visible: A boolean value determining action visibility in the user
            interface or a callable object (function) determining the visibility
            dynamically.  The function receives arguments according to the
            context (see above).  If False or if False is returned by the
            function, the action is completely removed from the user interface.
            See enabled for making the action inactive, but still visible.
            Note: Visibility is currently not implemented in wx forms, so the
            argument only has effect in web applications.
          access_groups: Sequence of authorized DB user group names.  If not
            None, only users who belong to given DB groups (roles) will be able
            to invoke the action.  Ignored when DMP rights are active (when
            `pytis.config.use_dmp_rights` is set to True).
          kwargs (dict): Additional keyword arguments passed to the action
            handler (and enabled and visible functions if defined dynamically)
            in runtime.  In Wiking web applications these arguments are passed
            as ordinary request parameters.  These arguments may also be passed
            directly as additional Action constructor keyword arguments for
            backwards compatibility, but this practice is deprecated.
          hotkey: Keyboard shortcut (implemented only in wx forms).
          icon (str): Action icon string identifier.  Implemented only in web
            forms, where the identifier refers to a CSS class name.
          form_content: Function of three arguments generator, record and
            enabled returning list of additional form elements to prepend to the
            action button; applicable only to Wiking applications. generator is
            an HTML generator instance, record is current record instance,
            enabled is a boolean defining whether the given action is enabled.
            If the argument is None, no additional content is added.

        """
        assert isinstance(title, basestring), title
        assert descr is None or isinstance(descr, basestring), descr
        assert handler is None or callable(handler), handler
        assert context in public_attributes(ActionContext), context
        assert secondary_context is None or secondary_context in public_attributes(ActionContext), \
            secondary_context
        assert isinstance(enabled, bool) or callable(enabled), enabled
        assert isinstance(visible, bool) or callable(visible), visible
        assert access_groups is None or isinstance(access_groups, (basestring, tuple, list))
        assert hotkey is None or isinstance(hotkey, (basestring, tuple)), hotkey
        assert icon is None or isinstance(icon, basestring), icon
        assert kwargs is None or isinstance(kwargs, dict) and not kwargs_, kwargs_
        assert form_content is None or callable(form_content), form_content
        self._id = id
        self._title = title
        self._handler = handler
        self._context = context
        self._secondary_context = secondary_context
        self._enabled = enabled
        self._visible = visible
        self._access_groups = access_groups
        self._descr = descr if descr is not None else function_help(handler)
        self._hotkey = hotkey
        self._icon = icon
        self._kwargs = kwargs or kwargs_
        self._form_content = form_content

    def id(self):
        return self._id

    def name(self):
        """Deprecated: Use `id` instead."""
        return self.id()

    def title(self, raw=False):
        title = self._title
        if not raw:
            title = title.replace("&", "")
        return title

    def handler(self):
        return self._handler

    def context(self):
        return self._context

    def secondary_context(self):
        return self._secondary_context

    def enabled(self):
        return self._enabled

    def visible(self):
        return self._visible

    def access_groups(self):
        return self._access_groups

    def descr(self):
        return self._descr

    def hotkey(self):
        return self._hotkey

    def icon(self):
        return self._icon

    def kwargs(self):
        return self._kwargs

    def form_content(self, generator, record, enabled):
        """Return result of calling `form_content` function given in constructor.

        Arguments:
          generator: HTML generator instance.
          record: Current record instance.
          enabled (bool): Whether the action is enabled.

        Returns:
          A list of extra form elements (as produced by the generator).

        """
        if self._form_content is None:
            return []
        return self._form_content(generator, record, enabled)


class PrintAction(object):
    """Output (print) action specification."""

    def __init__(self, id, title, name, language=None, handler=None, context=None):
        """Initialize the instance.

        Arguments:
          id (str): Action identifier.  It must be unique among all objects
            identifiers within a given form.
          title (str): Action title displayed in the user interface.
          name (str): Name of the print specification.
          language (str): Output language; two letter language code or None.
          handler: Custom print handler function as a callable object.  If None,
            the printing is by default performed by Pytis.  If a function is
            given, the function will be called on `PrintAction` invocation with
            one or no positional argument, according to context.  By default,
            the context is `ActionContext.RECORD`, so one positional argument is
            passed (the current form row as a `PresentedRow` instance).
          context: Context of records on which the action operates.  Only
            relevant when handler is defined.  It determines which arguments the
            handler receives.  The value is one of `ActionContext` constants.

        """
        assert isinstance(id, basestring), id
        assert isinstance(title, basestring), title
        assert isinstance(name, basestring), name
        assert handler is None or callable(handler), handler
        assert context is None or context in public_attributes(ActionContext), context
        assert context is None or handler is not None, \
            'Context only makes sense when handler is used.'
        self._id = id
        self._title = title
        self._name = name
        self._language = language
        self._handler = handler
        self._context = context or ActionContext.RECORD

    def id(self):
        """Return action id given in the constructor."""
        return self._id

    def title(self):
        """Return action title given in the constructor."""
        return self._title

    def name(self):
        """Return print action name given in the constructor."""
        return self._name

    def language(self):
        """Return output language given in the constructor."""
        return self._language

    def handler(self):
        """Return custom print handler given in the constructor."""
        return self._handler

    def context(self):
        """Return print handler context given in the constructor."""
        return self._context

    def dmp_name(self):
        """Return print action name in the form usable for DMP."""
        return self._name.replace('/', '#')


class _TitledGroup(object):
    """Generic superclass for titled groups of items.

    Named groups can be used to logicaly group items into a hierarchy of
    sections, which may be represented as hierarchical menus or another kind of
    nested elements in the user interface.

    """

    _ITEM_TYPE = None
    """Defines the Python class that all group items must be instance of."""
    _ALLOW_SUBSEQUENCES = False
    """True if the group items may also be nested sequences.

    Nested sequences represent visually separated unnamed subgroups."""

    def __init__(self, title, *items):
        """Initialize the instance.

        Arguments:
          title (basestring): Group title.
          *items: Group items passed as subsequent positional arguments.

        """
        assert isinstance(title, basestring), title
        if __debug__:
            for item in items:
                if self._ALLOW_SUBSEQUENCES and isinstance(item, (tuple, list)):
                    for x in item:
                        assert isinstance(x, (self.__class__, self._ITEM_TYPE)), x
                else:
                    assert isinstance(item, (self.__class__, self._ITEM_TYPE)), item
        self._title = title
        self._items = tuple(items)

    def title(self):
        return self._title

    def items(self):
        return self._items

    @classmethod
    def unnest(cls, items):
        """Return the list of unnested end items within the given sequence of items.

        Unnests all nested groups or subsequences of items into one linear
        sequence of end items.

        """
        result = []
        for item in items:
            if isinstance(item, cls):
                result.extend(cls.unnest(item.items()))
            elif isinstance(item, (tuple, list)):
                result.extend(cls.unnest(item))
            else:
                assert isinstance(item, cls._ITEM_TYPE)
                result.append(item)
        return result


class ActionGroup(_TitledGroup):
    """Specification of titled group of user interface actions.

    Action groups can be used to group user interface actions into logical
    sections.  More details in the documentation of the argument `actions` in
    `ViewSpec` constructor.

    """
    _ITEM_TYPE = Action
    _ALLOW_SUBSEQUENCES = True


class Folding(object):
    """Specification of foldable form folding state."""

    def __init__(self, level):
        """Initialize the instance.

        Arguments:
          level: Folding level as integer (0=everything folded, 1=single level
            unfolded, etc.) or None for everything unfolded.

        """
        self._level = level

    def level(self):
        return self._level


@python_2_unicode_compatible
class Profile(object):
    """Predefined form profile specification.

    Form profiles are a set of predefined form parameters, such as filtering
    condition, sorting, visible columns and their order, grouping, etc. (see
    constructor arguments for a full list).

    The user interface allows simple switching between available profiles and
    may also implement the option of saving user defined profiles.  Thus
    instances of this class may originate either from specification or from user
    data.

    """

    def __init__(self, id, title, filter=None, descr=None, sorting=None, columns=None,
                 grouping=None, aggregations=None, folding=None, column_widths=None, errors=()):
        """Initialize the instance.

        Arguments:
          id (str): Profile identifier.  It must be unique among all profile
            identifiers within a given form.
          title (str): User visible profile name.
          descr (str): Profile description.
          filter: Filtering condition as a `pytis.data.Operator` instance. This
            condition is always applied together (in conjunction) with the
            form's default `condition` given by its specification (if not None).
          sorting: Sorting in the same format as accepted by the `sort` argument
            of `pytis.data.Data.select`.  If None, the default `ViewSpec`
            sorting applies.
          columns: Sequence of visible form columns (string field identifiers)
            in the order in which they appear in the table.  If None, the
            `ViewSpec` columns are displayed.
          grouping: Visual grouping of table rows in the same format as accepted
            by the `grouping` argument of `ViewSpec`.  If None, the `ViewSpec`
            grouping applies.
          aggregations: Aggregation functions enabled in this profile in the
            same format as accepted by the `aggregations` argument of
            `ViewSpec`.  If None, `ViewSpec` aggregations apply.
          folding: Initial folding state as a `Folding` instance.  If None,
            default `ViewSpec` folding applies.
          column_widths: Dictionary of table column widths keyed by string
            column identifiers with integer values representing pixel width.
            This is not designed to be used in specifications, but rather for
            saving UI form state, so this is why the widths are in pixels.
          errors: Profile validation errors as a sequence of tuples (param,
            error), where param is the string name of a profile parameter (one
            of the above arguments) and error is the related error message. Not
            designed to be used in specifications.  This value is set
            automatically by profile manager when validating saved profiles.

        """
        assert isinstance(id, basestring)
        assert isinstance(title, basestring), title
        assert descr is None or isinstance(descr, basestring), descr
        assert filter is None or isinstance(filter, pytis.data.Operator), filter
        assert sorting is None or isinstance(sorting, (tuple, list)), sorting
        assert grouping is None or isinstance(grouping, (basestring, tuple, list)), grouping
        assert columns is None or isinstance(columns, (tuple, list)), columns
        assert aggregations is None or isinstance(aggregations, (tuple, list)), aggregations
        self._id = id
        self._title = title
        self._descr = descr
        self._filter = filter
        self._sorting = None if sorting is None else tuple(tuple(x) for x in sorting)
        self._grouping = None if grouping is None else xtuple(grouping)
        self._columns = None if columns is None else tuple(columns)
        self._aggregations = None if aggregations is None else tuple(aggregations)
        if isinstance(folding, int):
            # Using int directly is now deprecated.
            folding = [folding, []]
        elif isinstance(folding, Folding):
            # Folding instances are the only officially supported (and documented)
            # way of defining folding in specifications.  Internally, however, Pytis
            # uses the format produced by pytis.form.FoldableForm.Folding.folding_state()
            # so we always convert to this format.
            # It would, however, make sense to extend the 'Folding' class to be albe to
            # express more detailed folding state and use 'Folding' instances instead
            # of the currently used pytis.form.FoldableForm.Folding.folding_state()
            # format internally.
            folding = [folding.level(), []]
        elif hasattr(folding, 'folding_state'):
            # For backwards compatibility only.  Specifications previously contained
            # pytis.form.FoldableForm.Folding instances.  Testing with has_attr instead
            # of isinstance to prevent pytis.form dependency here.
            folding = folding.folding_state()
        self._folding = folding
        self._column_widths = column_widths
        self._errors = errors

    def __str__(self):
        parameters = ['%s=%s' % (key[1:], value)
                      for key, value in self.__dict__.items()
                      if key not in ('_id', '_title')]
        try:
            return "<%s id='%s' %s>" % (self.__class__.__name__, self._id, ', '.join(parameters))
        except AttributeError:
            return '<%s.%s object at 0x%x>' % (self.__class__.__module__, self.__class__.__name__,
                                               id(self))

    def id(self):
        """Return the unique profile identifier."""
        return self._id

    def title(self):
        """Return the name passed to the constructor."""
        return self._title

    name = title
    """Deprecated: Use title instead."""

    def descr(self):
        """Return the descr passed to the constructor."""
        return self._descr

    def filter(self):
        """Return the condition passed to the constructor."""
        return self._filter

    def sorting(self):
        """Return the sorting specification passed to the constructor."""
        return self._sorting

    def grouping(self):
        """Return the grouping specification passed to the constructor."""
        return self._grouping

    def columns(self):
        return self._columns

    def aggregations(self):
        return self._aggregations

    def folding(self):
        """Return folding in the format produced by `FoldableForm.Folding.folding_state`."""
        return self._folding

    def column_widths(self):
        return self._column_widths

    def errors(self):
        return self._errors

    def is_user_defined_profile(self):
        import pytis.form
        return self._id.startswith(pytis.form.FormProfileManager.USER_PROFILE_PREFIX)


class ProfileGroup(_TitledGroup):
    """Specification of a titled group of form profiles.

    Profile groups can be used to group profiles in the user interface selector
    into logical sections.  More details in the documentation of the argument
    `profiles` in `ViewSpec` constructor.

    """
    _ITEM_TYPE = Profile


class AggregatedView(object):
    """Predefined aggregated view specification.

    Aggregated view can be displayed for any pytis form.  It displays form data
    aggregated using given aggregation functions and grouped by given "group by"
    columns.

    The user interface allows simple invocation of aggregated views defined in
    specification as well as management of user defined aggregated views. Thus
    instances of this class may originate either from specification or from user
    data.

    """

    def __init__(self, id, name, group_by_columns, aggregation_columns):
        """Initialize the instance.

        Arguments:
          id (str): Aggregation identifier.  It must be unique among all
            aggregations within a given specification.
          name (str): User visible name.
          group_by_columns: Columns to be used in the "group by" clause of the
            aggregated view as a sequence of pairs (column_id, function), where
            column_id is a string column identifier and function is the name of
            the grouping function from `grouping_functions` specification option
            or None if the column is used directly with no function applied.
          aggregation_columns: Tuple of aggregation column specifications, where
            each item is a pair of string column identifier and the aggregation
            function as one of `pytis.data.Data` AGG_* constants.  May only be
            used if group_by_columns are also defined.

        """
        assert isinstance(id, basestring), id
        assert isinstance(name, basestring), name
        assert isinstance(aggregation_columns, (tuple, list)), aggregation_columns
        assert isinstance(group_by_columns, (tuple, list)), group_by_columns
        self._id = id
        self._name = name
        self._group_by_columns = group_by_columns
        self._aggregation_columns = aggregation_columns

    def id(self):
        return self._id

    def name(self):
        return self._name

    def group_by_columns(self):
        return self._group_by_columns

    def aggregation_columns(self):
        return self._aggregation_columns


class Profiles(list):
    """A sequence of form profiles with an optional specification of the default profile.

    Form profiles can be passed as an ordinary sequence to `ViewSpec`
    constructor's `profiles` argument, but when you need to specify which
    profile is selected by default in the user interface, you need to use this
    class and pass the `default` argument to the constructor.

    """
    _ID_MATCHER = re.compile('[a-z0-9_]+')

    def __new__(cls, *args, **kwargs):
        return list.__new__(cls, args)

    def __init__(self, *profiles, **kwargs):
        """Initialize the instance.

        Arguments:
          *profiles: Profiles can be passed as a single argument (tuple or list
            of `Profile` or `ProfileGroup` instances) or as separate arguments
            (one `Profile` or `ProfileGroup` instance per one positional
            argument).
          default: Identifier of the profile (from profiles) to be selected by
            default.
          label: Optional label of the profile selector in the user interface
            (currently only used in web forms).  A default label will be used
            when None.

        """
        default = kwargs.pop('default', None)
        label = kwargs.pop('label', None)
        if len(profiles) == 1 and isinstance(profiles[0], (tuple, list)):
            profiles = profiles[0]
        if __debug__:
            profile_ids = []
            for profile in ProfileGroup.unnest(profiles):
                assert isinstance(profile, Profile), profile
                assert profile.id() not in profile_ids, "Duplicate profile id '%s'" % profile.id()
                profile_ids.append(profile.id())
            assert not kwargs, "Invalid keyword argument(s): %s" % ', '.join(kwargs.keys())
            assert default is None or default in profile_ids, (default, profile_ids)
        super(Profiles, self).__init__(profiles)
        self._default = default
        self._label = label

    def default(self):
        """Return identifier of the profile to be selected by default."""
        return self._default

    def label(self):
        """Return the user interface label of profile selector or None."""
        return self._label

    def unnest(self):
        return ProfileGroup.unnest(self)


class Filter(Profile):
    """Deprecated: Use Profile instead."""

    def __init__(self, id, name, condition=None):
        super(Filter, self).__init__(id, name, filter=condition)

    def condition(self):
        """Return the condition passed to the constructor."""
        return self._filter


Condition = Filter
"""Deprecated: Use `Profile` instead."""


class IN(pytis.data.Operator):
    """Symbolic specification of pytis.data.IN operator.

    This class creates a pytis data operator instance based on symbolic
    arguments and resolves these symbolic arguments into real arguments accepted
    by `pytis.data.IN`.  This makes it possible to display this operator in the
    user interface and save it within user profiles, because the data object and
    filter condition is defined by name rather than directly.

    See constructor arguments for details how they differ from `pytis.data.IN`
    arguments.

    """

    def __init__(self, column_id, spec_name, table_column_id, profile_id,
                 profile_name=None, condition=None, arguments=None):
        """Initialize the instance.

        Arguments:
          column_id (str): Identifier of the column, the value of which is
            tested for presence in the subquery; same as `column_id` argument of
            `pytis.data.IN`.
          spec_name (str): Name of the specification defining the subquery; data
            object of this specification will be created and passed to
            `pytis.data.IN` as `data`.
          table_column_id (str): Identifier of the column in spec_name used to
            search for the value of column_id; same as `table_column_id`
            argument of `pytis.data.IN`.
          profile_id (str): Identifier of an existing profile within spec_name.
            It can also be an id of a user defined profile saved through the
            profile manager by the current user, but in this case the profile
            name must be passed as profile_name and the corresponding filter
            condition must be passed as condition.  If None, no additional
            condition will be applied.
          profile_name (str): User visible profile title.  If given, profile_id
            is not searched within the specification, but it is supposed, that
            profile_id corresponds to a user defined profile obtained from form
            profile manager and its condition is passed within condition.
          condition: Additional condition to be applied together with the
            condition of the current profile (given by profile_id) or None.
          arguments: Arguments passed to the data object (if it is a table
            function); dictionary or None.

        """
        view_spec = pytis.config.resolver.get(spec_name, 'view_spec')
        data_object = pytis.util.data_object(spec_name)
        if profile_id is not None and profile_name is None:
            profile = find(profile_id, view_spec.profiles().unnest(), lambda p: p.id())
            if not profile:
                raise Exception("Profile %s of %s doesn't exist!" % (profile_id, spec_name))
            profile_condition = profile.filter()
            if condition:
                condition = pytis.data.AND(condition, profile_condition)
            else:
                condition = profile_condition
            profile_name = profile.title()
        self._column_id = column_id
        self._spec_name = spec_name
        self._table_column_id = table_column_id
        self._profile_id = profile_id
        self._profile_name = profile_name
        self._spec_title = view_spec.title()
        self._table_column_label = view_spec.field(table_column_id).label()
        self._condition = condition
        self._arguments = arguments
        if arguments is None:
            arguments = {}
        pytis.data.Operator.__init__(self, 'IN', column_id, data_object, table_column_id,
                                     condition, arguments)

    def original_args(self):
        return (self._column_id, self._spec_name, self._table_column_id, self._profile_id,
                self._profile_name, self._condition, self._arguments)

    def label(self):
        """Return a user interface label describing the operator."""
        label = self._spec_title
        if self._profile_name:
            label += ' / ' + self._profile_name
        label += " (%s)" % self._table_column_label
        return label


class GroupSpec(object):
    """Specification of form field layout in a single record presentation.

    Pytis forms are always either column based (tables) or layout based (record
    view, record edit form).  The layout defined by this class applies to the
    second category and specifies grouping of fields of a single record in this
    kind of forms.

    The layout constitutes of a group of items, where each of the items is one
    of the following:

      * string identifier refering to one of the fields present in fields
        specification,

      * `Button` instance to place action button inside the layout,

      * `Text` instance to place arbitrary text inside the layout,

      * recursively embedded group as a `GroupSpec` instance,

      * callable object (function) which returns one of the above.  The function
        must accept the current record (`PresentedRow` instance) as an argument.
        This allows building layouts dynamically depending on the properties of
        the record to be displayed within the layout.

    The items are composed either vertically (above each other) or horizontally
    (side by side).  Sophisticated layouts may be created by combining multiple
    nested layouts.

    """

    def __init__(self, items, orientation=Orientation.HORIZONTAL, label=None,
                 gap=2, border=3, align_hgroups=True, flexible=False):
        """Initialize the instance.

        Arguments:
          items: Contents of the group as a sequence of layout items (see
            `GroupSpec` for details about possible types of items).
          orientation: Defines how the fields are composed together as one of
            `Orientation` class constants.  Vertical group has items above each
            other, horizontal has items side by side.
          label: Group label as a (localizable) string displayed at the top of
            the group or None for unlabeled group.  Labeled groups are always
            framed.
          gap: Deprecated and unsupported by some form types.
          border: Deprecated and unsupported by some form types (particularly by
            web forms).
          align_hgroups (bool): Align contained horizontal groups so that their
            first field aligns with the fields of this group.  Contained
            horizontal groups within a vertical group of labeled fields are by
            default aligned with its parent group so that the label of the first
            field of the nested group is aligned with the labels of the fields
            of the parent group.  This option, when applied on the parent group,
            makes it possible to disable this alignment when it is not desired.
            It is currently only implemented for web forms.
          flexible (bool): This option currently only makes a difference in web
            forms.  When False (the default), the layout is enforced using
            tables.  Such layouts are fixed and cannot accommodate to different
            screen sizes.  When True, tables are avoided which makes the layout
            more flexible.  Horizontal groups will be automatically wrapped when
            there is not enough space to fit the items side by side.  Vertical
            groups will not align fields and labels, but may be styled easily.
            It is actually recommended to make all horizontal groups flexible to
            allow responsive layout, but the default is False for legacy
            reasons.

        """
        import lcg
        assert label is None or isinstance(label, basestring)
        assert isinstance(gap, int), gap
        assert gap >= 0
        assert orientation in public_attributes(Orientation)
        assert isinstance(align_hgroups, bool), align_hgroups
        assert isinstance(flexible, bool), flexible
        for i, item in enumerate(items):
            if isinstance(item, (tuple, list)):
                if not isinstance(items, list):
                    items = list(items)
                items[i] = GroupSpec(item, orientation=Orientation.VERTICAL)
            else:
                # No need for recursion, since the check is performed for each group on its level.
                assert (isinstance(item, (GroupSpec, Button, Text, basestring, lcg.Content)) or
                        callable(item)), item
        self._items = tuple(items)
        self._label = label
        self._orientation = orientation
        self._gap = gap
        self._border = border
        self._align_hgroups = align_hgroups
        self._flexible = flexible

    def items(self):
        """Return the group contents as a tuple."""
        return self._items

    def order(self):
        """Return the identifiers of all fields in this group and all subgroups."""
        fields = []
        for item in self._items:
            if isinstance(item, GroupSpec):
                fields.extend(item.order())
            elif isinstance(item, basestring):
                fields.append(item)
        return fields

    def label(self):
        """Return the group label."""
        return self._label

    def orientation(self):
        """Return the orientation of item layout; a constant from `Orientation`."""
        return self._orientation

    def gap(self):
        """Return the vertical gap between items (in dialog units)."""
        return self._gap

    def border(self):
        """Return the border size around the whole group (in dialog units)."""
        return self._border

    def align_hgroups(self):
        return self._align_hgroups

    def flexible(self):
        return self._flexible


class HGroup(GroupSpec):
    """Horizontal group in `layout` specification passed to `ViewSpec`.

    The items contained in this group are arranged horizontally (side by side),
    while the default arrangement (when items are passed as a list or tuple) is
    vertical.

    """

    def __init__(self, *items, **kwargs):
        super(HGroup, self).__init__(items, orientation=Orientation.HORIZONTAL, **kwargs)


class FieldSet(GroupSpec):
    """Labeled group with a border in `layout` specification passed to `ViewSpec`.

    The items inside this group will be visually surrounded by a thin border
    around and given label will be displayed at the top of this rectangle. The
    items are arranged vertically inside the rectangle.  Use an `HGroup` within
    group items to force horizontal arrangement.

    """

    def __init__(self, label, items, orientation=Orientation.VERTICAL):
        super(FieldSet, self).__init__(items, label=label, orientation=orientation)


class TabGroup(GroupSpec):
    """Tabbed layout specification."""

    def __init__(self, *tabs):
        """Initialize the instance.

        Arguments:
          *tabs: Tab specifications as (LABEL, GROUP) pairs, where LABEL is the
            tab label and GROUP is the tab contents as a `GroupSpec` instance.
            If GROUP is a sequence, it will be automatically turned into a
            vertical group.

        """
        items = [GroupSpec(xtuple(group), label=label, orientation=Orientation.VERTICAL)
                 for label, group in tabs]
        super(TabGroup, self).__init__(items, orientation=Orientation.VERTICAL)


ColumnLayout = HGroup
"""Deprecated: Use HGroup instead."""


class VGroup(GroupSpec):
    """Deprecated: Use a list or tuple instead."""

    def __init__(self, *items, **kwargs):
        super(VGroup, self).__init__(items, orientation=Orientation.VERTICAL, **kwargs)


class LHGroup(HGroup):
    """Deprecated: Use `FieldSet` with a `HGroup`."""

    def __init__(self, label, *items, **kwargs):
        kwargs['label'] = label
        super(LHGroup, self).__init__(*items, **kwargs)


class LVGroup(VGroup):
    """Deprecated: Use `FieldSet` instead."""

    def __init__(self, label, *items, **kwargs):
        kwargs['label'] = label
        super(LVGroup, self).__init__(*items, **kwargs)


class QueryFields(object):
    """Query fields specification.

    The specification of query fields is expressed using this class.  The
    constructor arguments define complete presentational and functional aspects
    of the query fields form.

    """

    def __init__(self, fields=(), autoapply=False, autoinit=False, layout=None, load=None,
                 save=None, on_main_form_selection=None, on_apply=None,
                 materialized_view=False, last_refresh=None, on_refresh=None, **kwargs):
        """Initialize the instance.

        Arguments:
          fields: Field specifications as in `ViewSpec`.
          autoapply (bool): If True, the query fields will be applied
            automatically after each change in field values.  When False (the
            default), the user needs to press a button to apply the field values
            explicitly.
          autoinit (bool): If True, the query fields will be applied with their
            default values automatically when the form is opened. Otherwise, the
            form is initially displayed empty and query field values must be
            applied manually when the fields are filled.
          layout: Form layout as in `ViewSpec`, with the difference, that a
            tuple or list is converted to a horizontal group containing all
            fields (`ViewSpec` default layout is vertical).
          load: Callable for loading query field values as a function of one
            argument which is the query fields `PresentedRow` instance.
          save: Function for saving query field values as a function of one
            argument which is the query fields `PresentedRow` instance.
          on_main_form_selection: When the form is used as a side form of a dual
            form, given callback function will be called on each row selection
            change in the main form.  Two arguments are passed to the callback,
            both are `PresentedRow` instances.  The first argument represents
            the selected main form row and the second represents the query
            fields.
          on_apply: Callback called when the "Apply" button is pressed (when
            autoapply is False) or when the form is automatically reloaded after
            a query fields change (when autoapply is True).  The callback is
            called before calling `argument_provider` or `condition_provider`
            and receives a single argument — a `PresentedRow` instance.
          materialized_view (bool): If True, the underlying DB object is
            supposed to be an SQL materialized view.  This slightly changes
            query fields behavior.  The "Apply" button is replaced by a "Refresh
            view" button, which does three things: 1) refreshes the underlying
            materialized view, 2) applies the query fields (if defined and if
            autoapply is not set) as the "Apply" button would, 3) updates the
            last refresh time displayed under the "Refresh view" button.
          last_refresh: A function to obtain the last refresh time.  Only
            applicable if materialized_view is True.  Called without arguments.
            Returns a Python `datetime.datetime` instance.
          on_refresh: Callback function called when "Refresh view" button is
            pressed after refreshing the form's underlying materialized view in
            the database.
          **kwargs: Other `ViewSpec` constructor arguments.

        """
        assert isinstance(fields, (tuple, list)), fields
        assert (on_main_form_selection is None or callable(on_main_form_selection)), \
            on_main_form_selection
        assert (on_apply is None or callable(on_apply)), on_apply
        assert isinstance(materialized_view, bool)
        assert (last_refresh is None or callable(last_refresh)), last_refresh
        assert (on_refresh is None or callable(on_refresh)), on_refresh
        assert materialized_view or (not last_refresh and not on_refresh), \
            (materialized_view, last_refresh, on_refresh)
        if __debug__:
            for f in fields:
                assert isinstance(f, Field), f
        if not fields:
            fields = (pytis.presentation.Field('_key', visible=False),)
        if layout is None:
            layout = [f.id() for f in fields if f.visible()]
        if isinstance(layout, (tuple, list)):
            layout = HGroup(*layout, flexible=True)
        self._autoapply = autoapply
        self._autoinit = autoinit
        self._load = load
        self._save = save
        self._on_main_form_selection = on_main_form_selection
        self._on_apply = on_apply
        self._materialized_view = materialized_view
        self._last_refresh = last_refresh
        self._on_refresh = on_refresh
        self._fields = tuple(fields)
        self._layout = layout
        self._kwargs = kwargs

    def fields(self):
        """Return the 'fields' passed to the constructor as a tuple."""
        return self._fields

    def autoapply(self):
        """Return value of the argument 'autoapply' passed to the constructor."""
        return self._autoapply

    def autoinit(self):
        """Return value of the argument 'autoinit' passed to the constructor."""
        return self._autoinit

    def load(self):
        """Return value of the argument 'load' passed to the constructor."""
        return self._load

    def save(self):
        """Return value of the argument 'save' passed to the constructor."""
        return self._save

    def on_main_form_selection(self):
        """Return value of the argument `on_main_form_selection` passed to the constructor."""
        return self._on_main_form_selection

    def on_apply(self):
        """Return value of the argument 'on_apply' passed to the constructor."""
        return self._on_apply

    def materialized_view(self):
        """Return value of the argument `materialized_view` passed to the constructor."""
        return self._materialized_view

    def last_refresh(self):
        """Return value of the argument `last_refresh` passed to the constructor."""
        return self._last_refresh

    def on_refresh(self):
        """Return value of the argument `on_refresh` passed to the constructor."""
        return self._on_refresh

    def view_spec_kwargs(self):
        """Return constructor arguments for `ViewSpec` instance creation."""
        return dict(fields=self._fields, layout=self._layout, **self._kwargs)


class ViewSpec(object):
    """Complete specification of presentational properties for forms.

    An instance of this class knows all presentational properties of a given
    entity (a table from the application's point of view). The class defines an
    API for accessing these properties. This API is used by the form classes.

    Each instance of this class defines properties for all presentation modes
    (edit form, editable list, etc.).

    Each form backend then uses only the part of the specification that is
    relevant to it.

    """

    def __init__(self, title, fields, **kwargs):
        """Initialize the instance.

        Arguments:
          title (str): The title of this view.  The title is used in browse form
            headings and in other contexts, where the entity is referred as
            whole (all the records).  Thus the title should mostly be in plural
            (for example 'Invoices').
          fields: The field specifications as a sequence of `Field` instances.
          singular (str): The title of a single item (one record) of the entity.
            If None, title is used in both contexts.
          layout: Single record form layout specification as a `GroupSpec`
            instance.  It is also possible to pass a sequence of items, which
            are automatically wrapped into a newly created `GroupSpec` instance
            with vertical arrangement. The items must be compatible with item
            types supported by `GroupSpec`.  If None, the default layout will
            automatically be a vertical group containing all fields defined by
            fields.
          list_layout: Specification of list layout as a `ListLayout` instance
            or None.
          columns: Specification of table form columns as a sequence of field
            identifiers from fields.  If not defined, the default column list
            will include all fields which don't have `column_width` set to zero
            or `disable_column` to true.
          actions: Specification of available user interface actions as a
            sequence of `Action` instances, nested sequences, or `ActionGroup`
            instances.  Using `ActionGroup` instances allows grouping of actions
            into titled groups for presentation purposes.  Titled groups are
            typically represented as nested submenus.  Nested sequences (tuples
            or lists), on the other hand, may be used to create unnamed groups
            which are visually separated from their neighbours.  Nested groups
            may be used inside other groups recursively.
          sorting: Default sorting in the same format as accepted by the `sort`
            argument of `pytis.data.Data.select`.  If None, the records will
            be sorted by the key column.
          grouping: Default visual grouping of table rows.  The value is a
            column identifier or a sequence of column identifiers.  Grouping
            allows you to visually group table rows, which have the same
            value(s) in grouping columns(s).  This usually only makes sense when
            the table is sorted by these columns.  Grouping is typically
            represented by slight changes in the background color.  Rows with
            the same values in grouping columns always have the same background
            color.  This color changes whenever one of the values changes.
          group_heading: Group heading allows additional representation of
            grouping (see above) and thus is only relevant when grouping is on.
            If a column identifier is specified, the value of this column will
            appear as a separate table row whenever a new group starts. An
            `lcg.TranslatableText` instance can also be passed as an
            interpolation template.  In this case the group heading will be
            produced by interpolation of the template (with python string
            formatting syntax such as `%(field_id)s`) by formatted field values
            of the first row of the group.  Most often, you will want to show
            group headings when the grouping columns are actually not shown in
            the table.  Group heading is currently only supported by web forms.
          check: Function to verify the integrity of the whole record.  May be
            specified as a single computer function (automatically wrapped by
            `computer`) or a sequence of such functions/computers. In the later
            case all functions will be called in the order in which they appear
            in the sequence.  As opposed to "validation" which only verifies
            whether a single value matches its data type and constraints (values
            of other fields are not available during validation), the check
            function verifies mutual compatibility of all form values.  The
            check function is called only after successful validation of all
            fields.  The check function returns None in case of success or an
            error message as a string in case of failure.  It is also possible
            to return a pair (field_id, message) where field_id is the id of the
            field which causes the problem. Given field will receive focus in
            this case, but it is recommended to use separate check functions in
            `Field` specification for this purpose.
          cleanup: A function for final actions after inserting/updating a
            record.  The function must accept two arguments — the first one is
            the row after performing the database operation (insert/update) and
            the second is the edited/inserted row before the database operation
            (row values may be changed by the operation — default values may be
            supplied and/or triggers/rules may modify the data). Both arguments
            are `PresentedRow` instances. Note, that you can also access the
            values before any user changes through the `original_row` method
            on the second argument. The cleanup function is run after committing
            the edit/insert form (using the "Ok" button) or after committing
            inline edit/insert regardless whether the record has been changed or
            not.  Note, that unlike check, cleanup is called after the database
            operation, but you can still abort the operation by rollback of the
            transaction (if the underlying database engine supports it).
          on_new_record: User defined record insertion function.  The default
            response to the users request to insert a new record is opening a
            form and inserting a new row into the underlying database object
            after its submission.  The user defined function may completely (or
            partially, see return value) override this behavior.  The function
            must accept a keyword argument `prefill` which contains a dictionary
            with field identifiers as keys and `Value` instances as values.
            Optionally, the function may also accept a keyword argument
            `transaction` containing the transaction for database operations.
            When the insertion is successful, the function should return the
            inserted row as a `PresentedRow` instance.  The user interface will
            refresh the current form and display this row as the current row if
            possible.  If the insertion didn't succeed (either for error or
            user's exit), None should be returned.  The third option is to
            return a dictionary.  In this case the dictionary is used as
            `prefill` and default handling is invoked with this prefill
            replacing the original one.
          on_copy_record: User defined record copying function.  If defined, it
            will be used instead of on_new_record when the new record is created
            by copying an existing record.  This function (unlike on_new_record)
            will receive one additional keyword argument `row` which contains
            the copied record as a `PresentedRow` instance.  The other arguments
            (`prefill` and `transaction`) have the same meaning as in
            on_new_record.  If not defined and on_new_record is defined,
            on_new_record is used also for copying. Handling the return value is
            the same as for on_new_record.
          on_edit_record: User defined record edit function.  The default
            response to the users request to edit an existing record is opening
            a form and updating the underlying database object after its
            submission.  The user defined function may completely (or partially)
            override this behavior.  The function must accept a keyword argument
            `row` which contains the edited row as a `PresentedRow` instance.
            The function may also define a keyword argument `transaction`.  In
            this case the current database transaction is passed through this
            argument.  Otherwise the transaction may be also accessed through
            `row.transaction`. The function will receive an additional keyword
            argument `prefill` in case that row editing is invoked from within a
            `pytis.form.ListField` (codebook field with
            `selection_type='SelectionType.LIST'`) which defines
            `codebook_update_prefill` (see `Field` constructor arguments). The
            function's return value is ignored.
          on_delete_record: User defined record deletion function.  If defined,
            it must be a function of one argument (the current record as a
            `PresentedRow` instance) which will be called on users request to
            delete a record.  Further processing of the deletion request will
            depend on the result value of the function as follows: If the
            function returns True, the deletion will continue by the default
            action (user is asked for confirmation and record is deleted) as if
            the function was not defined.  If None or False is returned the
            deletion is aborted.  If a string or unicode is returned, the
            message is printed as an error message and the deletion is aborted.
            If 1 is returned, the deletion is considered being already
            successfuly applied so only after-deletion actions (such as refresh)
            are performed.  Finally, if a `pytis.data.Operator` instance is
            returned, all records matching given condition are deleted without
            further prompting.
          redirect: Redirection for single record view/editing specified as a
            callable object (function) of one argument — the `PresentedRow`
            instance.  The function should return the name of the specification
            to use for given record.  If the function is not defined or it
            returns None, no redirection takes place. Redirection may be useful
            when a form lists records of different types (displaying only the
            fields which are common for all the subtypes) and you want to be
            able to open each particular record in a form which matches its
            subtype.  Note, that the same effect would be possible by defining
            the on_edit_record function.
          focus_field: Identifier of the field, which should automatically gain
            focus when a form is open.  You may also pass a function of one
            argument (`PresentedRow` instance), which returns the field
            identifier.  When None, or None is returned by the function, the
            first form field is focused by default.
          help (str): Detailed description of the view as a formatted text in
            the LCG Structured Text format.  This text is used for generating
            the on-line help and it is also possible to supply it in a separate
            file.  See the Help tutorial for more information.
          row_style: A `Style` instance determining the base style for all
            fields or a function of one argument (the `PresentedRow` instance)
            returning the `Style` for one row (based on its values).
          row_styles: A sequence of `StyleRule` instances determining the
            style of a row declaratively (the style of the first rule matching
            the row is used).  May not be combined with 'row_style'.  Unlike
            a function given as 'row_style', the rules are listed with their
            descriptions in the help of the view.  The method `row_style()`
            returns the function applying the rules.
          profiles: Predefined form profiles as `Profiles` instance or an
            ordinary sequence of `Profile` or `ProfileGroup` instances which
            will be automatically turned into a `Profiles` instance.  If not
            empty, the user interface will allow the user to switch between
            given profiles easily.  You will mostly need to use a `Profiles`
            instance if you want to specify which of the profiles is selected in
            the user interface by default.  Using `ProfileGroup` instances
            allows grouping of profiles into titled groups for presentation
            purposes.
          aggregations: A sequence of aggregation functions which should be
            turned on automatically for this view (in forms which support that).
            The items are `AGG_*` constants of `pytis.data.Data`.
          grouping_functions: Specification of available functions applicable to
            group by columns in an aggregated view as a sequence of (function,
            label, input_type, return_type), where function is identifier of an
            SQL function, label is the string title of given function,
            input_type is pytis data type class of function argument (the
            function must have just one argument) and return_type is the pytis
            data type instance of the function result.  When a user attempts to
            open an aggregated view of the form, she can select the columns used
            in the group by clause.
          aggregated_views: Specification of predefined aggregated views as a
            sequence of `AggregatedView` instances.
          bindings: A sequence of binding specifications as `Binding` instances.
            Defines the related side forms displayed typically as notebook tabs
            under the main form (or on the right side when `orientation` is
            vertical).
          orientation: Orientation of the splitter between the main form and
            side forms (defined by `bindings`).  One of the `Orientation` class
            constants.  The default orientation is horizontal, so the side forms
            are displayed under the main form. When set to
            `Orientation.VERTICAL`, the side forms will be displayed on the
            right side.
          folding: Initial folding state as a `Folding` instance. None means use
            the standard folding.
          arguments: Sequence of `DBBinding` instances defining table arguments,
            when the table is actually a row returning function. Otherwise it
            must be None.
          query_fields: `QueryFields` instance defining fields of a "query
            panel" or None when query fields are not used.  If defined, an
            additional panel containing these fields is attached to the list
            form.  The user can interactively enter values into these fields and
            refresh the form.  These values are automatically passed to the
            `argument_provider` and `condition_provider` functions so the form
            data may reflect these interactively entered values from the user
            interface.  If a sequence of field specifications is passed, it is
            automatically converted to a `QueryFields` instance with given
            fields.
          argument_provider: Function returning a dictionary of database
            function argument names (strings) as keys and `pytis.data.Value`
            instances as corresponding database function argument values.  If it
            is None, no arguments are provided.  If it returns None, the select
            should be cancelled.  The function is called with various keyword
            arguments, same as for condition_provider.  These arguments are
            described below in section Provider Arguments. Defining
            argument_provider makes sense only for database table functions.  It
            should be None for standard tables and views.
          condition_provider: Function returning a form filtering condition as a
            `pytis.data.Operator` instance.  If used (not None), the returned
            condition is applied in addition to any other conditions, such as
            the static condition defined by `condition` or conditions implied by
            form profiles, filtering, etc.  The function is called with various
            keyword arguments, same as for argument_provider.  These arguments
            are described below in section Provider Arguments.
          referer (str): Id of the referer column (one of the ids defined by
            fields) or None.  If None, the id of the data key column is used.
            The exported value of the referer column is used to refer to the
            given record in URIs.  Thus it should be a unique column and its
            exported values must contain only characters valid in the context of
            URI.  For example, if the referer column value is 123 and given
            pytis view (module) is mapped to the base URI '/some/path' by the
            web application, the record's URI will look like '/some/path/123'.
            Obviously, this attribute is currently only used in web
            applications.
          spec_name (str): Name of the original form specification if any.
          public (bool): Boolean flag indicating a public specification.

        The arguments `layout` and `columns` may be omitted.  Default layout and
        column list will be generated automatically based on the order of the
        field specifications in `fields`.

        Provider Arguments:

        Functions `condition_provider` and `argument_provider` are called with
        various keyword arguments.  Their list is below.  Only those arguments,
        which make sense in given case are actually passed.  The function should
        generally consume only the arguments it needs, but still accept all
        other keyword arguments (`**kwargs`) for the possibility of extending
        the available arguments in future pytis versions.

          - query_fields: `PresentedRow` instance with the current query field
            values from the user interface.  Only passed, when `query_fields`
            are defined in form specification.
          - main_form_row: `PresentedRow` instance with the current main form
            row values.  Only passed, when the form is displayed as a side form
            and currently only supported by wx forms (not web forms).
          - req: Current request object.  Only passed in web applications (not
            in wx forms).

        """
        self._kwargs = dict(kwargs, title=title, fields=fields)
        self._init(**self._kwargs)

    # Note: The list of available arguments is also duplicated in Specification.__init__,
    # so any changes here must be reflected there!

    def _init(self, title, fields, singular=None, layout=None, list_layout=None, columns=None,
              actions=(), sorting=None, grouping=None, group_heading=None, check=(), cleanup=None,
              on_new_record=None, on_copy_record=None, on_edit_record=None, on_delete_record=None,
              redirect=None, focus_field=None, help=None, row_style=None, row_styles=None,
              profiles=(), filters=(), default_filter=None,
              aggregations=(), grouping_functions=(), aggregated_views=(), bindings=(),
              orientation=Orientation.HORIZONTAL, folding=None,
              arguments=None, argument_provider=None, condition_provider=None,
              query_fields=None, referer=None, spec_name='', public=None):
        import lcg
        def err(msg, *args):
            """Return an assertion error message."""
            return spec_name + ": " + msg % args
        assert isinstance(title, basestring)
        if singular is None:
            singular = title
        else:
            assert isinstance(singular, basestring)
        assert isinstance(fields, (tuple, list)), fields
        self._field_dict = dict([(f.id(), f) for f in fields])
        self._fields = tuple(fields)
        self._spec_name = spec_name
        # Initialize the layout
        if layout is None:
            layout = GroupSpec([f.id() for f in self._fields], orientation=Orientation.VERTICAL)
        elif isinstance(layout, (list, tuple)):
            layout = GroupSpec(layout, orientation=Orientation.VERTICAL)
        if __debug__:
            assert isinstance(actions, (tuple, list)), actions
            assert isinstance(layout, GroupSpec), layout
            action_ids = [action.id() for action in ActionGroup.unnest(actions)]
            def recourse_group(group):
                for item in group.items():
                    if isinstance(item, GroupSpec):
                        recourse_group(item)
                    elif isinstance(item, Button):
                        assert item.action() is None or item.action() in action_ids, \
                            err("Unknown button action in layout: %s", item.action())
                    elif isinstance(item, (Text, lcg.Content)) or callable(item):
                        pass
                    else:
                        assert item in self._field_dict, err("Unknown field in layout: %r" % item,)
                        if self._field_dict[item].width() == 0:
                            log(OPERATIONAL, "Zero width field in layout:", item)

            def all_deps(fid):
                result = set((fid,))
                comp = self._field_dict[fid].computer()
                if comp:
                    for k in comp.depends():
                        result.update(all_deps(k))
                return result

            recourse_group(layout)
            for f in fields:
                assert isinstance(f, Field)
                if isinstance(f.computer(), CbComputer):
                    assert f.computer().field() in self._field_dict
                for attr in ('computer', 'editable', 'visible', 'check',
                             'runtime_filter', 'runtime_arguments'):
                    comp = getattr(f, attr)()
                    if isinstance(comp, Computer):
                        for dep in comp.depends():
                            assert dep in self._field_dict, \
                                err("Unknown field '%s' in dependencies for '%s' "
                                    "specification of '%s': %s", dep, attr, f.id(), comp)
                            if dep in comp.validate() and attr in ('runtime_filter',
                                                                   'runtime_arguments'):
                                assert f.id() not in all_deps(dep), \
                                    err("Cyclic dependency in '%s' specification of '%s'. "
                                        "Add '%s' to 'novalidate' to avoid recursion.",
                                        attr, f.id(), dep)
            if referer is not None:
                assert referer in [f.id() for f in fields], referer
        # Initialize `columns` specification parameter
        if columns is None:
            columns = tuple([f.id() for f in self._fields
                             if f.column_width() and not f.disable_column()])
        else:
            if __debug__:
                assert is_sequence(columns)
                for c in columns:
                    assert isinstance(c, basestring) and c in self._field_dict, \
                        err("Unknown column id in columns: %r", c)
                    f = self._field_dict[c]
                    assert not f.disable_column(), \
                        err("Disabled column in columns: %s", c)
        # Initialize other specification parameters
        if sorting is not None:
            assert is_sequence(sorting)
            if __debug__:
                for id, dir in sorting:
                    assert self.field(id) is not None, \
                        "Invalid sorting column '%s' in %s." % (id, spec_name)
                    assert dir in (pytis.data.ASCENDENT,
                                   pytis.data.DESCENDANT), \
                        "Invalid sorting direction '%s' in %s." % (dir, spec_name)
        if grouping is None:
            grouping = ()
            assert group_heading is None
        else:
            grouping = xtuple(grouping)
            assert group_heading is None or isinstance(group_heading, basestring), group_heading
            if __debug__:
                for id in grouping:
                    assert self.field(id) is not None, id
        check = tuple(computer(c) for c in xtuple(check))
        if __debug__:
            for c in check:
                if isinstance(c, Computer):
                    for arg in c.depends():
                        assert arg in self._field_dict, \
                            err("Unknown field '%s' in check function arguments: %s", arg, c)
        if filters:
            # 'filters' are for backwards compatibility.
            # Filters are compatible with profiles (they only define the
            # 'filter' property of the profile) so we can use them as
            # profiles directly.
            assert not profiles, "When using 'profiles', 'filters' cannot be used."
            profiles = Profiles(*filters, **{'default': default_filter})
        else:
            assert default_filter is None, default_filter
        if not isinstance(profiles, Profiles):
            assert isinstance(profiles, (tuple, list)), profiles
            profiles = Profiles(*profiles)
        assert isinstance(aggregations, (tuple, list))
        if __debug__:
            for agg in aggregations:
                assert agg in [getattr(pytis.data.Data, attr)
                               for attr in public_attributes(pytis.data.Data)
                               if attr.startswith('AGG_')]
        assert isinstance(grouping_functions, (tuple, list))
        assert isinstance(aggregated_views, (tuple, list))
        if __debug__:
            for av in aggregated_views:
                assert isinstance(av, AggregatedView), av
        assert isinstance(bindings, (tuple, list))
        if __debug__:
            binding_identifiers = []
            for b in bindings:
                assert isinstance(b, Binding), b
                if b.id() is not None:
                    assert b.id() not in binding_identifiers, \
                        err("Duplicate binding id: %s", b.id())
                    binding_identifiers.append(b.id())
            for agg in aggregations:
                assert agg in [getattr(pytis.data.Data, attr)
                               for attr in public_attributes(pytis.data.Data)
                               if attr.startswith('AGG_')]
        assert orientation in public_attributes(Orientation)
        assert cleanup is None or callable(cleanup)
        assert on_new_record is None or callable(on_new_record)
        assert on_copy_record is None or callable(on_copy_record)
        assert on_edit_record is None or callable(on_edit_record)
        assert on_delete_record is None or callable(on_delete_record)
        assert redirect is None or callable(redirect)
        assert (focus_field is None or callable(focus_field) or
                isinstance(focus_field, basestring)), focus_field
        assert row_style is None or isinstance(row_style, Style) or callable(row_style), \
            row_style
        assert row_styles is None or (isinstance(row_styles, (tuple, list)) and
                                      all(isinstance(r, StyleRule) for r in row_styles)), \
            row_styles
        assert row_style is None or row_styles is None, "Both row_style and row_styles given."
        if row_styles is not None:
            row_styles = tuple(row_styles)
            row_style = _style_function(row_styles)
        assert help is None or isinstance(help, basestring)
        assert argument_provider is None or callable(argument_provider)
        assert condition_provider is None or callable(condition_provider)
        if query_fields and isinstance(query_fields, (tuple, list)):
            query_fields = QueryFields(query_fields)
        else:
            assert query_fields is None or isinstance(query_fields, QueryFields), query_fields
        # See the notes in Profile constructor for more details about folding specification.
        if isinstance(folding, int):
            folding = [folding, []]
        elif isinstance(folding, Folding):
            folding = [folding.level(), []]
        elif hasattr(folding, 'folding_state'):
            folding = folding.folding_state()
        self._title = title
        self._singular = singular
        self._columns = columns
        self._layout = layout
        self._list_layout = list_layout
        self._actions = actions
        self._sorting = sorting
        self._grouping = grouping
        self._group_heading = group_heading
        self._check = check
        self._cleanup = cleanup
        self._on_new_record = on_new_record
        self._on_copy_record = on_copy_record
        self._on_edit_record = on_edit_record
        self._on_delete_record = on_delete_record
        self._redirect = redirect
        self._focus_field = focus_field
        self._help = help
        self._row_style = row_style
        self._row_styles = row_styles
        self._profiles = profiles
        self._aggregations = tuple(aggregations)
        self._grouping_functions = tuple(grouping_functions)
        self._aggregated_views = tuple(aggregated_views)
        self._bindings = tuple(bindings)
        self._orientation = orientation
        self._folding = folding
        self._arguments = arguments
        self._argument_provider = argument_provider
        self._condition_provider = condition_provider
        self._query_fields = query_fields
        self._referer = referer

    def clone(self, other):
        """Clone this instance with another `ViewSpec` instance and return the clone.

        The cloned instance inherits all attributes from this instance and from
        the other instance passed as an argument, where the attributes of the
        latter instance take precedence.

        """
        assert isinstance(other, ViewSpec), other
        kwargs = dict(self._kwargs, **other._kwargs)
        return ViewSpec(**kwargs)

    def title(self):
        """Return the view title as a string."""
        return self._title

    def singular(self):
        """Return the singular title (one item/record) as a string."""
        return self._singular

    def fields(self):
        """Return a tuple of all field specifications as `Field` instances."""
        return self._fields

    def field(self, id):
        """Return the field specification for the given id as a `Field` instance.

        If no such field exists, return None.

        """
        return self._field_dict.get(id)

    def layout(self):
        """Return form layout as a `GroupSpec` instance."""
        return self._layout

    def list_layout(self):
        """Return list layout as a `ListLayout` instance."""
        return self._list_layout

    def columns(self):
        """Return a tuple of field identifiers present in table form columns."""
        return self._columns

    def actions(self, unnest=False):
        """Return the action specification."""
        if unnest:
            return ActionGroup.unnest(self._actions)
        else:
            return self._actions

    def sorting(self):
        """Return the default sorting specification."""
        return self._sorting

    def grouping(self):
        """Return a tuple of column ids used for default visual grouping."""
        return self._grouping

    def group_heading(self):
        """Return the group heading column id (or None)."""
        return self._group_heading

    def cleanup(self):
        """Return the function performing final actions when committing the form."""
        return self._cleanup

    def check(self):
        """Return a tuple of functions performing record integrity checks."""
        return self._check

    def on_new_record(self):
        """Return the function implementing insertion of a new record, or None."""
        return self._on_new_record

    def on_copy_record(self):
        """Return the function implementing insertion of a copied record, or None."""
        return self._on_copy_record

    def on_edit_record(self):
        """Return the function implementing record editing, or None."""
        return self._on_edit_record

    def on_delete_record(self):
        """Return the function implementing record deletion, or None."""
        return self._on_delete_record

    def redirect(self):
        """Return the function providing redirection to an alternative specification name."""
        return self._redirect

    def focus_field(self):
        """Return a field id or a function determining which form field gets initial focus."""
        return self._focus_field

    def help(self):
        """Return the detailed help text."""
        return self._help

    def row_styles(self):
        """Return the row style rules given in the constructor as a tuple or None."""
        return self._row_styles

    def row_style(self):
        """Return the default row style, or a function computing it."""
        return self._row_style

    def profiles(self):
        return self._profiles

    def aggregations(self):
        """Return default aggregation functions as a tuple."""
        return self._aggregations

    def grouping_functions(self):
        """Return specification of available grouping functions as a tuple."""
        return self._grouping_functions

    def aggregated_views(self):
        """Return predefined aggregated views as a tuple."""
        return self._aggregated_views

    def bindings(self):
        """Return bindings as a tuple."""
        return self._bindings

    def orientation(self):
        return self._orientation

    def folding(self):
        """Return folding in the format produced by `FoldableForm.Folding.folding_state`."""
        return self._folding

    def arguments(self):
        """Return None or a sequence of table function arguments."""
        return self._arguments

    def argument_provider(self):
        """Return None or a function generating database table function arguments."""
        return self._argument_provider

    def condition_provider(self):
        """Return None or a function generating the additional form filtering condition."""
        return self._condition_provider

    def query_fields(self):
        """Return a `QueryFields` instance or None if no query fields are defined."""
        return self._query_fields

    def referer(self):
        """Return the id of the referer column as a string or None."""
        return self._referer

    def spec_name(self):
        """Return the name of the corresponding specification as a basestring.

        An empty string may be returned if the name is unknown.

        """
        return self._spec_name


class BindingSpec(object):
    """DEPRECATED: Use `Binding` instead.

    Defines the properties of binding two forms when combined into a dual form.
    Both the data binding and some presentation properties of the connection are
    defined.

    Usage is as follows:

    The `binding_spec` function in the specification of any view returns a
    dictionary of all possible bindings of this view with other views.  The
    dictionary is keyed by specification names and the value is the
    `BindingSpec` instance.

    For example, when creating a dual form 'A::B', the `binding_spec` entry for
    view 'B' (in the role of the side form) is retrieved from view 'A' (in the
    role of the main form).

    """

    def __init__(self, title=None, binding_column=None, side_binding_column=None,
                 hide_binding_column=True, append_condition=None, condition=None, description=None,
                 help=None, orientation=Orientation.HORIZONTAL):
        """Initialize the specification.

        Arguments:
          title (str): The title of the dual form.  If omitted, the title will
            be provided automatically as a concatenation of the titles of both
            involved forms.
          binding_column (str): The identifier of the binding column.  The
            binding column determines filtering of the side form depending on
            the current main form row.  If specified, side form will be filtered
            to contain only the rows, which have the same values in the binding
            column as the current main form row.  Use the argument
            side_binding_column if the identifier of the binding column is
            different in the side form.  Using the binding column is optional
            and if omitted, the filtering depends solely on the `condition`
            argument.
          side_binding_column (str): Identifier of the binding column in the
            side form.  The default value None means to use the same identifier
            as given by binding_column.
          hide_binding_column (bool): The binding column is hidden by default in
            the side form.  Pass a false value to this argument to unhide it.
          condition: A function of one argument (the `PresentedRow` instance)
            returning the current side form condition (a `pytis.data.Operator`
            instance) for given main form row.  If used together with the
            binding column, the condition will be used in conjunction with the
            binding column condition.  If binding_column is None, this condition
            will be used solely.
          description (str): A brief description of this dual connection of the
            forms.
          help (str): Detailed description of this dual connection as a
            formatted text in the LCG Structured Text format.  This text is used
            for generating the on-line help and it is also possible to supply it
            in a separate file.  See the Help tutorial for more information.
          orientation: The default orientation of the dual form separator as one
            of `Orientation` constants.  In horizontal orientation, the main
            form is above the side form, in vertical it is on the left side.

        """
        assert title is None or isinstance(title, basestring), title
        assert binding_column is None or isinstance(binding_column, basestring), binding_column
        assert side_binding_column is None or isinstance(side_binding_column, basestring)
        assert isinstance(hide_binding_column, bool), hide_binding_column
        if append_condition is not None:
            # Backwards compatibility
            assert condition is None, "Can't use 'append_condition' (deprecated) with 'condition'."
            condition = append_condition
        assert condition is None or callable(condition), condition
        assert condition is not None or binding_column is not None, \
            "You must specify at least one of 'condition', 'binding_column'."
        assert description is None or isinstance(description, basestring), description
        assert help is None or isinstance(help, basestring), help
        assert orientation in public_attributes(Orientation), orientation
        self._title = title
        self._binding_column = binding_column
        if side_binding_column is None:
            side_binding_column = binding_column
        self._side_binding_column = side_binding_column
        self._hide_binding_column = hide_binding_column
        self._description = description
        self._help = help
        self._condition = condition
        self._orientation = orientation

    def title(self):
        return self._title

    def description(self):
        return self._description

    def help(self):
        return self._help

    def binding_column(self):
        return self._binding_column

    def side_binding_column(self):
        return self._side_binding_column

    def hide_binding_column(self):
        return self._hide_binding_column

    def condition(self):
        return self._condition

    def orientation(self):
        return self._orientation

    def arguments(self):
        return None


NO_NAVIGATION = 'NO_NAVIGATION'
"""Value of 'restrict_navigation' preventing navigation altogether.

    Technically it is a URI prefix which no URI can match (it has no scheme), so
    the browser denies any navigation.  Suitable for a document generated by the
    application itself, where all the links are known in advance.

"""

SAME_ORIGIN = 'SAME_ORIGIN'
"""Value of 'restrict_navigation' allowing navigation within the loaded URI origin.

    Only navigation to URIs with the same scheme and authority (host and port)
    as the URI loaded into the browser is allowed.  Only applies when the
    displayed content is an URI -- there is no origin to restrict to otherwise.

"""


class ViewerContent(object):
    """Abstract base class of content specifications for viewer forms.

    Instances of the derived classes define the content displayed by a viewer
    form defined by 'Binding'.  They only describe what to display and under
    which navigation policy -- the display itself is performed by the form (see
    'pytis.form.WebForm').

    """

    def __init__(self, content):
        """Initialize the instance.

        Arguments:
          content: The content to be displayed or a function of one argument (the
            main form 'PresentedRow' instance) returning it.  The kind of the
            content is defined by the derived class.  See also 'ColumnContent'
            for reading the content from a column of the main form.

        """
        self._content = content

    def content(self, row, arguments=None):
        """Return the content to be displayed.

        Arguments:
          row: The main form 'PresentedRow' instance.
          arguments: Table arguments of the form which 'row' belongs to.  Only
            relevant for the derived classes which read the content from the
            database (see 'ColumnContent').

        """
        if callable(self._content):
            return self._content(row)
        return self._content


class WebContent(ViewerContent):
    """Web content to be displayed in an embedded browser.

    The content is an URI, an HTML string or an 'lcg.Content' instance.  An URI
    is recognized by its scheme, so it must always include one (such as
    'https://').

    """

    def __init__(self, content, base_uri='', resource_provider=None,
                 restrict_navigation=None, on_navigation=None, inline=False):
        """Initialize the instance.

        Arguments:
          content: URI, HTML string or 'lcg.Content' instance (or a function
            returning it), as described in the parent class.  None (such as
            an empty column value) displays an empty page.
          base_uri (str): Base URI of the document.  Relative URIs within the
            document are relative to this URI.  Only applies to HTML strings
            ('lcg.Content' instances are exported with their own base URI).
          resource_provider: 'lcg.ResourceProvider' instance providing external
            resources for the document (images, scripts, stylesheets).  Only
            applies to HTML strings ('lcg.Content' instances carry their own
            resources).
          restrict_navigation: Restriction of further navigation within the
            browser.  May be a URI prefix (string), which only allows navigation
            to URIs starting with given prefix, a function of one argument (the
            URI) returning True to allow the navigation and False to prevent it,
            'NO_NAVIGATION' to prevent any navigation at all, 'SAME_ORIGIN'
            (only applies when the content is an URI) to allow navigation within
            its origin, or None to allow any navigation.
          on_navigation: Function called before the browser navigates to a URI.
            It is called with two arguments -- the URI and the browser
            ('pytis.api.Browser' instance).  In a side form, the main form
            'PresentedRow' instance is passed in addition as the keyword
            argument 'row'.  The returned value decides what happens next: True
            (or None) allows the navigation, False prevents it and a function
            prevents it and is called (with no arguments) once the navigation is
            canceled.  The last case makes it possible to perform an arbitrary
            action instead of loading the URI, such as processing the result of
            an authorization performed by an external service.  The action must
            be returned rather than performed directly, because 'on_navigation'
            is called while the browser decides about the navigation, where
            longer operations (network access, dialogs) would block it.
          inline (bool): Only applies to web forms (ignored in the wx
            application), where the content is by default displayed as a
            separate document in an iframe.  If True, the content is displayed
            directly within the page instead.  This only applies to
            'lcg.Content' instances and HTML strings (HTML fragments, not
            complete documents), URIs and 'XMLContent' are always displayed in
            an iframe.  Note that the style sheets of the content then apply
            to the whole page, so their rules must be restricted to the
            content (such as by a class of a container wrapping the content).

        """
        assert on_navigation is None or callable(on_navigation), on_navigation
        assert isinstance(inline, bool), inline
        super(WebContent, self).__init__(content)
        self._base_uri = base_uri
        self._resource_provider = resource_provider
        self._restrict_navigation = restrict_navigation
        self._on_navigation = on_navigation
        self._inline = inline

    def base_uri(self):
        return self._base_uri

    def resource_provider(self):
        return self._resource_provider

    def restrict_navigation(self):
        return self._restrict_navigation

    def on_navigation(self):
        return self._on_navigation

    def inline(self):
        return self._inline


class PdfContent(ViewerContent):
    """PDF document to be displayed in an embedded PDF viewer.

    The content is the document as 'bytes', a file like object or a
    'fitz.Document' instance.

    """


class XMLContent(WebContent):
    """XML document to be displayed in an embedded browser.

    The content is an XML document as a string or 'bytes'.  The form converts
    it into HTML with syntax highlighting (see 'pytis.util.xml_to_html'), so it
    is displayed in the browser in a human readable form.

    """

    def __init__(self, content, style='pastie', **kwargs):
        """Initialize the instance.

        Arguments:
          content: XML document as a string or 'bytes' (or a function returning
            it), as described in the parent class.  'bytes' are decoded using
            the encoding declared in the document (UTF-8 when not declared).
          style (str): Name of the syntax highlighting style, as described in
            'pytis.util.xml_to_html'.
          kwargs: Other arguments as accepted by the parent class.

        """
        super(XMLContent, self).__init__(content, **kwargs)
        self._style = style

    def style(self):
        return self._style


class ColumnContent(object):
    """Mixin for content specifications reading the content from a main form column.

    Combined with a 'ViewerContent' subclass, it defines a side form displaying
    the value of given main form column.  The constructor takes the column
    identifier instead of the content and the remaining arguments are passed to
    the 'ViewerContent' subclass.

    """

    def __init__(self, column, **kwargs):
        assert isinstance(column, basestring), column
        super(ColumnContent, self).__init__(column, **kwargs)

    def column(self):
        return self._content

    def content(self, row, arguments=None):
        column = self._content
        value = row[column].value()
        if value is None and isinstance(row.type(column), pytis.data.Big):
            # 'pytis.data.Big' column values are not included in the list form
            # select (see 'pytis.form.ListForm._select_columns'), so they must
            # be read from the database separately.  Only the column itself is
            # read -- the other values are already present in the form row.
            data = row.data()
            key_columns = [c.id() for c in data.key()]
            columns = key_columns if column in key_columns else key_columns + [column]
            value = data.row(row[key_columns[0]], columns=columns,
                             arguments=arguments)[column].value()
        return value


class WebColumnContent(ColumnContent, WebContent):
    """Web document read from a main form column, see 'ColumnContent'."""


class XMLColumnContent(ColumnContent, XMLContent):
    """XML document read from a main form column, see 'ColumnContent'."""


class PdfColumnContent(ColumnContent, PdfContent):
    """PDF document read from a main form column, see 'ColumnContent'."""


class Binding(object):
    """Specification of a binding to other view.

    Defines the relation of two specifications for their use within a dual/multi
    form.  The presentation is usually implemented as a pair of forms where one
    is master (main form) and the other is slave (side form). Multi form has one
    main form and several side forms, but one binding always defines the
    relation of one main form and one side form.  This relation is defined
    within the `bindings` parameter of `ViewSpec` specification of the main form
    and defines its connection to the side form.

    """

    def __init__(self,
                 id,  # type: str
                 title,  # type: str
                 name=None,  # type: Optional[str]
                 binding_column=None,  # type: Optional[str]
                 condition=None,  # type: Optional[Callable[..., Any]]
                 descr=None,  # type: Optional[str]
                 single=False,  # type: bool
                 enabled=True,  # type: Union[bool, Callable[..., bool]]
                 arguments=None,  # type: Optional[Callable[..., Dict[str, Any]]]
                 prefill=None,  # type: Optional[Callable[..., Dict[str, Any]]]
                 search=None,  # type: Optional[Callable[..., Any]]
                 content=None,  # type: Optional[Union[str, Callable[..., Any], ViewerContent]]
                 content_type=None,  # type: Optional[str]
                 uri=None,  # type: Optional[str]
                 ):
        """Initialize the instance.

        Arguments:
          id (str): Identifier of the binding.  It must be unique among all
            objects identifiers within a given form.
          title (str): Title used for the list of related records.
          name (str): Name of the related specification.
          binding_column (str): The string identifier of the binding column. The
            meaning depends on the type of the binding.  The binding can be 1:1
            or 1:N and is determined by the `single` argument (below). Binding
            column can be combined with a `condition` to further restrict the
            relation or can be completely omitted and only a generic condition
            may be used to define the relation.  In this case, however, the
            application has no information about the type of the binding and may
            not be able to offer some features which require this knowledge.
            This argument may be used as positional.
          condition: A function of one argument (the `PresentedRow` instance)
            returning the current binding condition (a `pytis.data.Operator`
            instance) to filter the data of the dependent form for given main
            form row.  If used together with the binding column, the condition
            will be used in conjunction with the binding column condition.  If
            binding_column is None, this condition will be used solely.
          arguments: Function of a single argument (`PresentedRow` instance)
            returning a dictionary of table arguments.  This function may be
            provided only when the side form table is actually a row returning
            function.  Otherwise arguments must be None.
          descr (str): Binding description text (to be used in on-line help
            etc).
          single (bool): Flag indicating whether this binding corresponds to a
            1:1 relation (True value) or 1:N relation (False value). Simply put,
            when single is False (the default), the side form is a list of
            related records (browse form), when True, the side form is a view of
            a single related record (show form). Consequently, the value of this
            flag determines the meaning of the binding_column argument.  For the
            1:1 relation, there is exactly one record in the related view
            corresponding to one record of the main form. The binding_column in
            this case is the identifier of a column in main form specification
            which must have a codebook specification pointing to the related
            view.  For the 1:N relation the binding column must exist in the
            related view and must have a codebook (foreign key) specification
            pointing to the main form (the view for which the binding is used).
          enabled: Boolean value or a function of one argument (`PresentedRow`
            instance).  If the value is True or if the function returns True for
            given main form row, the side form defined by this binding is
            displayed, otherwise it is inactive (currently only implemented for
            web forms, where the side form is actually completely left out).
          prefill: Function of one argument (the main form record) returning a
            dictionary of values to prefill in the side form's new record. The
            dictionary keys are field identifiers and values are internal
            (python) values.  If prefill is None and binding_column is
            specified, the default prefill is automatically generated using the
            binding column value.
          search: Function of one argument (`PresentedRow` instance) returning
            search parameters to perform side form search on main form
            navigation.  The function will receive the current main form record
            and should return a side form search condition.  The first matching
            side form row will be automatically selected on each main form
            record change (after side form filtering by
            binding_column/condition).  The returned condition may be a
            `pytis.data.Operator` instance, `pytis.data.Value` instance
            representing the side form key column value or a dictionary of
            column values (keys are column identifiers and values are
            `pytis.data.Value` instances).
          content: `ViewerContent` instance defining the content to be displayed
            in the side form.  If not None, the binding is not a standard data
            form, but an embedded "viewer" of that content.  In this case the
            arguments name, binding_column, condition, arguments and prefill
            make no sense and must be None.  The particular `ViewerContent`
            subclass (`WebContent`, `XMLContent`, `PdfContent` or their
            `ColumnContent` variants) determines the kind of the content and the
            way it is displayed.  A function or a column identifier may also be
            passed directly together with `content_type` below, but this form is
            deprecated.
          content_type (str): Deprecated.  Only applies when `content` is not a
            `ViewerContent` instance, in which case it is converted to one
            according to this value: `'pdf'` to `PdfContent`, anything else to
            `WebContent` (or to their `ColumnContent` variants when `content` is
            a column identifier).  Note that `WebContent` covers URIs, HTML
            strings and `lcg.Content` instances alike -- they are distinguished
            by the value itself, so declaring the type is no longer necessary.
            `'uri'` additionally implies `restrict_navigation=SAME_ORIGIN`,
            which used to be hardwired for this content type.
          uri: Deprecated.  Use content with a `WebContent` instance.

        """
        assert isinstance(id, basestring), id
        assert isinstance(title, basestring), title
        if name is not None:
            assert isinstance(name, basestring), name
            assert binding_column is None or isinstance(binding_column, basestring), binding_column
            assert condition is None or callable(condition), condition
            assert arguments is None or callable(arguments), arguments
            assert condition is not None or binding_column is not None or arguments is not None, \
                "At least one of 'binding_column', 'condition', `arguments' must be used."
            assert isinstance(single, bool), single
            assert prefill is None or callable(prefill), prefill
            assert content is None, content
        else:
            if uri is not None:
                assert content is None, content
                content = uri
                content_type = 'uri'
            if isinstance(content, ViewerContent):
                assert content_type is None, \
                    "'content_type' makes no sense together with a 'ViewerContent' instance."
            else:
                # Convert the deprecated form of the specification, so that the
                # rest of the code only deals with 'ViewerContent' instances.
                assert isinstance(content, basestring) or callable(content), content
                assert content_type in (None, 'html', 'lcg', 'uri', 'pdf'), content_type
                if isinstance(content, basestring):
                    # A string used to be the identifier of the main form column.
                    cls = {'pdf': PdfColumnContent}.get(content_type, WebColumnContent)
                else:
                    cls = {'pdf': PdfContent}.get(content_type, WebContent)
                if content_type == 'uri':
                    # This content type used to imply the same origin restriction.
                    content = cls(content, restrict_navigation=SAME_ORIGIN)
                else:
                    content = cls(content)
            assert name is binding_column is condition is arguments is prefill is None
        assert enabled is None or isinstance(enabled, bool) or callable(enabled), enabled
        self._id = id
        self._title = title
        self._name = name
        self._binding_column = binding_column
        self._condition = condition
        self._descr = descr
        self._single = single
        self._enabled = enabled
        self._arguments = arguments
        self._prefill = prefill
        self._search = search
        self._content = content

    def id(self):
        return self._id

    def title(self):
        return self._title

    def name(self):
        return self._name

    def binding_column(self):
        return self._binding_column

    def condition(self):
        return self._condition

    def descr(self):
        return self._descr

    def single(self):
        return self._single

    def enabled(self):
        return self._enabled

    def arguments(self):
        return self._arguments

    def prefill(self):
        return self._prefill

    def search(self):
        return self._search

    def content(self):
        return self._content


class NestedRows(object):
    """Specification of rows of another view edited within a record.

    Used as the `nested_rows` argument of `Field` to make the field value a
    sequence of nested rows (`PresentedRow` instances) edited together with
    the main record, such as invoice items within an invoice.  The nested rows
    are either rows of another specification related to the main record
    through a binding column (when `name` is given) or virtual rows of given
    `fields` (in virtual forms, where nothing is saved).

    The field value (`row[key]`) is a tuple of the nested rows (`PresentedRow`
    instances), which may also be indexed and iterated directly.  The method
    `PresentedRow.nested` gives access to the nested rows allowing also adding
    and removing them.

    When prefilling the field value (such as in the `prefill` argument of
    `PresentedRow` or forms), the sequence of nested rows may also contain
    dictionaries of field values, each creating a new nested row.

    Forms display the nested rows as a table (grid) of nested fields.  The
    field should typically be `compact` (see `Field`), so that the table may
    use the full width of the form and the field label with its icons is
    displayed above it.

    """

    def __init__(self, name=None, binding_column=None, fields=None, columns=None, rows=1,
                 prefill=None, sorting=None, position=None, footer=None, inherit=None):
        """Initialize the instance.

        Arguments:
          name (str): Name of the specification of the nested rows.  Its data
            object is used to load the nested rows of an existing record and to
            save the changes.  Exclusive with `fields`.
          binding_column (str): Identifier of the column of the nested rows
            specification referring to the key of the main record (1:N
            relation).  Mandatory when `name` is given.  Nested rows of an
            existing record are those where this column equals the main record
            key.  The column is set to the main record key on insertion.
          fields (tuple): Sequence of `Field` instances defining virtual nested
            rows not bound to any specification.  Exclusive with `name`.  The
            first non-virtual field is the key.
          columns (tuple): Identifiers of the fields of the nested rows displayed
            in the form.  If None, the form decides which fields to display.
          rows (int): Initial number of (empty) nested rows of a new record.
          prefill: Function of one argument (the main record as a
            `PresentedRow` instance) returning a dictionary of values to prefill
            in new nested rows.  The dictionary keys are field identifiers and
            values are `pytis.data.Value` instances or internal Python values.
          sorting (tuple): Sorting of the nested rows of an existing record in
            the same format as the `sorting` argument of `pytis.data.Data.select`.
            If None, the nested rows are sorted by the `position` column when it
            is a data column, otherwise the sorting of the data object is used.
          position (str): Identifier of an integer field of the nested rows
            which is automatically set to the position of each nested row
            (counted from 1) whenever the nested rows are loaded, added or
            removed.  The field must be present in the fields of the nested
            rows.  When virtual, it allows computing values depending on the row
            position.  When it is a data column, it also saves the order of the
            nested rows.
          footer (tuple): Identifiers of the fields of the main record displayed
            in a row below the nested rows, aligned with their `columns`.  None
            items denote empty cells.  The field label is displayed in the cell
            on the left when it is empty.  The fields must not be present
            elsewhere in the form layout.
          inherit: Fields of the nested rows taking their values from fields
            of the main record.  The values are set on creation of the nested
            rows and updated whenever they change in the main record, so the
            computers, runtime filters etc. of the nested rows may depend on
            them.  Given as a dictionary mapping the field identifiers of the
            nested rows to the field identifiers of the main record or as a
            sequence of field identifiers when they are the same in both.

        """
        assert (name is None) != (fields is None), "Exactly one of 'name', 'fields' required."
        assert name is None or isinstance(name, basestring), name
        assert (binding_column is None) == (name is None), binding_column
        assert binding_column is None or isinstance(binding_column, basestring), binding_column
        assert fields is None or (isinstance(fields, (tuple, list)) and
                                  all(isinstance(f, Field) for f in fields)), fields
        assert columns is None or isinstance(columns, (tuple, list)), columns
        assert isinstance(rows, int) and rows >= 0, rows
        assert prefill is None or callable(prefill), prefill
        assert sorting is None or isinstance(sorting, (tuple, list)), sorting
        assert position is None or isinstance(position, basestring), position
        assert footer is None or isinstance(footer, (tuple, list)), footer
        assert inherit is None or isinstance(inherit, (dict, tuple, list)), inherit
        self._name = name
        self._binding_column = binding_column
        self._fields = tuple(fields) if fields is not None else None
        self._columns = tuple(columns) if columns is not None else None
        self._rows = rows
        self._prefill = prefill
        self._sorting = sorting
        self._position = position
        self._footer = tuple(footer) if footer is not None else None
        if inherit is None:
            inherit = {}
        elif not isinstance(inherit, dict):
            inherit = {key: key for key in inherit}
        self._inherit = inherit

    def name(self):
        return self._name

    def binding_column(self):
        return self._binding_column

    def fields(self):
        return self._fields

    def columns(self):
        return self._columns

    def rows(self):
        return self._rows

    def prefill(self):
        return self._prefill

    def sorting(self):
        return self._sorting

    def position(self):
        return self._position

    def footer(self):
        return self._footer

    def inherit(self):
        return self._inherit


class SelectionType(object):
    """Definition of available selection types for enumeration fields."""
    CHOICE = 'CHOICE'
    """Pull-down menu selection from enumaration display values."""
    RADIO = 'RADIO'
    """Radio box with a radio button for each enumeration display value."""
    LISTBOX = 'LISTBOX'
    """Scrollable list selection from enumaration display values."""
    LIST = 'LIST'
    """Scrollable list with all codebook columns."""
    CODEBOOK = 'CODEBOOK'
    """Hand-editable code entry field with a Codebook form invocation button."""
    CHECKLIST = 'CHECKLIST'
    """List with a checkbox for each enumeration value (only for multi-value/Array fields)."""
    # Backwards compatibility options
    RADIO_BOX = RADIO
    """Deprecated.  Equivalent to `RADIO`."""
    LIST_BOX = LISTBOX
    """Deprecated.  Equivalent to `LISTBOX`."""


class PostProcess(object):
    """Enumeration class defining constants for post-processing of user input."""
    UPPER = 'UPPER'
    """Convert all letters to uppercase."""
    LOWER = 'LOWER'
    """Convert all letters to lowercase."""


class TextFilter(object):
    """Enumeration class defining constants for filtering of user input."""
    ASCII = 'ASCII'
    """Non-ASCII characters are filtered out."""
    ALPHA = 'ALPHA'
    """Non-alphabetic characters are filtered out."""
    FLOAT = 'FLOAT'
    """All non-numeric characters except '.' are filtered out."""
    ALPHANUMERIC = 'ALPHANUMERIC'
    """Non-alphanumeric characters are filtered out."""
    NUMERIC = 'NUMERIC'
    """Non-numeric characters are filtered out."""
    INCLUDE_LIST = 'INCLUDE_LIST'
    """Use an include list.

    The validator checks whether the user input is contained in the list and
    reports an error if it is not.

    """
    EXCLUDE_LIST = 'EXCLUDE_LIST'
    """Use an exclude list.

    The validator checks whether the user input is contained in the list and
    reports an error if it is.

    """


@python_2_unicode_compatible
class Computer(object):
    """Specification of a function computing a value based on row values.

    Computer functions compute a value that depends on values of fields within a
    `PresentedRow` instance and possibly also on other properties of the row.
    This class wraps the function (any callable object) and keeps track of the
    fields (their identifiers) on which the result depends.  This allows Pytis
    to decide when it is necessary to recompute the value (by calling the
    function again).

    Computer functions are used in many places throughout Pytis specifications.
    They can compute, for example:

      - values of virtual fields,
      - dynamic editability and visibility of form fields,
      - dynamic filters and runtime arguments for codebook field enumerators,
      - integrity checks of the row.

    The computer function is invoked when fields it depends on change.  The
    Computer specification allows defining whether the computer function should
    wait for its input values to become valid or whether it should be executed
    on every change even if the field values are currently invalid according to
    the constraints defined by their data types.

    If some (or all) inputs are defined to be validated (using the validate and
    novalidate arguments), the computer function is not called until all
    validated fields become valid and the value defined by the fallback argument
    is used instead of the computed result.  This avoids the need to handle
    invalid values inside the computer function, because the function
    implementation may rely on the inputs being valid.

    Note: When using validated inputs, validation may cause infinite recursion
    because of circular dependencies.  Pytis automatically detects computers
    with such circular dependencies and forces the developer to avoid them by
    excluding certain fields from validation (adding them to novalidate) when
    necessary.

    """

    def __init__(self, function, depends=None, fallback=UNDEFINED, validate=False,
                 novalidate=(), descr=None):
        """Initialize the instance.

        Arguments:
          function: Callable object taking one argument, the `PresentedRow`
            instance, and returning the computed value.  The meaning of the
            returned value depends on the purpose for which the computer is
            used.
          depends: Sequence of field identifiers (strings) on which the function
            result depends.  It should contain all fields used in the
            computation.  The computed value will only be recomputed when the
            value of one of these fields changes.  An empty sequence means no
            recomputation (the value is computed only once during
            initialization).
          validate: Specifies which input fields from depends should be
            validated before running the computer function.  Passing False (the
            default) means no fields are validated.  Passing True means all
            fields are validated except those listed in novalidate. Passing a
            sequence means only the listed fields are validated.
          novalidate: Sequence of fields excluded from computer input
            validation.  Only relevant when validate is True.  In that case, all
            fields except those listed here are validated.
          fallback: Value used instead of the function result when at least one
            of the validated input fields contains an invalid value.  The
            computer function is not called in this case and the fallback value
            is returned instead.  If fallback is undefined, the previously
            computed value remains in effect until all input values become valid
            again.
          descr (Optional[str]): Description of the computation for the user
            as LCG structured text, see `descr()`.

        """
        assert callable(function), function
        assert isinstance(depends, (tuple, list)), depends
        assert isinstance(validate, (bool, tuple, list)), validate
        assert isinstance(novalidate, (tuple, list)), novalidate
        assert not novalidate or validate is not False, \
            "Passing 'novalidate' makes no sense when 'validate' is False."
        assert not novalidate or validate is True, \
            "Passing 'novalidate' is forbidden when 'validate' is a sequence."
        assert not isinstance(validate, (tuple, list)) or set(validate).issubset(depends), \
            (validate, depends)
        assert set(novalidate).issubset(depends), (novalidate, depends)
        if validate is False:
            validate = ()
        else:
            if validate is True:
                validate = depends
            validate = tuple(set(validate) - set(novalidate))
        if depends is None:
            raise ProgramError("Computer has no dependency specification!")
        self._function = function
        self._depends = tuple(depends)
        self._validate = validate
        self._fallback = fallback
        self._descr = descr

    def __call__(self, row):
        return self._function(row)

    def __str__(self):
        return '<%s %s depends=%r>' % (self.__class__.__name__, self._function.__name__,
                                       self._depends)

    def function(self):
        """Return the function passed to the constructor."""
        return self._function

    def depends(self):
        """Return the dependency field identifiers as a tuple."""
        return self._depends

    def validate(self):
        """Return the tuple of fields that should be validated."""
        return self._validate

    def fallback(self):
        """Return the fallback value passed to the constructor."""
        return self._fallback

    def descr(self):
        """Return the description of the computation for the user (or None).

        The description explains in the user's terms what the computer does
        for the field property it is used for (how the value is computed,
        when the field is editable, how the codebook values are restricted
        etc.).  It is displayed in the field help, see
        `pytis.presentation.descriptions.Descriptions.field()`.

        """
        return self._descr


def help(text, obj=None):
    """Define the user help of a function, condition, value or specification class.

    The help of functions and classes is normally taken from their
    docstring.  Use this decorator when the help must be translatable
    (docstrings are not translated) or when the docstring is reserved for
    developer documentation:

      @pp.help(_("The value is computed from the price and the quantity."))
      def _total(self, row, price, quantity):
          ...

    Conditions (`pytis.data.Operator` instances) have no docstring, so their
    help can only be defined by this function.  The condition may be passed
    as the second argument or to the returned decorator, so the following
    are equivalent:

      validity_condition=pp.help(_("Only active persons are offered."),
                                 pd.EQ('cancelled', pd.dval(None)))
      validity_condition=pp.help(_("Only active persons are offered."))(
          pd.EQ('cancelled', pd.dval(None)))

    Values (`pytis.data.Value` instances) used in conditions may be described
    too.  The rest of the condition is still described automatically, but the
    given text is used instead of the value.  Use it for values which depend
    on the user or on the current time:

      filter=pd.EQ('author', pp.help(_("the current user"), pd.sval(user)))

    The text becomes a part of the sentence ("the field Author has the value
    the current user"), so it is a short plain text starting with a lowercase
    letter and without the final period.

    The second argument also allows to describe a function in the place
    where it is used rather than where it is defined, such as a method shared
    by several fields:

      Field('price', style=pp.help(_("Negative prices are red."), self._style))

    Arguments:
      text (str): The help text as LCG structured text (plain text for values).
      obj: The function, condition, value or class to describe.  If None, the
        decorator is returned.

    Applies to the functions of the specification (such as computers, see
    `computer()`, the style functions or the functions computing the default
    value), conditions (such as the validity condition of a codebook field)
    and specification classes (see `Specification`).  Like the docstring,
    the help of a class is not inherited by derived classes.

    The decorator sets the help of a function or a class defined in place
    (the function itself is returned).  Conditions, values and functions
    passed as the second argument or bound methods are not modified, as they
    may be shared by other parts of the specification.  A copy of a condition
    or a value is returned and a function is wrapped by a function with the same name and
    arguments.

    """
    def decorator(obj, wrap=False):
        if isinstance(obj, (pytis.data.Operator, pytis.data.Value)):
            obj = copy.copy(obj)
        elif inspect.ismethod(obj) or wrap and inspect.isfunction(obj):
            function = obj

            @functools.wraps(function)
            def obj(*args, **kwargs):
                return function(*args, **kwargs)
            # Python 2 functools.wraps() doesn't set it.
            obj.__wrapped__ = function
        obj._pytis_help = text
        return obj
    if obj is None:
        return decorator
    return decorator(obj, wrap=True)


def function_help(function):
    """Return the user help of a function, a condition or a value or None.

    The help is defined by `help()` or by the docstring of a function.  Other
    callable objects (such as instances with '__call__') have none.  The
    docstrings of the functions of the data layer and utilities of Pytis (such
    as 'pytis.data.Value.value' passed as a default value) are developer
    documentation.

    """
    if isinstance(function, (pytis.data.Operator, pytis.data.Value)):
        return getattr(function, '_pytis_help', None)
    if not (inspect.isfunction(function) or inspect.ismethod(function)):
        return None
    result = getattr(function, '_pytis_help', None)
    module = getattr(function, '__module__', None) or ''
    if (result is None and function.__doc__ and
            not module.startswith(('pytis.data.', 'pytis.util.'))):
        result = inspect.cleandoc(function.__doc__)
    return result


def computer(function=None, validate=False, novalidate=(), fallback=UNDEFINED, descr=None):
    """Return a `Computer` instance for the given function.

    If necessary, wrap function so that row values are converted to named
    arguments.

    Computer functions take one argument, a `PresentedRow` instance, and return
    a result based on a computation that typically uses current row values
    and/or other row properties.  This wrapper makes it easy to define computer
    functions that work directly with field values by passing them as function
    arguments.

    If function is None or if it already is a `Computer` instance, it is
    returned unchanged.  Otherwise it must be a function of one positional
    argument and zero or more additional arguments (positional or keyword).  The
    first positional argument is the `PresentedRow` instance.  If the function
    defines additional arguments, it is wrapped so that row values of fields
    matching the argument names are passed as those arguments.

    The arguments validate, novalidate, and fallback correspond to the arguments
    of the `Computer` constructor and are passed through unchanged.  The
    argument descr also corresponds to the `Computer` argument, but when not
    given, the help of the function defined by `help()` or its docstring is
    used, so that the description of the computation is written next to the
    function.

    For example, `@computer def x(row, a, b):` or `x = computer(lambda r, a, b: a + b)`
    is equivalent to `def x(row):`.

    In the special case that validate is not False and function is None, the
    function returns a decorator which passes these arguments along, so you can
    also simply write decorators as `@computer(validate=True, fallback=None) def x(row, a, b):`,
    which is equivalent to `x = Computer(lambda r: row['a'].value() + row['b'].value(), fallback=None)`.

    Note: Pytis specifications accept `Computer` instances for many of its
    properties.  Some of them explicitly state in documentation, that they are
    automatically wrapped by `computer` (such as the field properties
    `computer`, `editable`, `visible`, `runtime_filter`, `runtime_arguments`
    and `check`).  In this case you may define the computer functions in the
    readable form and pass them directly to those properties.  They will be
    automatically wrapped by `computer` behind the scenes and converted to
    `Computer` instances if needed.  In other cases use `computer` explicitly
    or pass `Computer` instances directly.

    """
    if function is None and validate is not False:
        def result(function):
            return computer(function, validate=validate, novalidate=novalidate, fallback=fallback,
                            descr=descr)
    elif function is None or isinstance(function, Computer):
        result = function
    else:
        assert callable(function), function
        if descr is None:
            descr = function_help(function)
        depends = argument_names(function)[1:]
        if depends:
            original_function = function

            def function(row):
                kwargs = {name: row[name].value() for name in depends}
                return original_function(row, **kwargs)
            function.__name__ = original_function.__name__
        result = Computer(function, depends=depends, validate=validate,
                          novalidate=novalidate, fallback=fallback, descr=descr)
    return result


@help(_("The value can only be entered when the record is inserted."))
def once(row):
    """Computer function making a field editable only in a new record.

    Pass it as the `editable` argument of `Field` to allow entering the field
    value when the record is inserted but not changing it later.

    """
    return row.new()


class Editable(object):
    """Constants for field editability specification.

    The constants are kept only for backwards compatibility.  Pass a boolean
    value or a computer directly as the `editable` argument of `Field`.

    """
    ALWAYS = True
    """The field is always editable (same as True)."""
    ONCE = staticmethod(once)
    """The field is only editable when a new record is being created (same as `once`)."""
    NEVER = False
    """The field is never editable (same as False)."""


def procedure(function):
    """Decorator marking procedures intended to be invoked via `app.run_procedure`.

    Currently this is only informational, indicating that a function or method
    represents a "pytis procedure".

    In the future it may be used to impose restrictions (for example, allowing
    only marked procedures to be run via `app.run_procedure`) or to add other
    functionality.

    In general, it is recommended to avoid running code through
    `app.run_procedure` and instead import and call it directly.
    `app.run_procedure` remains mainly for backwards compatibility.

    """
    return function


class CbComputer(Computer):
    """Specialized computer that retrieves values from a codebook.

    This computer automatically provides a computation function that retrieves a
    value from a column of a codebook bound to another field of the same view.
    This is useful for fields that merely display supplementary information
    derived from a related codebook.

    Although the same effect could be achieved using a standard `Computer` with
    a custom computation function, the user interface would then have no
    knowledge of the relationship between the computed field and the codebook
    field.  As a result, it would not be able to provide additional useful
    features such as opening the codebook view from a context menu, displaying
    the codebook key when a cell is activated, automatically determining the
    data type of the virtual field, etc.

    """

    def __init__(self, field, column, default=None):
        """Initialize the instance.

        Arguments:
          field (str): Identifier of a field in the same specification that
            provides codebook values.  This field must have an enumerator of
            type `DataEnumerator` (i.e. it must be a codebook field).
          column (str): Identifier of a column within the enumerator's data
            object.  The computer returns the value of this column as its
            result.
          default: Default value returned when the codebook value is None.

        """
        assert isinstance(field, basestring)
        assert column is None or isinstance(column, basestring)
        self._field = field
        self._column = column
        self._default = default
        super(CbComputer, self).__init__(self._compute, depends=(field,))

    def _compute(self, row):
        cbvalue = row[self._field]
        if cbvalue.value() is not None:
            e = cbvalue.type().enumerator()
            assert e is not None, "CbComputer field '%s' has no enumerator." % self._field
            row = e.row(cbvalue.value(), transaction=row.transaction(),
                        condition=row.runtime_filter(self._field),
                        arguments=row.runtime_arguments(self._field))
            if row:
                value = row[self._column].value()
                if value is None:
                    return self._default
                return value
        return self._default

    def field(self):
        """Return the id of the field whose enumerator is used."""
        return self._field

    def column(self):
        """Return the id of the enumerator data column providing the value."""
        return self._column


class CodebookSpec(object):
    """Specification of codebook-related properties of a view.

    A view specification may define how the view behaves when used as a codebook
    (see the `codebook` argument of the `Field` specification).

    A `CodebookSpec` instance may be defined as the `cb` attribute of a
    `Specification`.

    """

    def __init__(self, columns=None, sorting=None, display=None, prefer_display=False,
                 display_size=20, enable_autocompletion=True, begin_search=None):
        """Initialize the instance.

        Arguments:
          columns: Deprecated.  Use a derived specification instead.
          sorting: Deprecated.  Use a derived specification instead.
          display: Defines how the user-visible value of a codebook item is
            obtained.  None (the default) means the internal codebook value is
            used directly.  A string refers to a column in the codebook data
            object whose value will be displayed.  A callable may also be used;
            it receives the internal codebook value and must return a string.
            If the callable defines a single argument named `row`, it will
            receive the full data row instead of just the code value.
          prefer_display (bool): If True, the user interface will prefer
            displaying the user-visible value over the internal code wherever
            possible.
          display_size (int): Width of the codebook display field in characters.
            It is possible to override this value by the argument of the same
            name within the field specification (for particular field).
          enable_autocompletion (bool): Enable or disable autocompletion for
            fields referring to this codebook.  This may be practical for
            example for slow codebooks where autocompletion queries would slow
            down user interaction within the codebook field.
          begin_search (str): Identifier of a column where incremental search
            should automatically start when a codebook form is opened (GUI
            only).

        The user visible value of the codebook is used in several situations.
        The codebook field (`SelectionType.CODEBOOK`) will show it in a display
        next to the form control for entering the codebook value.  Other fields
        (such as `CHOICE` or `RADIO`) will directly show the user value (if
        display was defined) and the internal value is not visible. Another
        usage is in browse forms (tables), where the value of the display is
        shown in the application status line (GUI) or in a tooltip (web).  If
        prefer_display is true, however, the display value will be used in
        browse forms directly.

        """
        assert columns is None or is_sequence(columns)
        assert sorting is None or is_sequence(sorting)
        assert (display is None or
                isinstance(display, basestring) or
                (callable(display) and len(argument_names(display)) == 1))
        assert isinstance(prefer_display, bool)
        assert display_size is None or isinstance(display_size, int)
        assert begin_search is None or isinstance(begin_search, basestring)
        assert isinstance(enable_autocompletion, bool)
        self._columns = columns
        self._sorting = sorting
        self._display = display
        self._prefer_display = prefer_display
        self._display_size = display_size
        self._begin_search = begin_search
        self._enable_autocompletion = enable_autocompletion

    def columns(self):
        return self._columns

    def sorting(self):
        return self._sorting

    def display(self):
        """Return the display specification."""
        return self._display

    def prefer_display(self):
        """Return True if the display value should be preferred."""
        return self._prefer_display

    def display_size(self):
        """Return the display size in characters."""
        return self._display_size

    def begin_search(self):
        """Return the column identifier for incremental search."""
        return self._begin_search

    def enable_autocompletion(self):
        return self._enable_autocompletion


class FormType(object):
    """Specification of an abstract form type based on its opening purpose.

    These constants define how a view should be opened. Thanks to this
    abstraction, specifications are independent of concrete user interface
    classes. Only the purpose of opening the form is defined, and the user
    interface decides which concrete form implementation is most suitable.

    """

    BROWSE = 'BROWSE'
    """Open a tabular browse view."""

    VIEW = 'VIEW'
    """Open a non-editable single-record view."""

    BROWSABLE_VIEW = 'BROWSABLE_VIEW'
    """Open a non-editable single-record view with record navigation."""

    EDIT = 'EDIT'
    """Open an editable form for an existing record."""

    INSERT = 'INSERT'
    """Open an editable form for inserting a new record."""


@python_2_unicode_compatible
class Link(object):
    """Specification of a link from a field to a different view.

    Used as the value of the `link` argument in the `Field` constructor.

    """

    def __init__(self,
                 name,  # type: str
                 column,  # type: str
                 type=FormType.BROWSE,  # type: str
                 binding=None,  # type: Optional[str]
                 label=None,  # type: Optional[str]
                 enabled=True,  # type: Union[bool, Callable[..., bool]]
                 filter=None,  # type: Optional[Callable[..., Any]]
                 arguments=None,  # type: Optional[Callable[..., Dict[str, Any]]]
                 descr=None,  # type: Optional[str]
                 ):
        """Initialize the instance.

        Arguments:
          name (str): Name of the referenced specification.
          column (str): Column identifier in the referenced specification. This
            column is used to locate the record corresponding to the current
            value of the referring field.
          type: Type of the form used to display the referenced view or record,
            as one of the `FormType` constants.  This argument may also be used
            as positional.
          binding (str): Identifier of a `Binding` specification determining the
            side view shown together with the referenced record.
          label (str): Link label shown in the menu.  If omitted, the link is
            named automatically and grouped among automatically generated links.
            If specified, the link is shown separately before automatic links.
          enabled: Boolean or function taking a `PresentedRow` instance and
            returning True if the link is active for the given record.
          filter: Function taking a `PresentedRow` instance and returning a
            filtering condition (`pytis.data.Operator` instance) for the newly
            opened form.  Only relevant for `FormType.BROWSE`.
          arguments: Function taking a `PresentedRow` instance and returning a
            dictionary of table function arguments.  Only relevant for
            `FormType.BROWSE` when the target specification is based on a table
            function.
          descr (str): Description of the relation of the referenced record
            for the user (LCG structured text).  The field help says
            automatically which view is opened and by which field the record
            is found, so the description explains why the record is related.

        """
        assert isinstance(name, basestring)
        assert isinstance(column, basestring)
        assert binding is None or isinstance(binding, basestring)
        assert type in public_attributes(FormType)
        assert label is None or isinstance(label, basestring)
        assert callable(enabled) or isinstance(enabled, bool)
        assert filter is None or callable(filter), filter
        assert filter is None or type == FormType.BROWSE, (filter, type)
        assert arguments is None or callable(arguments), arguments
        assert arguments is None or type == FormType.BROWSE, (arguments, type)
        self._name = name
        self._column = column
        self._binding = binding
        self._type = type
        self._label = label
        self._enabled = enabled
        self._filter = filter
        self._arguments = arguments
        self._descr = descr

    def __str__(self):
        return '<Link %s %s>' % (self._name, self._column,)

    def name(self):
        return self._name

    def column(self):
        return self._column

    def type(self):
        return self._type

    def binding(self):
        return self._binding

    def label(self):
        return self._label

    def enabled(self):
        return self._enabled

    def filter(self):
        return self._filter

    def arguments(self):
        return self._arguments

    def descr(self):
        return self._descr


class ListLayout(object):
    """Specification of list layout.

    Currently implemented only in web forms.

    This layout defines an alternative presentation of record lists. Records are
    not displayed as a table but as sections, where each record has its own
    heading, meta information, and content.

    """

    def __init__(self, title, meta=(), layout=None, content=(), image=None, anchor=None,
                 meta_labels=False, columns=1, allow_index=False, popup_actions=False):
        """Initialize the instance.

        Arguments:
          title: Identifier of a field used as the title for each list item. An
            `lcg.TranslatableText` instance may also be used as an interpolation
            template (with python string formatting syntax replacing variables
            by formatted row values).
          meta: Sequence of field identifiers shown as meta information below
            the item title.  A single item may be passed as a string directly.
          layout: `GroupSpec` instance describing the layout of fields within
            each item section.  If used (not None), the fields will be displayed
            for each record in a manner similar to a show form. Similarly as for
            the `layout` argument in `ViewSpec`, it is also possible to pass a
            sequence of fields (or `GroupSpec` instances) which will be turned
            into a vertical group automatically.
          content: Content provider: a field identifier or a function.  A
            function receives a `PresentedRow` instance and returns
            `lcg.Content` or None.  If a field identifier is used, the field
            value must be a string formatted as LCG structured text. The field
            text is parsed to produce the content.  A sequence of functions or
            field identifiers may also be used to provide more pieces of content
            concatenated together on the output.
          image: Identifier of a field providing an image to be displayed along
            with each record.
          anchor: Anchor field identifier.
          meta_labels: Boolean or sequence specifying whether meta fields should
            be labeled.  A sequence specifies identifiers of labeled fields.
          columns (int): Number of columns.
          allow_index (bool): Whether to show an index of all records at the
            top.
          popup_actions (bool): Whether row actions should be displayed as a
            popup menu attached to the record title (rather than action buttons
            below the item content).

        """
        if isinstance(layout, (list, tuple)):
            layout = GroupSpec(layout, orientation=Orientation.VERTICAL)
        else:
            assert layout is None or isinstance(layout, GroupSpec)
        if isinstance(meta_labels, bool):
            meta_labels = meta_labels and xtuple(meta) or ()
        else:
            assert isinstance(meta_labels, (bool, tuple, list))
        assert isinstance(columns, int)
        assert isinstance(allow_index, bool)
        self._title = title
        self._meta = xtuple(meta)
        self._content = xtuple(content)
        self._layout = layout
        self._image = image
        self._anchor = anchor
        self._meta_labels = meta_labels
        self._columns = columns
        self._allow_index = allow_index
        self._popup_actions = popup_actions

    def title(self):
        return self._title

    def meta(self):
        return self._meta

    def content(self):
        return self._content

    def layout(self):
        return self._layout

    def image(self):
        return self._image

    def anchor(self):
        return self._anchor

    def meta_labels(self):
        return self._meta_labels

    def columns(self):
        return self._columns

    def allow_index(self):
        return self._allow_index

    def popup_actions(self):
        return self._popup_actions


class Enumeration(object):
    """Specification of a code-based enumeration.

    This class defines an enumeration based directly on code, as opposed to
    database-based enumerations typically implemented using codebooks with their
    own specifications.

    You can define an enumeration directly within `Field` specification by
    defining `enumerator`, `display`, `selection_type`, `prefer_display` and
    `default` attributes.  The same combination of those attributes, however,
    typically tends to repeat several times within one application. This is why
    you may group them into this class and refer to the same class several
    times.  When a class derived from `Enumeration` is passed to the
    `enumerator` attribute of a `Field` specification, all the above named
    attributes (when not redefined explicitly for given field) will default to
    values defined by this enumeration.

    Enumerations can define translatable labels and are useful when application
    logic depends on knowing the enumeration values.

    """

    enumeration = ()
    """Sequence of (value, label) pairs defining internal values and displayed labels.

    The inner values must correspond to the python value of the data type of the
    `Field` specification where the enumeration is used (typically python
    strings or ints).  The resulting enumerator will be a
    `pytis.data.FixedEnumerator` with these values.

    Labels are user interface strings representing the corresponding inner
    value.  The default `display` of a `Field` using this enumeration will
    return these labels.

    """

    default = None
    """Overrides the `Field` `default` attribute.

    Must be one of the enumeration's inner values.

    """

    selection_type = SelectionType.CHOICE
    """Overrides the Field 'selection_type' attribute."""

    orientation = Orientation.VERTICAL
    """Overrides the Field 'orientation' attribute."""

    null_display = None
    """Overrides the Field 'null_display' attribute."""

    prefer_display = True
    """Overrides the Field 'prefer_display' attribute.

    Note, that the default value is True here, while the default value of the
    Field attribute is False, so when Enumeration is used, the default is to
    always show labels instead of enumeration inner values.

    """

    @classmethod
    def label(cls, value):
        """Return the label corresponding to the given enumeration value."""
        return dict(cls.enumeration).get(value)


@python_2_unicode_compatible
class Field(object):
    """Specification of a generic form field representing a data value.

    This specification is used in all situations where fields are used to
    display and/or edit values, such as screen forms, tables, print reports,
    etc.

    Only a certain subset of the information defined here is relevant for each
    situation.  The exact interpretation of this specification depends on the
    classes implementing the user interface, and the details also depend on the
    kind of user interface (GUI forms, web forms, printed reports).  Not all
    features may be supported by all user interface implementations.

    """

    def __init__(self, id=None, label=None, column_label=None, inherit=None, **kwargs):
        """Initialize the instance.

        Arguments:
          id (str): Field identifier.  This identifier is used to refer to the
            field within all pytis operations.  It is also used as the name of
            the related column in the underlying data object by default, but
            this may be overridden by the `dbcolumn` argument. This argument is
            typically passed positionally.
          label (str): User-visible field label.  This argument is also
            typically passed positionally.
          column_label (str): Optional field label used in column views.  By
            default it is the same as label, but it may be overridden by passing
            a string or unicode value.  This argument (unlike most others) may
            also be passed positionally.
          inherit: Deprecated; use the `clone` method to implement field
            inheritance.
          descr (str): Brief field description, typically one sentence, suitable
            for use as tooltip text.
          virtual (bool): Flag indicating that the field is not bound to the
            underlying data object.  The value of a virtual field is most often
            computed on the fly using a `Computer` (see the `computer`
            argument).  Since the data type of a virtual field cannot be
            obtained from the data object, the default type of virtual fields is
            `pytis.data.String`.  Use the `type` argument to override it.
          dbcolumn (str): Name of the related column in the underlying data
            object.  By default this is the same as the field identifier. Using
            a different column name is discouraged unless there is a strong
            reason.
          type: Explicit data type as a `pytis.data.Type` class or instance. A
            value of None means that the default type determined from the
            underlying data object is used (or `pytis.data.String` for virtual
            fields not present in the data object).  If a class is passed, an
            instance of that class is created automatically and the system
            supplies all arguments it can determine.  If an instance is passed,
            it is used as-is, even if the system would normally construct it
            with different arguments.  In all cases, the specified type must be
            compatible with the type determined by the underlying data object.
            If None or a class is specified, individual constructor arguments
            may be passed as additional keyword arguments to `Field` and they
            take precedence over values determined by the system.  The
            `codebook` and `enumerator` arguments determine the enumerator of
            the constructed type.
          width (int): Field width in characters.  If not specified, the default
            width is determined automatically.  Some field types may interpret
            this differently (e.g. as number of columns).
          height (int): Field height in characters.  Some field types may
            interpret this differently (e.g. as number of rows).
          column_width (int): Table column width in characters.  Defaults to
            width if not specified.
          disable_column (bool): If True, the field cannot be displayed as a
            table column.  Such fields do not appear in column selection and
            their presence in default columns (`ViewSpec.columns`) is reported
            as an error.
          fixed (bool): If True, automatic scaling of column width when the
            table size changes is disabled.  By default, column widths are
            adjusted so that available space is evenly distributed.  Fixed
            columns keep their previous widths.
          editable: Boolean value or a computer function (automatically
            wrapped by `computer`) computing editability dynamically based on
            other field values.  The computer must return True if the field is
            editable.  For example, `once` makes the field editable only when a
            new record is inserted.  The constants `Editable` are accepted for
            backwards compatibility.  The default is True.
          visible: Boolean or a computer function (automatically wrapped by
            `computer`) computing visibility dynamically.  Returning False
            excludes the field from all forms (tables and layouts).  For table
            columns, visibility is not computed per row; the computer is called
            once with an empty initialized `PresentedRow` instance.  Currently
            implemented only in web forms.
          compact (bool): If True, the field label is displayed above the field
            instead of on the left, allowing the field to span the full width of
            its group.
          nocopy (bool): If True, the field value is omitted when copying a
            record (creating a new record as a copy of an existing one). Key
            columns and computed fields depending on key columns are omitted
            automatically.
          default: Default value or a function computing the default value. Used
            when initializing a new record.  If `computer` is defined, it takes
            precedence over the default.  A callable is invoked with no
            arguments and its return value is used.  The value must be
            compatible with the field’s data type.  If not defined, the default
            is determined by the data type (usually None).  The field help
            names a constant default value of an editable field and describes
            a function by its help (see `help()`).
          computer: A computer function (automatically wrapped by `computer`)
            computing the field value from other fields of the same record.
            The computation is only performed when necessary (if the value is
            not available from the data source or if one of this field’s
            dependencies changes). Dependencies between computed fields may be
            transitive, but the dependency graph must be acyclic.
          null_display (str): Display value used for the unselected state of an
            enumeration field.  Enumerations don’t define null values, but if
            the field is nullable, it will contain an item representing the null
            value.  This will be its label.
          inline_display (str): Name of the codebook display column available in
            the current table.  If `prefer_display` is true, this prevents
            nested database queries by using already joined data instead of
            querying the codebook table for each row.  The application developer
            must ensure that this column is present in the underlying database
            view (typically via a join with the codebook table).  The
            inline_display column does not need to be explicitly defined in
            `fields`; it is appended automatically if not present.
          inline_referer (str): Name of the codebook referer column available in
            the current table.  When the referer is different from the value
            column, this avoids nested database queries by using already joined
            data instead of querying the codebook table.  The application
            developer must ensure that this column is present in the underlying
            database view (typically via a join with the codebook table).
          formatter: Function used to format the field value for presentation.
            The function receives the field’s internal value and must return a
            basestring.  It replaces the field type’s export method and is
            applied by `PresentedRow.format`, i.e. for all read-only
            presentations of the field in the user interface.  Editable fields
            always work with the internally exported (unformatted) value.
          line_separator (str): String used to join multiline values into a
            single line for presentation.  `PresentedRow.format` concatenates
            lines using this separator.  If `formatter` is defined, the
            separator is applied to its result when needed.
          codebook (str): Name of the specification acting as a codebook for
            this field.  It is used as the default value of `enumerator` (if not
            set explicitly) and determines the specification used for codebook
            form invocation when `selection_type` is `SelectionType.CODEBOOK`.
            Setting `codebook` causes `selection_type` to default to
            `SelectionType.CODEBOOK`; conversely, `SelectionType.CODEBOOK`
            requires `codebook` to be defined.
          enumerator: Determines the field’s data enumerator.  It may be an
            instance of `pytis.data.Enumerator`, a specification name (converted
            to `pytis.data.DataEnumerator`), a `pytis.data.DataFactory`
            instance, a list or tuple (converted to
            `pytis.data.FixedEnumerator`), or a class derived from
            `Enumeration`.  When an `Enumeration` class is used, it is converted
            to `FixedEnumerator` and may also influence other field attributes
            (such as `display`, `prefer_display`, etc.) as described in the
            class documentation.  If None, the enumerator defaults to the value
            of `codebook`.
          value_column (str): The column of the codebook (data enumerator)
            holding the value of the field (the key column by default).
          validity_column (str): The boolean column of the codebook (data
            enumerator) determining the records offered for selection.
          validity_condition (pytis.data.Operator): The condition determining
            the records of the codebook (data enumerator) offered for
            selection.  Its description for the user may be defined by
            `help()`, otherwise the field help describes simple conditions
            automatically.
          display: Overrides the corresponding `CodebookSpec` option for this
            field.  If not defined, the value from the related codebook is used.
          prefer_display (bool): Overrides the corresponding `CodebookSpec`
            option for this field.  If not defined, the value from the related
            codebook is used.
          display_size (int): Overrides the corresponding `CodebookSpec` option
            for this field.  If not defined, the value from the related codebook
            is used.
          allow_codebook_insert (bool): If True, enables a button for inserting
            new records into the codebook.  The button is displayed next to the
            codebook field.
          codebook_insert_spec (str): Name of the specification to use for
            codebook insertion when `allow_codebook_insert` is True.  If None,
            the value defined by `codebook` is used.
          codebook_insert_prefill: Function returning a dictionary of values to
            prefill a new codebook record when it is created from the context of
            this field.  The function receives a `PresentedRow` instance
            representing the current record. Only relevant when
            `allow_codebook_insert` is True.
          codebook_update_prefill: Function returning a dictionary of values to
            set when a codebook record is edited from an active value of a
            `pytis.form.ListField`.  The function receives a `PresentedRow`
            instance representing the current record.  If the codebook
            specification defines `on_edit_record`, the result is passed to it
            as the `set_values` keyword argument; otherwise, the values are
            directly prefilled in the edit form.
          runtime_filter: Provider of a runtime enumeration filter as a
            computer function (automatically wrapped by `computer`).  The
            computer computes a filtering condition based on the current row
            data.  The condition is used to filter enumerator values for
            codebook fields and available completions when autocompletion is
            enabled.  It is typically used to restrict available codebook
            values based on other field values in the form.  The function must
            return a `pytis.data.Operator` when the enumerator is a
            `pytis.data.DataEnumerator`, or a predicate function otherwise.  In
            both cases, None may be returned to indicate that no filtering
            should be applied.
          runtime_arguments: Provider of arguments for a codebook table
            function as a computer function (automatically wrapped by
            `computer`).  Similar to `runtime_filter`, but the computer returns
            a dictionary of table function arguments.  This may be used only
            when the field is a codebook field and the codebook is implemented
            as a row-returning function; otherwise it must be None.
          completer: Enumerator used for automatic completion.  If the field has
            an enumerator (defined by `enumerator` or `codebook`), it is used
            automatically unless disabled by the related `CodebookSpec`. This
            option allows a completer to be specified even for fields without an
            enumerator, where validation constraints are not desirable.  The
            value may be an enumerator instance, a specification name, or a list
            or tuple converted to `FixedEnumerator`.
          autofill (str): Hint for automatic filling of the field value by the
            user agent, such as the web browser or a password manager.  The
            value is a string or a function of one argument (a `PresentedRow`
            instance) returning a string or None.  The string is one of the
            autofill field names defined by WHATWG
            (https://html.spec.whatwg.org/multipage/form-control-infrastructure.html#autofill),
            the most useful being:

            - 'username': The login name of the current user.  Mark the login
              name field this way also in password change forms (even when the
              field is not editable) so that password managers know which
              account the password belongs to.
            - 'current-password': The current password of the user, such as in
              a login form or when verifying the old password.
            - 'new-password': A new password, such as in registration or
              password change forms.  The user agent may offer generating a
              strong password.
            - 'email', 'tel', 'url': The e-mail address, telephone number or
              URI of the current user.
            - 'name', 'given-name', 'family-name', 'nickname': The full name or
              its parts of the current user.
            - 'street-address', 'postal-code', 'country-name': Parts of the
              postal address of the current user.
            - 'off': Disable autofill.  Useful for fields which have the
              meaning of the above values, but don't concern the current user,
              such as the e-mail address of another user edited by an
              administrator.

            Note that the values denote personal data of the current user, so
            use them only in forms where the user enters their own data (a
            function may return 'off' in other cases).  If None, the default is 'new-password' for password fields with
            verification (see `pytis.data.Password.verify()`),
            'current-password' for other password fields and no hint for other
            fields.  Currently implemented only for single line text fields in
            web forms.
          selection_type: One of the `SelectionType` constants defining the user
            interface control used to present the enumeration.  Only relevant
            for fields with an enumerator (defined by `codebook` or
            `enumerator`).  If `codebook` is not None, this defaults to
            `SelectionType.CODEBOOK`.  If set to `SelectionType.CODEBOOK`,
            `codebook` must be defined.
          orientation: Field orientation as one of the `Orientation` class
            constants.  Relevant only for certain field types, such as radio
            buttons, which may be arranged vertically or horizontally.
          post_process: Function applied to the text value while the user is
            typing.  It receives the current string value and returns the value
            to be stored.  The function is called on every change of a text
            field.  Typical uses include automatic case conversion or other
            input normalization.  The value may also be one of the constants of
            the `PostProcess` class, representing commonly used functions.  The
            field help describes the constants and functions with help (see
            `help()`).
          filter: One of the `TextFilter` class constants used to filter user
            input.
          filter_list: Sequence of included or excluded characters for filter,
            used with `TextFilter.INCLUDE_LIST` or `TextFilter.EXCLUDE_LIST`.
          style: Visual field appearance as a `Style` instance, a function of
            one argument (a `PresentedRow` instance) returning a `Style`
            dynamically or a sequence of `StyleRule` instances (the style of
            the first rule matching the row is used).  If not None, it
            overrides the row-level style defined by `ViewSpec.row_style`.
            Useful for conditional highlighting of cells (e.g. negative
            numbers in red).  The rules are preferred to a function, as the
            help lists them with their descriptions, while a function is only
            described by its docstring or `help()`.
          link: Specification of one or more links to other forms related to the
            current field value.  The value is a `Link` instance or a sequence
            of them.  Links are presented as menu items in the GUI context menu;
            web forms currently support only one link per field and present it
            as a hyperlink on the field value.  The links open the related form
            and locate the record corresponding to the field value.
          filename: Provides the filename for downloading or saving the field
            value.  The value may be a function of one argument (a
            `PresentedRow` instance representing the current row) or the name of
            another field containing the filename.  Relevant primarily for
            binary fields, but may also be used for string fields to force the
            user interface to offer download/save controls.
          inline (bool): If True, forces downloadable fields (binary or with
            `filename`) to be displayed inline.  Otherwise they are downloaded
            and saved.
          filename_extensions: Sequence of allowed filename extensions used to
            filter the file selection dialog when choosing a file as a field
            value.  Relevant for binary fields, but may also be used for string
            fields with `filename` set.
          text_format: One of the `TextFormat` constants defining the format of
            the field text.  Relevant only for textual fields of type
            `pytis.data.String`.  The default `TextFormat.PLAIN` denotes
            ordinary text.  `TextFormat.LCG` indicates specially formatted text
            processed by LCG before display, and the user interface may provide
            extended editing controls.  Other formats are currently unsupported.
          attachment_storage: Instance of an `AttachmentStorage` subclass, None,
            or a function of one argument (a `PresentedRow` instance) returning
            one of those. Attachments are used with rich text fields to
            represent external resources such as images or media files.
            Currently supported by wx forms for fields with
            `text_format=’TextFormat.LCG’`.
          printable (bool): If True, the user interface allows the field value
            to be printed as a separate document.  Most useful for fields
            containing structured text that can be directly exported to PDF.
          slider (bool): If True, adds a slider control to a numeric field. The
            slider allows setting the value interactively instead of typing it.
            Use the `minimum` and `maximum` type constructor arguments to define
            the slider range.  If unset, the default range is 0..100.
          crypto_name (str): If not None, the field values are stored encrypted
            in the database and the argument specifies the name of the
            protection area.  Multiple protection areas with different passwords
            may be defined in the application.  Not all data types support
            encryption; setting this option for unsupported types is an error.
          check: `Computer` instance (or a function automatically converted to
            one) used to verify the integrity of the whole record.  Unlike
            validation, which checks only a single value, this function verifies
            mutual consistency of all form values and is called only after
            successful validation.  It must return None on success or an error
            message string on failure.
          encrypt_empty (bool): If True (default), None and empty values are
            also encrypted.  If False, empty values are stored as NULL in the
            database.  Encrypting empty values hides the presence of secret
            data, but setting this to False may be useful when allowing
            unauthorized users to insert records with empty protected fields.
          nested_rows (NestedRows): Makes the field value a sequence of nested
            rows of another view edited within this record (see `NestedRows`).
            Such field is always virtual and its type is determined
            automatically.  The `minlen` and `maxlen` type arguments may be used
            to limit the number of nested rows (`minlen=1` requires at least
            one row).
          **kwargs: Remaining keyword arguments are passed to the field data
            type constructor, overriding automatically determined values. It is
            preferred to overriding the type completely by passing a
            `pytis.data.Type` instance as the `type` argument.

        """
        for key, value in (('id', id), ('label', label), ('column_label', column_label)):
            if value is not None:
                kwargs[key] = value
        if inherit:
            assert isinstance(inherit, Field), inherit
            kwargs = dict(inherit._kwargs, **kwargs)
        self._kwargs = kwargs
        self._init(**kwargs)

    def _init(self, id, label=None, column_label=None, descr=None, virtual=False,
              dbcolumn=None, type=None, width=None, column_width=None,
              disable_column=False, fixed=False, height=None,
              editable=True, visible=True, compact=False, nocopy=False,
              default=None, computer=None, formatter=None, line_separator=';',
              codebook=None, display=None, prefer_display=None, display_size=None,
              null_display=None, inline_display=None, inline_referer=None,
              allow_codebook_insert=False, codebook_insert_spec=None,
              codebook_insert_prefill=None, codebook_update_prefill=None,
              runtime_filter=None, runtime_arguments=None, selection_type=None, completer=None,
              autofill=None, orientation=None, post_process=None, filter=None, filter_list=None,
              style=None, link=(), filename=None, inline=False, filename_extensions=(),
              text_format=TextFormat.PLAIN, attachment_storage=None, printable=False,
              slider=False, enumerator=None, value_column=None, validity_column=None,
              validity_condition=None, check=None, crypto_name=None, encrypt_empty=True,
              nested_rows=None, **kwargs):
        def err(msg, *args):
            """Return assertion error message."""
            return "Field '%s': " % id + msg % args

        def log_(msg, *args):
            filename, line = inspect.stack()[3][1:3]
            log(OPERATIONAL, "%s, line %s: %s" % (filename, line, msg % args))

        make_computer = globals()['computer']
        if callable(editable) and not isinstance(editable, Computer):
            editable = make_computer(editable)
        if callable(visible) and not isinstance(visible, Computer):
            visible = make_computer(visible)
        computer = make_computer(computer)
        runtime_filter = make_computer(runtime_filter)
        runtime_arguments = make_computer(runtime_arguments)
        assert isinstance(id, basestring)
        assert dbcolumn is None or isinstance(dbcolumn, basestring), dbcolumn
        assert label is None or isinstance(label, basestring), label
        assert column_label is None or isinstance(column_label, basestring), column_label
        assert descr is None or isinstance(descr, basestring), descr
        assert type is None or isinstance(type, pytis.data.Type) \
            or issubclass(type, pytis.data.Type), type
        assert isinstance(virtual, bool), virtual
        assert isinstance(disable_column, bool), disable_column
        assert isinstance(fixed, bool), fixed
        assert editable is None or isinstance(editable, (bool, Computer)), editable
        assert isinstance(compact, bool), compact
        assert isinstance(nocopy, bool), nocopy
        assert computer is None or isinstance(computer, Computer), computer
        assert formatter is None or callable(formatter), formatter
        assert line_separator is None or isinstance(line_separator, basestring), line_separator
        assert codebook is None or isinstance(codebook, basestring), codebook
        assert display is None or isinstance(display, basestring) or callable(display), display
        assert (completer is None or
                isinstance(completer, (basestring, tuple, pytis.data.Enumerator))), completer
        assert autofill is None or isinstance(autofill, basestring) or callable(autofill), \
            autofill
        assert prefer_display is None or isinstance(prefer_display, bool), prefer_display
        assert display_size is None or isinstance(display_size, int), display_size
        assert null_display is None or isinstance(null_display, basestring), null_display
        assert inline_display is None or isinstance(inline_display, basestring), inline_display
        assert inline_referer is None or isinstance(inline_referer, basestring), inline_referer
        assert isinstance(allow_codebook_insert, bool), allow_codebook_insert
        assert codebook_insert_spec is None or isinstance(codebook_insert_spec, basestring), \
            codebook_insert_spec
        assert codebook_insert_prefill is None or callable(codebook_insert_prefill), \
            codebook_insert_prefill
        assert codebook_update_prefill is None or callable(codebook_update_prefill), \
            codebook_update_prefill
        assert width is None or isinstance(width, int)
        assert runtime_filter is None or isinstance(runtime_filter, Computer), runtime_filter
        assert runtime_arguments is None or isinstance(runtime_arguments, Computer), \
            runtime_arguments
        assert (selection_type is None or
                selection_type in public_attributes(SelectionType)), selection_type
        assert orientation is None or orientation in public_attributes(Orientation), orientation
        assert post_process is None or callable(post_process) \
            or post_process in public_attributes(PostProcess), post_process
        assert filter is None or filter in public_attributes(TextFilter), filter
        assert (filter not in ('INCLUDE_LIST', 'EXCLUDE_LIST') or
                is_sequence(filter_list)), filter_list
        assert (style is None or isinstance(style, Style) or callable(style) or
                isinstance(style, (tuple, list)) and
                all(isinstance(r, StyleRule) for r in style)), \
            err("Invalid 'style' specification: %s", style)
        assert filename is None or isinstance(filename, basestring) or callable(filename), filename
        assert isinstance(inline, bool), inline
        assert isinstance(filename_extensions, (list, tuple)), filename_extensions
        assert text_format in public_attr_values(TextFormat), text_format
        assert attachment_storage is None or isinstance(attachment_storage, AttachmentStorage) or \
            callable(attachment_storage), attachment_storage
        assert isinstance(printable, bool), printable
        assert crypto_name is None or isinstance(crypto_name, basestring), crypto_name
        assert encrypt_empty is None or isinstance(encrypt_empty, bool), encrypt_empty
        assert nested_rows is None or isinstance(nested_rows, NestedRows), nested_rows
        if nested_rows is not None:
            assert type is None, err("'type' can't be used together with 'nested_rows'.")
            assert 'not_null' not in kwargs, err("Use 'minlen' with 'nested_rows'.")
            virtual = True
        if enumerator is None:
            enumerator = codebook
        elif isinstance(enumerator, (list, tuple)):
            enumerator = pytis.data.FixedEnumerator(enumerator)
        elif isinstance(enumerator, __builtins__['type']) and issubclass(enumerator, Enumeration):
            e = enumerator
            values = [v for v, l in e.enumeration]
            enumerator = pytis.data.FixedEnumerator(values)
            assert e.selection_type in public_attributes(SelectionType), e.selection_type
            if selection_type is None:
                selection_type = e.selection_type
            if orientation is None:
                orientation = e.orientation
            if default is None and e.default is not None:
                assert e.default in values, (e.default, e.enumeration,)
                default = e.default
            if display is None:
                display = e.label
            if prefer_display is None:
                assert isinstance(e.prefer_display, bool)
                prefer_display = e.prefer_display
            if null_display is None:
                null_display = e.null_display
        else:
            assert isinstance(enumerator, (basestring, pytis.data.DataFactory,
                                           pytis.data.Enumerator)), enumerator
        enumerator_kwargs = dict([(k, v) for k, v
                                  in dict(value_column=value_column,
                                          validity_column=validity_column,
                                          validity_condition=validity_condition).items()
                                  if v is not None])
        # assert not enumerator_kwargs or not isinstance(enumerator, pytis.data.Enumerator), \
        #     err("'enumerator' defined as Enumerator instance and '%s' passed.",
        #         enumerator_kwargs.keys()[0])
        links = xtuple(link)
        if __debug__:
            # Temporary: The following test replaces the commented out assertion above.  The
            # assertion would break older applications, so we just log for now.
            if enumerator_kwargs and isinstance(enumerator, pytis.data.Enumerator):
                log_("'enumerator' defined as instance and '%s' passed.",
                     list(enumerator_kwargs.keys())[0])
            for lnk in links:
                assert isinstance(lnk, Link), err("Invalid object in links: %r", lnk)
            for k in kwargs.keys():
                assert k in ('not_null', 'unique', 'constraints', 'minlen', 'maxlen',
                             'minimum', 'maximum', 'encrypted', 'precision', 'format',
                             'mindate', 'maxdate', 'utc', 'inner_type', 'minsize',
                             'maxsize', 'formats', 'strength', 'md5', 'verify', 'text',), \
                    err("Invalid argument: %r", k)
            # Temporary: We won't even log the old way of passing type
            # arguments in the first step.  We will uncomment it when we decide
            # to start modifying the applications.
            # if kwargs:
            #     log_("Passing data type arguments to Field is deprecated: %r",
            #           tuple(kwargs.keys()))
        self._id = id
        self._dbcolumn = dbcolumn or id
        if label is None:
            label = id  # TODO: Allow unlabeled fields?
        self._label = label
        if column_label is None:
            column_label = label
        self._column_label = column_label
        self._virtual = virtual
        self._type = type
        self._type_kwargs = kwargs
        self._enumerator = enumerator
        self._enumerator_kwargs = enumerator_kwargs
        self._descr = descr
        self._width = width
        if column_width is None and width != 0:
            column_width = width
        self._column_width = column_width
        self._fixed = fixed
        self._disable_column = disable_column
        self._compact = compact
        self._nocopy = nocopy
        self._default = default
        self._computer = computer
        self._height = height
        if editable is None:
            # None is for backwards compatibility - some specifications still use it...
            editable = True
        elif isinstance(editable, Computer):
            e_func = editable.function()
            if len(argument_names(e_func)) == 2:
                # Backwards compatibility: the editable function used to accept two arguments.
                editable = Computer(lambda r: e_func(r, id), depends=editable.depends(),
                                    descr=editable.descr())
        self._editable = editable
        assert isinstance(visible, (bool, Computer)), visible
        self._visible = visible
        self._formatter = formatter
        self._line_separator = line_separator
        self._codebook = codebook
        self._display = display
        self._prefer_display = prefer_display
        self._display_size = display_size
        self._null_display = null_display
        self._inline_display = inline_display
        self._inline_referer = inline_referer
        self._allow_codebook_insert = allow_codebook_insert
        self._codebook_insert_spec = codebook_insert_spec
        self._codebook_insert_prefill = codebook_insert_prefill
        self._codebook_update_prefill = codebook_update_prefill
        self._runtime_filter = runtime_filter
        self._runtime_arguments = runtime_arguments
        self._selection_type = selection_type
        if isinstance(completer, (list, tuple)):
            completer = pytis.data.FixedEnumerator(completer)
        self._completer = completer
        self._autofill = autofill
        self._orientation = orientation or Orientation.VERTICAL
        self._post_process = post_process
        self._filter = filter
        self._filter_list = filter_list
        if isinstance(style, (tuple, list)):
            self._style_rules = tuple(style)
            style = _style_function(self._style_rules)
        else:
            self._style_rules = None
        if callable(style) and len(argument_names(style)) == 2:
            s_func = style

            # For backwards compatibility
            def style(row):
                return s_func(id, row)
            # Keep the help of the original function.
            style._pytis_help = function_help(s_func)
        self._style = style
        self._links = links
        self._filename = filename
        self._inline = inline
        self._filename_extensions = filename_extensions
        self._text_format = text_format
        self._attachment_storage = attachment_storage
        self._printable = printable
        self._slider = slider
        self._check = globals()['computer'](check)
        self._crypto_name = crypto_name
        self._encrypt_empty = encrypt_empty
        self._nested_rows = nested_rows

    def __str__(self):
        properties = self._kwargs
        formatted = []
        beg_names = ['label', 'type']
        end_names = ['descr']
        for name in (beg_names +
                     [k for k in properties.keys() if k not in beg_names + end_names] +
                     end_names):
            value = properties.get(name)
            if value is not None:
                if isinstance(value, basestring):
                    formatted_value = '"%s"' % (value,)
                elif isinstance(value, types.FunctionType):
                    formatted_value = '<function %s>' % (value.__name__,)
                else:
                    formatted_value = value
                info_string = u'%s=%s' % (name, formatted_value,)
                formatted.append(info_string)
        return u"<Field '%s': %s>" % (self._id, ', '.join(formatted),)

    def __repr__(self):
        return "<Field '%s'>" % self.id()

    def __lt__(self, other):
        if sameclass(self, other):
            return self._id < other._id
        else:
            return NotImplemented

    def clone(self, field):
        """Clone this field by another field and return the cloned instance.

        The cloned instance will inherit all attributes of this field and the
        other field passed as argument, where the attributes of the later field
        take precedence.

        """
        assert isinstance(field, Field), field
        kwargs = dict(self._kwargs, **field._kwargs)
        if 'type' in self._kwargs and 'type' in field._kwargs:
            t1 = self._kwargs['type']
            if not isinstance(t1, pytis.data.Type):
                t1 = t1()
            t2 = field._kwargs['type']
            if not isinstance(t2, pytis.data.Type):
                t2 = t2()
            kwargs['type'] = t1.clone(t2)
        new_field = Field(**kwargs)
        type_ = kwargs.get('type') or field.type()
        if type_ is not None and kwargs.get('codebook') is not None:
            new_field.set_type(type_)
        elif isinstance(type_, pytis.data.Array):
            # This hack adds field's enumerator to the Array inner type.
            enumerator = dict(self.type_kwargs(), **field.type_kwargs()).get('enumerator')
            inner_type = type_.inner_type()
            if enumerator and not inner_type.enumerator():
                inner_type = inner_type.clone(inner_type.__class__(enumerator=enumerator))
                new_field.set_type(type_.clone(type_.__class__(inner_type=inner_type)))
        return new_field

    def id(self):  # type: () -> str
        return self._id

    def dbcolumn(self):  # type: () -> str
        return self._dbcolumn

    def type(self):  # type: () -> Optional[pytis.data.Type]
        """Return the specified type argument passed to the constructor.

        This method should not be used outside the `pytis.presentation` module.
        The actual field type instance is initialized during the data object and
        `PresentedRow` construction and their instances should always be queried
        to obtain the actual field type instance.

        """
        return self._type

    def virtual(self):  # type: () -> bool
        return self._virtual

    def label(self):  # type: () -> str
        return self._label

    def column_label(self):  # type: () -> str
        return self._column_label

    def descr(self):  # type: () -> Optional[str]
        return self._descr

    def width(self, default=12):  # type: (int) -> int
        """Return the width specified in constructor or 'default' if specified width was None."""
        if self._width is None:
            return default
        else:
            return self._width

    def column_width(self, default=10):  # type: (int) -> int
        """Return the specified `column_width`, `width` or `default` whichever is not `None`."""
        if self._column_width is None:
            return self.width(default)
        else:
            return self._column_width

    def disable_column(self):  # type: () -> bool
        return self._disable_column

    def fixed(self):  # type: () -> bool
        return self._fixed

    def height(self, default=1):  # type: (int) -> int
        """Return the height specified in constructor or 'default' if specified height was None."""
        if self._height is None:
            return default
        else:
            return self._height

    def editable(self):
        return self._editable

    def visible(self):
        return self._visible

    def compact(self):  # type: () -> bool
        return self._compact

    def nocopy(self):  # type: () -> bool
        return self._nocopy

    def default(self):
        return self._default

    def computer(self):
        return self._computer

    def formatter(self):
        return self._formatter

    def line_separator(self):
        return self._line_separator

    def codebook(self):  # type: () -> Optional[str]
        """Return the codebook name passed to the constructor as a string."""
        return self._codebook

    def display(self):
        return self._display

    def prefer_display(self):
        return self._prefer_display

    def display_size(self):
        return self._display_size

    def null_display(self):
        return self._null_display

    def inline_display(self):
        return self._inline_display

    def inline_referer(self):
        return self._inline_referer

    def allow_codebook_insert(self):
        return self._allow_codebook_insert

    def codebook_insert_spec(self):
        return self._codebook_insert_spec

    def codebook_insert_prefill(self):
        return self._codebook_insert_prefill

    def codebook_update_prefill(self):
        return self._codebook_update_prefill

    def runtime_filter(self):
        return self._runtime_filter

    def runtime_arguments(self):
        return self._runtime_arguments

    def selection_type(self):
        return self._selection_type

    def orientation(self):
        return self._orientation

    def post_process(self):
        return self._post_process

    def filter(self):
        return self._filter

    def filter_list(self):
        return self._filter_list

    def style(self):
        """Return the style as a `Style` instance, a function or None.

        The style given by a sequence of `StyleRule` instances is returned as
        a function of the row applying the rules.  See `style_rules()` for
        the rules themselves.

        """
        return self._style

    def style_rules(self):
        """Return the style rules given in the constructor as a tuple or None."""
        return self._style_rules

    def links(self):  # type: () -> Tuple[Link, ...]
        return self._links

    def filename(self):
        return self._filename

    def inline(self):
        return self._inline

    def filename_extensions(self):
        return self._filename_extensions

    def text_format(self):
        return self._text_format

    def attachment_storage(self):
        return self._attachment_storage

    def printable(self):
        return self._printable

    def slider(self):
        return self._slider

    def check(self):
        return self._check

    def crypto_name(self):
        return self._crypto_name

    def encrypt_empty(self):
        return self._encrypt_empty

    def nested_rows(self):
        return self._nested_rows

    def completer(self):
        """Return field completer as a `pytis.data.Enumerator` instance."""
        completer = self._completer
        if isinstance(completer, basestring):
            # Completer was defined as a specification name.
            data_spec = pytis.config.resolver.get(completer, 'data_spec')
            completer = pytis.data.DataEnumerator(data_spec, **self._enumerator_kwargs)
        return completer

    def autofill(self):
        """Return the autofill hint as passed to the constructor."""
        return self._autofill

    def value_column(self):  # type: () -> Optional[str]
        """Return the codebook value column given explicitly in the constructor (or None)."""
        return self._enumerator_kwargs.get('value_column')

    def validity_column(self):  # type: () -> Optional[str]
        """Return the codebook validity column given in the constructor (or None)."""
        return self._enumerator_kwargs.get('validity_column')

    def validity_condition(self):
        """Return the codebook validity condition given in the constructor (or None)."""
        return self._enumerator_kwargs.get('validity_condition')

    def type_kwargs(self):
        """Return the keyword arguments for field's data type construction.

        This method should never be called from outside of the
        `pytis.presentation` module.

        """
        kwargs = dict(self._type_kwargs)
        enumerator = self._enumerator
        if enumerator is None:
            enumerator = self._codebook
        if isinstance(enumerator, (pytis.data.DataFactory, basestring)):
            enumerator = pytis.data.DataEnumerator(enumerator, **self._enumerator_kwargs)
        if enumerator:
            kwargs['enumerator'] = enumerator
        if 'inner_type' in kwargs:
            # This is a hack for the deprecated special case when inner_type
            # of Array type is passed as a class.  It assumes all type arguments
            # are the inner type arguments.  The main reason is to add enumerator
            # to inner type kwargs.  There is another similar hack in Field.clone()
            # which works for the case that types are instances (not classes).
            inner_type = kwargs.pop('inner_type')
            if not isinstance(inner_type, pytis.data.Type):
                kwargs = {'inner_type': inner_type(**kwargs)}
        return kwargs

    def set_type(self, type_):
        # Setting the field type is a gross hack necessary due to our
        # codebook handlings.
        args, kwargs = type_.init_args()
        kwargs = copy.copy(kwargs)
        kwargs.update(self.type_kwargs())
        self._type = self._kwargs['type'] = type_.__class__(*args, **kwargs)


class Fields(object):
    """Deprecated -- use `Specification._inherited_fields` instead."""

    def __init__(self, fields):
        self._fields = tuple(fields)
        self._dict = dict([(f.id(), f) for f in fields])

    def __getitem__(self, key):
        return self._dict[key]

    def __len__(self, key):
        return len(self._fields)

    def keys(self):
        return self._dict.keys()

    def fields(self, override=(), exclude=()):
        override = dict([(f.id(), f) for f in override])
        return [override.get(f.id(), f) for f in self._fields if f.id() not in exclude]


class AttachmentStorage(object):
    """Abstract base class defining the API for storing file attachments.

    Attachments are external file resources used within LCG Structured text
    content (within fields with text_format='TextFormat.LCG').  If it is desired
    to let the user use attachments within a particular structured text field,
    an instance of an `AttachmentStorage` subclass must be passed as
    `attachment_storage` argument to the `Field` specification.

    This class only defines an abstract API.  Use subclasses defined here or
    define your own subclasses implementing this API.  Different subclasses will
    usually define their own constructor arguments, but otherwise they will obey
    the here defined interface.

    It is up to the application developer's decision to choose the appropriate
    level on which the attachments are shared.  There can be just one common
    storage for the whole application, separate storage for each view, separate
    for each record (the `attachment_storage` argument of `Field` can be a row
    function) or any other logic.  It just depends on how the instances are
    created (which constructor arguments they receive).

    All public methods accept the argument `transaction`.  The particular
    attachment storage implementation may choose to use or ignore this argument
    as appropriate (obviously, it makes sense only when they store something in
    the same database from which the transaction originates).  The caller should
    always pass the transaction, however, unless he surely knows which storage
    implementation is in use.  Of course, the transaction may only be passed in
    contexts where one exists.  If there is no transaction in progress, None is
    passed.

    """

    class StorageError(Exception):
        """Exception raised by storage methods when a storage access problem occurs."""
        pass

    class InvalidImageFormat(StorageError):
        """Exception raised by `insert` when image of unknown or invalid type is inserted."""
        pass

    def _resource(self, filename, title=None, descr=None, size=None,
                  has_thumbnail=False, thumbnail_size=None, info=None):
        """Return the corresponding resource instance for given filename and args.

        This is a helper method for simple creation of resource instances in
        derived classes.  This method is not designed to be overridden in
        derived classes but used by the implementation of methods `resource` and
        `resources`.  It implements the logic which should be common to all
        derived classes -- autodetection of resource class by resource filename
        and automatic creation of thumbnail resource for image resources.

        The derived classes will typically override the methods `_resource_uri`,
        `_image_uri`, `_thumbnail_uri`, `_resource_src_file`, `_image_src_file`
        and `_thumbnail_src_file`.

        """
        import lcg
        cls = self._resource_cls(filename)
        is_image = issubclass(cls, lcg.Image)
        if is_image and has_thumbnail:
            uri = self._image_uri(filename)
            src_file = self._image_src_file(filename)
            kwargs = dict(size=size,
                          thumbnail=lcg.Image('thumbnails/' + filename, title=title, descr=descr,
                                              size=thumbnail_size,
                                              uri=self._thumbnail_uri(filename),
                                              src_file=self._thumbnail_src_file(filename)))
        else:
            uri = self._resource_uri(filename)
            src_file = self._resource_src_file(filename)
            if is_image:
                kwargs = dict(size=size)
            else:
                kwargs = {}
        return cls(filename, title=title, descr=descr, uri=uri, src_file=src_file, info=info,
                   **kwargs)

    def _resource_cls(self, filename):
        import lcg
        return lcg.Resource.subclass(filename)

    def _resource_uri(self, filename):
        """Return the URI of a resource of given filename.

        Used by `_resource` to get the value for `uri` argument for non- image
        resources and image resources which don't have a thumbnail (are
        displayed full-size within the document).

        """
        pass

    def _image_uri(self, filename):
        """Return the URI of an image resource of given filename.

        Used by `_resource` to get the value for `uri` argument for image
        resources which have a thumbnail (this URI should lead to an enlarged
        variant of the image (not necessarily the original)).

        """
        pass

    def _thumbnail_uri(self, filename):
        """Return the URI of an image thumbnail returned by `_resource`.

        Used by `_resource` to get the value for `uri` argument for an image
        thumbnail.

        """
        pass

    def _resource_src_file(self, filename):
        """Return source file path of a resource of given filename or None.

        Used by `_resource` to get the value for `src_file` argument for non-
        image resources.  May return None when the storage doesn't support
        source files.

        """
        return None

    def _image_src_file(self, filename):
        """Return image source file path of a resource of given filename or None.

        Used by `_resource` to get the value for `src_file` argument for image
        resources which have a thumbnail (this path should point to an enlarged
        variant of the image (not necessarily the original)).  May return None
        when the storage doesn't support source files.

        """
        return None

    def _thumbnail_src_file(self, filename):
        """Return thumbnail source file path of a resource of given filename or None.

        Used by `_resource` to get the value for `src_file` argument for image
        thumbnails.  May return None when the storage doesn't support source
        files.

        """
        return None

    def _resized_image(self, image, size):
        """Return the given PIL.Image instance resized to size as a PIL.Image instance.

        Helper method to be used by derived classes.

        """
        import PIL.Image
        resized = image.copy()
        resized.thumbnail(size, PIL.Image.LANCZOS)
        return resized

    def insert(self, filename, data, values, transaction=None):
        """Insert a new attachment into the storage.

        Arguments:
          filename (str): Unique file name of the attachment.
          data: File-like object which may be read to retrieve the attachment
            data.  The calling side is responsible for closing the file after
            this method returns.
          values (dict): Dictionary of values of attachment parameters to set.
            The keys may be 'title', 'descr' (corresponding to
            `resource.title` and `resource.descr`) or any additional
            application defined attachment parameters (usually passed through
            `resource.info`).
          transaction: Current database transaction instance or None.  See the
            class docstring for more details.

        Raises:
          `InvalidImageFormat`: If an image of unknown or invalid type is
            inserted.
          `IOError`: If storing the file fails.

        """
        pass

    def update(self, filename, values, transaction=None):
        """Update the information about given attachment.

        Arguments:
          filename (str): Unique file name identifying the resource.  Must be
            one of existing filenames as returned by `resource.filename` of
            one of the resources returned by `resources`.
          values (dict): Dictionary of values of attachment parameters to
            update.  The keys may be 'title', 'descr' (corresponding to
            `resource.title` and `resource.descr`) or any additional
            application defined attachment parameters (usually passed through
            `resource.info`).
          transaction: Current database transaction instance or None.  See the
            class docstring for more details.

        Returns:
          None when the update is performed ok or an error message string when
          an error occurs.

        """
        pass

    def delete(self, filename, transaction=None):
        """Not supported yet."""
        pass

    def retrieve(self, filename, transaction=None):
        """Retrieve the contents of an attachment file of given name.

        Arguments:
          filename (str): Unique file name identifying the resource.  Must be
            one of existing filenames as returned by `resource.filename` of
            one of the resources returned by `resources`.
          transaction: Current database transaction instance or None.  See the
            class docstring for more details.

        Returns:
          An open file-like object with methods `read` and `close`.  The
          calling side is responsible for calling `close` after reading file
          data.  None is returned when a corresponding attachment is not found.

        """
        pass

    def resource(self, filename, transaction=None):
        """Return an `lcg.Resource` instance for given `filename` if it exists or `None`.

        Arguments:
          filename (str): Unique file name identifying the resource.  Must be
            one of existing filenames as returned by `resource.filename` of
            one of the resources returned by `resources`.
          transaction: Current database transaction instance or None.  See the
            class docstring for more details.

        Returns:
          An `lcg.Resource` instance if the resource exists, otherwise `None`.
            Image
          resources will automatically have a `thumbnail` attribute if the user
          requested to display a smaller version of the image.  The storage may
          also pass additional information about the attachment in the `info`
          argument of lcg.Resource (available through the method
          `resource.info`).

        """
        pass

    def resources(self, transaction=None):
        """Return a list of all files currently present in the storage.

        Arguments:
          transaction: Current database transaction instance or None.  See the
            class docstring for more details.

        Returns:
          A list of lcg.Resource instances corresponding to attachment files.
          See : meth:`resource` for more information about the returned
          resource instances.

        """
        pass

    # Helper methods which don't need to be implemented in derived classes.

    def find_resource_by_uri(self, uri, transaction=None):
        """Find resource corresponding to given resource URI.

        Arguments:
          uri (str): The searched resource URI.
          transaction: Current database transaction instance or None.  See the
            class docstring for more details.

        Returns:
          Searches all the resources returned by : meth:`resources` including
          nested resources, such as thumbnails of Image resources.  None is
          returned when a corresponding resource is not found.

        """
        import lcg
        for resource in self.resources(transaction=transaction):
            if resource.uri() == uri:
                return resource
            if isinstance(resource, lcg.Image):
                thumbnail = resource.thumbnail()
                if thumbnail and thumbnail.uri() == uri:
                    return thumbnail
        return None


class FileAttachmentStorage(AttachmentStorage):
    """Simple `AttachmentStorage` implementation storing files in a filesystem.

    The constructor argument `directory` determines the filesystem path where
    attachment files are stored.  This directory must either exist and be
    writable by the users who are expected to edit the field for which the
    storage is used or when it doesn't exist, it will be created automatically,
    but in this case one of its parent directories must exist and be writable.

    The files are stored in the directory in a certain arrangement.  Normal
    files have just one file per resource in given directory, but images may
    have a resized version in the 'resized' subdirectory and a thumbnail in
    'thumbnails' subdirectory.  In such case the image is represented by a
    resource pointing to the resized version of the image, which defines the
    'thumbnail' pointing to the thumbnailed version.

    Attachment files are often shared between a wx and web application.  Both
    applications must have access to this directory.  Wx app users editing the
    fields must have write access, wx app users displaying the field contents
    need read access and the web server user needs read access (editing
    attachments is currently not supported by web forms).  If both applications
    run on a different machine, the directory must be shared through a network
    filesystem.

    """

    def __init__(self, directory, base_uri=None):
        """Initialize the instance.

        Arguments:
          directory (str): Full path name of the directory where file
            attachments are stored.  See class description for more information.
          base_uri (str): Attachments base URI or None.  If not None, the
            resource instances will have their uri attribute set.  The base_uri
            will be used as a common prefix.  Otherwise the resources have their
            uri unset.

        """
        assert isinstance(directory, basestring)
        assert base_uri is None or isinstance(base_uri, basestring)
        self._directory = directory
        if base_uri and not base_uri.endswith('/'):
            base_uri += '/'
        self._base_uri = base_uri

    def _resource_uri(self, filename):
        if self._base_uri:
            return self._base_uri + filename
        else:
            return None

    def _image_uri(self, filename):
        if self._base_uri:
            return self._base_uri + 'resized/' + filename
        else:
            return None

    def _thumbnail_uri(self, filename):
        if self._base_uri:
            return self._base_uri + 'thumbnails/' + filename
        else:
            return None

    def _resource_src_file(self, filename):
        return os.path.join(self._directory, filename)

    def _image_src_file(self, filename):
        return os.path.join(self._directory, 'resized', filename)

    def _thumbnail_src_file(self, filename):
        return os.path.join(self._directory, 'thumbnails', filename)

    def insert(self, filename, data, values, transaction=None):
        import PIL.Image
        import lcg
        path = self._resource_src_file(filename)
        try:
            if not os.path.exists(self._directory):
                os.makedirs(self._directory)
            if issubclass(self._resource_cls(filename), lcg.Image):
                try:
                    image = PIL.Image.open(data)
                except IOError as e:
                    raise self.InvalidImageFormat(e)
                image.save(path)
                if values.get('has_thumbnail', False):
                    try:
                        self._save_resized_image(filename, image, values)
                    except Exception:
                        for subdir in ('', 'thumbnails', 'resized'):
                            path = os.path.join(self._directory, subdir, filename)
                            if os.path.exists(path):
                                os.remove(path)
                        raise
            else:
                f = open(path, 'wb')
                try:
                    f.write(data.read())
                finally:
                    f.close()
        except IOError as e:
            raise self.StorageError(str(e))

    def _resource_kwargs(self, filename):
        import lcg
        if issubclass(self._resource_cls(filename), lcg.Image):
            import PIL.Image
            img = PIL.Image.open(self._resource_src_file(filename))
            kwargs = dict(size=img.size)
            thumbnail_filename = self._thumbnail_src_file(filename)
            if os.path.isfile(thumbnail_filename):
                img = PIL.Image.open(thumbnail_filename)
                kwargs = dict(kwargs, has_thumbnail=True, thumbnail_size=img.size)
            return kwargs
        else:
            return {}

    def resource(self, filename, transaction=None):
        path = self._resource_src_file(filename)
        if os.path.isfile(path):
            return self._resource(filename, **self._resource_kwargs(filename))
        else:
            return None

    def resources(self, transaction=None):
        directory = self._directory
        if os.path.isdir(directory):
            return [self._resource(filename, **self._resource_kwargs(filename))
                    for filename in sorted([filename for filename in os.listdir(directory)
                                            if os.path.isfile(os.path.join(directory, filename))])]
        else:
            return []

    def retrieve(self, filename, transaction=None):
        path = os.path.join(self._directory, filename)
        if os.path.exists(path):
            return open(path, 'rb')
        else:
            return None

    def _save_resized_image(self, filename, image, values):
        image_size = values.get('image_size', (1024, 800))
        thumbnail_size = values.get('thumbnail_size', (200, 200))
        for size, path in ((thumbnail_size, self._thumbnail_src_file(filename)),
                           (image_size, self._image_src_file(filename))):
            directory = os.path.split(path)[0]
            if not os.path.exists(directory):
                os.makedirs(directory)
            self._resized_image(image, size).save(path)

    def update(self, filename, values, transaction=None):
        if 'has_thumbnail' in values:
            if values['has_thumbnail']:
                import PIL.Image
                path = self._resource_src_file(filename)
                image = PIL.Image.open(path)
                self._save_resized_image(filename, image, values)
            else:
                for subdir in ('thumbnails', 'resized'):
                    path = os.path.join(self._directory, subdir, filename)
                    if os.path.exists(path):
                        os.remove(path)


class HttpAttachmentStorage(AttachmentStorage):
    """Remote `AttachmentStorage` implementation storing files through HTTP.

    The constructor argument `uri` determines the HTTP uri of a server
    application implementing the attachment storage protocol.  One sample
    implementation of the server side as a Wiking module is the module
    `pytis.cms.web.HttpAttachmentStorageBackend`.

    The storage provides its own authorization mechanism.  When the instance is
    created, an access key is generated as a random string.  This string is
    saved in the database table 'e_pytis_http_attachment_storage_keys' for given
    database user and storage URI.  The HTTP requests generated by the storage
    then pass the username and access key to the server side via the HTTP
    headers 'X-Pytis-Attachment-Storage-Username' and 'X-Pytis-Attachment-
    Storage-Key'.  The server side is expected to check that these headers match
    with the values saved in the DB table 'e_pytis_http_attachment_storage_keys'
    (the server side must have access to the same database).  This should limit
    the access to the server only to currently active instances of
    `HttpAttachmentStorage` and avoid unauthorized access.

    The value of `readonly` argument passed to the constructor is also saved in
    the database table, which allows the server side to limit the access to
    read-only for particular client requests.

    """

    def __init__(self, uri, readonly=True):
        """Initialize the instance.

        Arguments:
          uri (str): Full URI of the attachment storage server application (including the initial 'http://' or 'https://' protocol specification).
          readonly (bool): True if the storage is read only, False if read/write
            access should be allowed by the server side.

        """
        import random
        assert isinstance(uri, basestring) \
            and (uri.startswith('http://') or uri.startswith('https://'))
        self._uri = uri.rstrip('/')
        self._username = username = pytis.config.dbconnection.user()
        self._key = key = ''.join(random.sample(string.digits + string.ascii_letters, 40))
        data = pytis.data.dbtable('e_pytis_http_attachment_storage_keys',
                                  ('key_id', 'username', 'uri', 'readonly', 'key'))
        row = pytis.data.Row((('username', pytis.data.sval(username)),
                              ('uri', pytis.data.sval(uri)),
                              ('readonly', pytis.data.bval(readonly)),
                              ('key', pytis.data.sval(key)),
                              ))
        transaction = pytis.data.transaction()
        try:
            # Try to delete the old row -- the table is unique on (username, uri).
            data.delete_many(pytis.data.AND(pytis.data.EQ('username', pytis.data.sval(username)),
                                            pytis.data.EQ('uri', pytis.data.sval(uri))),
                             transaction=transaction)
            data.insert(row, transaction=transaction)
        except Exception:
            try:
                transaction.rollback()
            except Exception:
                pass
            raise
        else:
            transaction.commit()

    def _connect(self, uri, body=None, headers={}):
        import urllib.request
        import urllib.error
        headers['User-Agent'] = 'Pytis/%s (HttpAttachmentStorage)' % pytis.__version__
        headers['X-Pytis-Attachment-Storage-Username'] = self._username
        headers['X-Pytis-Attachment-Storage-Key'] = self._key
        if body is not None:
            headers['Content-Length'] = len(body)
        req = urllib.request.Request(uri.encode('utf-8'), body, headers)
        try:
            return urllib.request.urlopen(req)
        except (urllib.error.HTTPError, urllib.error.URLError) as e:
            raise self.StorageError(str(e))

    def _resource_uri(self, filename):
        return self._uri + '/' + filename

    def _image_uri(self, filename):
        return self._uri + '/resized/' + filename

    def _thumbnail_uri(self, filename):
        return self._uri + '/thumbnails/' + filename

    def _json_data(self, uri):
        import json
        response = self._connect(uri)
        try:
            response_text = response.read()
        finally:
            response.close()
        if not response.info().getheader('Content-Type') == 'application/json':
            log(OPERATIONAL, "Invalid server response:", response_text)
            # TODO: Handle "Access denied"
            raise self.StorageError('Invalid server response')
        return json.loads(response_text)

    def _post_data(self, uri, data, headers=None):
        response = self._connect(uri, body=data, headers=(headers or {}))
        try:
            response_text = response.read()
        finally:
            response.close()
        if not response.info().getheader('Content-Type').startswith('text/plain'):
            log(OPERATIONAL, "Invalid server response:", response_text)
            raise self.StorageError('Invalid server response')
        if response_text != 'OK':
            raise self.StorageError(response_text)

    def _resource_kwargs(self, info):
        kwargs = dict(title=info.get('title'),
                      descr=info.get('descr'),
                      has_thumbnail=info.get('has_thumbnail', False))
        if 'thumbnail_size' in info:
            kwargs['thumbnail_size'] = info['thumbnail_size']
        if 'size' in info:
            kwargs['size'] = info['size']
        return kwargs

    def resource(self, filename, transaction=None):
        try:
            info = self._json_data(self._uri + '/' + filename + '?action=info')
        except self.StorageError:
            return None
        return self._resource(filename, **self._resource_kwargs(info))

    def resources(self, transaction=None):
        return [self._resource(filename, **self._resource_kwargs(info))
                for filename, info in self._json_data(self._uri)]

    def retrieve(self, filename, transaction=None):
        try:
            return self._connect(self._uri + '/' + filename + '?action=retrieve')
        except self.StorageError:
            return None

    def insert(self, filename, data, values, transaction=None):
        import mimetools
        import json
        boundary = mimetools.choose_boundary()
        body = [
            b'--' + boundary,
            b'MIME-Version: 1.0',
            b'Content-Disposition: file; name="data"; filename="' + filename.encode('utf-8') + b'"',
            b'Content-Transfer-Encoding: base64',
            b'Content-Type: application/octet-stream',
            b'',
            data.read(),
            b'--' + boundary,
            b'Content-Disposition: form-data; name="values"',
            b'',
            json.dumps(values).encode('utf-8'),
            b'--' + boundary + b'--',
            '',
        ]
        self._post_data(self._uri, b'\r\n'.join(body),
                        headers={'Content-Type': 'multipart/form-data; boundary=%s' % boundary})

    def update(self, filename, values, transaction=None):
        import urllib.parse
        import json
        data = urllib.parse.urlencode(dict(action='update', values=json.dumps(values)))
        self._post_data(self._uri + '/' + filename, data)


class DbAttachmentStorage(AttachmentStorage):
    """`AttachmentStorage` implementation storing files in the database.

    Attachments are stored within a database table as binary data and some
    additional information about them.  The table must have at least the
    following columns:

      file_id serial primary key, file_name text not null, byte_size int not
      null, width int, height int, resized_width int, resized_height int,
      thumbnail_width int, thumbnail_height int, file bytea not null, resized
      bytea, thumbnail bytea

    The table will additionally include one foreign key column referencing to
    the entity, to which the attachments are related.  Typically, attachments
    are related to some "page", which is stored in the database.

    For example, when pages are stored in table 'pages', the additional column
    will look like:

      page_id int not null references pages(page_id) on delete cascade,

    and we will typically want to ensure that there are only unique file names
    for one page, so there will be a constraint:

      unique page_id, file_name

    See `pytis.dbdefs.demo.CmsAttachments` for sample DB specification.

    """

    class HTTPHandler(http.server.BaseHTTPRequestHandler):
        """Simple HTTP server to serve attachments to the built-in pytis browser.

        It is only intended for serving attachments in pytis wx application. The
        client is the built-in webkit browser.

        """

        def do_GET(self):
            storage = self.server.storage_weakref()
            if storage:
                data = storage.get_data_for_uri(self.path)
                if data:
                    import mimetypes
                    content_type = mimetypes.guess_type(self.path)[0] or 'application/octet-stream'
                    self.send_response(200)
                    self.send_header('Content-type', content_type)
                    self.end_headers()
                    self.wfile.write(data)
                    return
            self.send_error(404, 'Not Found: %s' % self.path)

    def __init__(self, table, ref_column, ref_value, base_uri=None):
        """Initialize the instance.

        Arguments:
          table (str): Name of the database table to use for storing the
            attachments.  The table schema must match the specification
            described in the class docstring.
          ref_column (str): Reference column name (foreign key).
          ref_value: Reference column value matching the reference column data
            type.
          base_uri: Unused; kept only for backwards compatibility.

        """
        self._data = pytis.data.dbtable(table,
                                        ('file_id', ref_column, 'file_name', 'byte_size',
                                         'width', 'height', 'resized_width', 'resized_height',
                                         'thumbnail_width', 'thumbnail_height',
                                         'file', 'resized', 'thumbnail'))
        self._ref_column = ref_column
        self._ref_value = ref_value
        self._ref_type = self._data.find_column(ref_column).type()
        self._server = server = http.server.HTTPServer(("localhost", 0), self.HTTPHandler)
        # Avoid circular reference to allow shutting down the server
        # automatically when the storage instance is deleted (see __del__).
        server.storage_weakref = weakref.ref(self)
        self._ticket = ticket = self._generate_ticket()
        self._base_uri = 'http://localhost:%d/%s' % (server.socket.getsockname()[1], ticket)
        import threading
        # TODO NOPY2: Pass deamon=True as Thread constructor argument.
        thread = threading.Thread(target=server.serve_forever)
        thread.daemon = True
        thread.start()


    def __del__(self):
        # Shut down the server when the storage instance is being removed from
        # memory.  The storage reference is passed to the created resource
        # instances to make the server live as long as its attachments are in
        # use.
        self._server.shutdown()
        self._server.socket.close()

    def _generate_ticket(self):
        x = ord if sys.version_info[0] == 2 else pytis.util.identity
        try:
            ticket = ''.join(['%02x' % x(c) for c in os.urandom(16)])
        except NotImplementedError:
            import random
            random.seed()
            ticket = ''.join(['%02x' % random.randint(0, 255) for i in range(16)])
        return ticket

    def _condition(self, filename=None):
        condition = pytis.data.EQ(self._ref_column,
                                  pytis.data.Value(self._ref_type, self._ref_value))
        if filename is not None:
            condition = pytis.data.AND(condition,
                                       pytis.data.EQ('file_name', pytis.data.sval(filename)))
        return condition

    def _make_row(self, values):
        return pytis.data.Row([
            (cid, pytis.data.Value(self._data.find_column(cid).type(), value))
            for cid, value in values.items()
        ])

    def _get_row(self, filename, transaction=None):
        self._data.select(condition=self._condition(filename), transaction=transaction)
        row = self._data.fetchone()
        self._data.close()
        return row

    def _row_resource(self, row):
        if row['thumbnail_width'].value():
            thumbnail_size = (row['thumbnail_width'].value(), row['thumbnail_height'].value())
        else:
            thumbnail_size = None
        return self._resource(row['file_name'].value(),
                              info=dict(byte_size=row['byte_size'].value(),
                                        # Pass storage reference to make the storage
                                        # live as long as necessary (see __del__).
                                        storage=self),
                              size=(row['width'].value(), row['height'].value()),
                              has_thumbnail=thumbnail_size is not None,
                              thumbnail_size=thumbnail_size)

    def _resource_uri(self, filename):
        return self._base_uri + '/' + filename

    def _image_uri(self, filename):
        return self._base_uri + '/resized/' + filename

    def _thumbnail_uri(self, filename):
        return self._base_uri + '/thumbnails/' + filename

    def _image(self, filedata):
        import PIL.Image
        try:
            image = PIL.Image.open(io.BytesIO(filedata))
        except IOError:
            image = None
        return image

    def _computed_row_values(self, image, has_thumbnail=False,
                             image_size=(1024, 800), thumbnail_size=(200, 200), **values):
        row_values = {}
        for size, column in ((image_size, 'resized'), (thumbnail_size, 'thumbnail')):
            if has_thumbnail:
                stream = io.BytesIO()
                resized_image = self._resized_image(image, size)
                image.save(stream, image.format)
                buffer_value = stream.getvalue()
                width, height = resized_image.size
            else:
                buffer_value, width, height = None, None, None
            row_values[column] = buffer_value
            row_values[column + '_width'] = width
            row_values[column + '_height'] = height
        return row_values

    def resource(self, filename, transaction=None):
        row = self._get_row(filename, transaction=transaction)
        if row:
            return self._row_resource(row)
        else:
            return None

    def resources(self, transaction=None):
        resources = []
        columns = [c.id() for c in self._data.columns()
                   if not isinstance(c.type(), pytis.data.Binary)]
        self._data.select(condition=self._condition(), columns=columns, transaction=transaction)
        while True:
            row = self._data.fetchone()
            if row is None:
                break
            resources.append(self._row_resource(row))
        self._data.close()
        return resources

    def insert(self, filename, data, values, transaction=None):
        filedata = data.read()
        rowdata = {self._ref_column: self._ref_value,
                   'file_name': filename,
                   'file': filedata,
                   'byte_size': len(filedata)}
        image = self._image(filedata)
        if image:
            rowdata['width'] = image.size[0]
            rowdata['height'] = image.size[1]
            rowdata.update(self._computed_row_values(image, **values))
        try:
            self._data.insert(self._make_row(rowdata), transaction=transaction)
        except pytis.data.DBException as e:
            return str(e)
        else:
            return None

    def update(self, filename, values, transaction=None):
        row = self._get_row(filename, transaction=transaction)
        if row:
            image = self._image(row['file'].value())
            if image:
                rowdata = self._computed_row_values(image, **values)
                try:
                    self._data.update(row['file_id'], self._make_row(rowdata),
                                      transaction=transaction)
                except pytis.data.DBException as e:
                    return str(e)
            return None
        else:
            return "Attachment '%s' not found!" % filename

    def retrieve(self, filename, transaction=None):
        row = self._get_row(filename, transaction=transaction)
        if row:
            return io.BytesIO(row['file'].value())
        else:
            return None

    def get_data_for_uri(self, uri):
        """Special method for the `DbAttachmentStorage` HTTP server communication.

        This method is not part of the `AttachmentStorage` API and should not be
        used by applications.  It is only intended for communication with the
        built-in HTTP server serving attachments in pytis application (the
        client is the built-in webkit browser).

        """
        path = uri.lstrip('/').split('/')
        if path and path[0] == self._ticket:
            del path[0]
            if path and path[0] == 'thumbnails':
                field = 'thumbnail'
                del path[0]
            elif path and path[0] == 'resized':
                field = 'resized'
                del path[0]
            else:
                field = 'file'
            if len(path) == 1:
                row = self._get_row(path[0])
                if row:
                    return row[field].value()
        return None


class StatusField(object):
    """Status bar field specification.

    Defines properties of a status bar fields returned by
    `Application.status_fields`.

    """
    ICON_LEFT = 'ICON_LEFT'
    """Place icon on left edge of the status field (the text is displayed right of the icon)."""
    ICON_RIGHT = 'ICON_RIGHT'
    """Place icon on right edge of the status field (the text is displayed left of the icon)."""

    def __init__(self, id, label=None, refresh=None, refresh_interval=None, width=10,
                 icon_position=ICON_LEFT, on_click=None):
        """Initialize the instance.

        Arguments:
          id (str): Field identifier.
          label (str): Field label.  The label will be displayed as a tooltip.
          refresh: Callable object returning the current field state when called
            with no arguments.  The returned value may be either a string or a
            tuple.  If a string is returned, it is used as the displayed field
            value text.  If a tuple is returned it may be either a pair of
            (value, icon) or a triple (value, icon, tooltip). Icon is the icon
            identifier as in `pytis.form.get_icon` and tooltip is a string to be
            displayed as the field's tooltip.  Note that field label is
            displayed in field tooltip by default, so you may want to add the
            label manually here to make the meaning of the field clear.  The
            tooltip may also be passed as a function in which case the function
            will be called without arguments only when the tooltip is needed and
            should return the tooltip string.  The function will be called
            periodically on user interface refresh events (on idle).  The
            function should not perform any demanding processing and should
            return promptly.  If None the field will not be updated
            periodically.  Such fields may be updated imperatively by calling
            `app.statusbar.field.id.update`.
          refresh_interval (int): Minimal delay between two successive calls of
            the `refresh` function in milliseconds.  If None, refresh is called
            repeatedly during UI refreshes.  If zero, refresh will be called
            just once.
          width (int): Field width as a number of characters.  Add 4 characters
            if the field is using an icon.
          icon_position: Position to be used for placement of an icon if the
            field status is set to contain an icon.  It may be one of class
            constants `ICON_LEFT` or `ICON_RIGHT`.
          on_click: Function called with no arguments when user clicks the
            status bar field.

        """
        assert isinstance(id, basestring), id
        assert label is None or isinstance(label, basestring), label
        assert refresh is None or callable(refresh), refresh
        assert refresh_interval is None or isinstance(refresh_interval, int), refresh_interval
        assert width is None or isinstance(width, int) and width >= 0
        assert icon_position in (self.ICON_LEFT, self.ICON_RIGHT), icon_position
        assert on_click is None or callable(on_click), on_click
        self._id = id
        self._label = label
        self._refresh = refresh
        self._refresh_interval = refresh_interval
        self._width = width
        self._icon_position = icon_position
        self._on_click = on_click

    def id(self):
        return self._id

    def label(self):
        return self._label

    def refresh(self):
        return self._refresh

    def refresh_interval(self):
        return self._refresh_interval

    def width(self):
        return self._width

    def icon_position(self):
        return self._icon_position

    def on_click(self):
        return self._on_click


class SpecificationBase(object):
    """Base class for specification classes which may be retrieved through resolver."""

    def __init__(self):
        # Needed here because of some magic used inside the resolver...
        pass


class SharedParams(object):
    """Specification of a set of shared parameters accessed through a data object.

    Shared parameters provide a way to share global and user specific values
    between the database and the application code.  Once defined in
    `Application.params`, they may be accessed through
    `app.param.name.parameter`, where `app` is imported from `pytis.form`,
    `name` corresponds to the first constructor argument of this class and
    `parameter` is the column name present in the data object defined by
    `spec_name` constructor argument.

    So one `SharedParams` instance defines one data object from which the shared
    parameters are read and to which they may be written.  It is assumed that
    this data object always returns just one row.

    Setting a value (assigning to it) automatically propagates the change into
    the database and also database changes should be reflected in the
    application through automatic update on DB change notifications.

    """
    def __init__(self, name, spec_name, condition=None):
        """Initialize the instance.

        Arguments:
          name (str): Name used to access this set of shared parameters under
            `app.param` as `app.param.name`.  Must be a valid Python identifier.
            See the class docstring for more details.
          spec_name (str): The resolver name of the specification defining the
            data object holding the configuration parameter values in its
            columns.
          condition: Additional condition restricting the selection of the
            configuration table row as a `pytis.data.Operator` instance or None
            if no additional condition is necessary.  The configuration data
            object must return exactly one row when its `select` is called
            with given condition (even if None).

        """
        self._name = name
        self._spec_name = spec_name
        self._condition = condition

    def name(self):
        """Return the name given to the constructor."""
        return self._name

    def spec_name(self):
        """Return the `spec_name` given to the constructor."""
        return self._spec_name

    def condition(self):
        """Return the condition given to the constructor."""
        return self._condition


class Menu(object):
    """Menu specification."""

    RECENT_FORMS_MENU = 'recent-forms-menu'
    WINDOW_MENU = 'window-menu'  # Deprecated.

    def __init__(self, title, items, id=None, autoindex=True):
        """Initialize the instance.

        Arguments:
          title (str): Menu title.
          items: Sequence of menu items as `Menu`, `MenuItem` and
            `MenuSeparator` instances.
          id (str): Menu identifier used to recognize menus with specific
            dynamic behavior managed by the application.  Available menu
            identifiers are defined as constants of this class.
          autoindex (bool): Allow automatic keyboard access index numbers on
            this menu.

        """
        assert isinstance(title, basestring), title
        assert isinstance(items, (tuple, list)), items
        assert id is None or isinstance(id, basestring), id
        assert isinstance(autoindex, bool), autoindex
        if __debug__:
            for item in items:
                # Empty tuple is possible for items like 'RECENT_FORMS_MENU' by generating help
                assert isinstance(item, (Menu, MenuItem, MenuSeparator)) or item == (), item
        self._title = title
        self._items = tuple(items)
        self._id = id
        self._autoindex = autoindex

    @property
    def title(self):
        return self._title

    @property
    def items(self):
        return self._items

    @property
    def id(self):
        return self._id

    @property
    def autoindex(self):
        return self._autoindex


class Command(object):
    """Generic support for definition and handling of user interface commands.

    Commands are defined by classes.  A class derived from `CommandHandler` can
    define its own commands as instance methods decorated by `@Command.define`.
    Such method may be used to create `Command` instances.

    Example:

    >>> class Form(CommandHandler):
    ...
    ...     @Command.define
    ...     def select_row(self, position):
    ...         # Do something...
    ...         return position
    ...
    >>> command = Command(Form.select_row, 3)
    >>> command
    <Command Form.select_row(3)>
    >>> command.name
    'Form.select_row'
    >>> command.definer is Form
    True
    >>> command.method == Form.select_row  # Using "is" instead of == fails on Python 2.
    True
    >>> command.args
    {'position': 3}

    `Command` instances created on unbound methods (referred through their
    class) are unbound commands, command instances created on bound methods
    (referred through a particular instance) are bound commands.  The command in
    the previous example was unbound.

    Note: The command method is actually always an instance method, so unbound
    commands still need to find their instance in order to be invoked, but more
    on that later.  The difference is only that bound commands know their
    instance in advance.

    Bound command example:

    >>> form = Form()
    >>> command = Command(form.select_row, position=5)
    >>> command
    <Command Form.select_row(position=5) bound to <pytis.presentation.spec.Form object at 0x...>>
    >>> command.definer is Form
    True
    >>> command.handler is form
    True
    >>> command.invoke()
    5

    Bound commands can also be created from unbound commands using `bind`:

    >>> unbound_command = Command(Form.select_row, 7)
    >>> unbound_command
    <Command Form.select_row(7)>
    >>> command = unbound_command.bind(form)
    >>> command
    <Command Form.select_row(7) bound to <pytis.presentation.spec.Form object at 0x...>>
    >>> command.handler is form
    True
    >>> command.invoke()
    7

    Unbound commands need cooperation of their defining class (`CommandHandler`
    subclass) to find their handling instance by implementing the method
    `command_handler_instance`.  In the application this is typically the
    currently active component, which handles all compatible unbound commands.
    The example below tracks the active instances and uses them in
    `command_handler_instance`:

    >>> class Greeter(CommandHandler):
    ...     _active_instance = None
    ...
    ...     def __init__(self, name):
    ...         self._name = name
    ...
    ...     def activate(self):
    ...         Greeter._active_instance = self
    ...
    ...     @classmethod
    ...     def command_handler_instance(cls):
    ...         return Greeter._active_instance
    ...
    ...     @Command.define
    ...     def greet(self, greeting='Hello'):
    ...         return '{}, my name is {}.'.format(greeting, self._name)

    >>> command = Command(Greeter.greet, 'Hi')
    >>> command.enabled  # There is no active greeter.
    False

    Invocation of a disabled command is skipped and returns None.

    >>> command.invoke() is None
    True

    >>> g1 = Greeter('Peter')
    >>> g1.activate()
    >>> command.enabled
    True
    >>> command.handler == g1
    True
    >>> command.invoke()
    'Hi, my name is Peter.'
    >>> g2 = Greeter('Bob')
    >>> g2.activate()
    >>> command.handler == g2
    True
    >>> command.enabled
    True
    >>> command.invoke()
    'Hi, my name is Bob.'

    Regardless of the active instance, bound command is invoked on its own
    instance:

    >>> Command(g1.greet).invoke()
    'Hello, my name is Peter.'

    Command availability (returned by the property `enabled`) is in the first
    place determined by availability of an instance to invoke the command on. In
    addition it can be limited by defining the instance method `_can_<name>`,
    where `<name>` is the command method name, which accepts the same arguments
    as the command method.

    >>> class MorningGreeter(Greeter):
    ...     def _can_greet(self, greeting):
    ...         return 'morning' in greeting.lower()

    >>> g3 = MorningGreeter('Marry')
    >>> g3.activate()
    >>> morning_greeting = Command(Greeter.greet, 'Good morning')
    >>> morning_greeting.enabled
    True
    >>> morning_greeting.invoke()
    'Good morning, my name is Marry.'
    >>> evening_greeting = Command(Greeter.greet, 'Good evening')
    >>> evening_greeting.enabled
    False
    >>> evening_greeting.invoke() is None
    True

    But instances of the previous classes can still greet happily (they don't
    have the `_enabled_*` method).

    >>> g1.activate()
    >>> evening_greeting.enabled
    True
    >>> evening_greeting.invoke()
    'Good evening, my name is Peter.'

    Commands are considered equal if they call the same method with the same
    arguments and are both unbound or bound to the same instance.

    >>> Command(Greeter.greet, 'Hi') == Command(Greeter.greet, 'Hi')
    True
    >>> Command(g1.greet, 'Hi') == Command(g1.greet, 'Hi')
    True
    >>> Command(Greeter.greet, 'Hi') == Command(Greeter.greet, 'Hello')
    False
    >>> Command(g1.greet, 'Hi') == Command(g2.greet, 'Hi')
    False
    >>> g1.activate()
    >>> Command(Greeter.greet, 'Hi') == Command(g1.greet, 'Hi')
    True
    >>> Command(Greeter.greet, 'Hi') == Command(g2.greet, 'Hi')
    False

    """
    def __init__(self, method, *args, **kwargs):
        """Initialize the instance.

        Arguments:
          method: Command method callable as an unbound class method (to create
            an unbound command) or instance method (to create a bound command).
            In any case the method must be defined by a class derived from
            `CommandHandler` and must be decorated by `Command.define`.  See the
            class docstring for more information.
          *args: Positional arguments to pass to the method on command
            invocation.
          **kwargs: Keyword arguments to pass to the method on command
            invocation.

        """
        assert callable(method), method
        assert hasattr(method, 'command_defining_class'), \
            "{} was not decorated by 'Command.define()'.".format(method)
        assert method.command_defining_class is not None, \
            "{} is not a 'CommandHandler' subclass method.".format(method)
        self._method = method
        self._args = args
        self._kwargs = kwargs or {}
        # Beware: In Py3, __self__ is not present for unbound methods, in Py2 it is None.
        self._handler = getattr(method, '__self__', None)

    def __str__(self):
        args = ([repr(a) for a in self._args] +
                ['{}={}'.format(k, v) for k, v in self._kwargs.items()])
        return "<{} {}({}){}>".format(
            self.__class__.__name__,
            self.name,
            ', '.join(args),
            ' bound to {}'.format(self._handler) if self._handler else '',
        )

    def __repr__(self):
        return str(self)

    def __eq__(self, other):
        return (isinstance(other, self.__class__) and
                self.definer == other.definer and
                self.handler == other.handler and
                self.method.__name__ == other.method.__name__ and
                self.args == other.args)

    def __ne__(self, other):
        return not self == other

    @classmethod
    def define(cls, method):
        """Define given method as a command handling method.

        Methods passed to the `Command` constructor must belong to a class
        derived from `CommandHandler` and must be decorated by this decorator.
        See `Command` docstring for more details.

        """
        # This attribute will be asigned a real value automatically in
        # CommandHandlerMetaClass.__init__().  Here we just mark the methods
        # which need to be assigned.
        method.command_defining_class = None
        return method

    @property
    def definer(self):
        """Return the class defining the command."""
        return self._method.command_defining_class

    @property
    def name(self):
        """Return the command name as a string."""
        return '{}.{}'.format(self.definer.__name__, self._method.__name__)

    @property
    def method(self):
        """Return the command method as passed to the constructor."""
        return self._method

    @property
    def args(self):
        """Return all arguments of this command as a dictionary.

        Arguments passed to the constructor as positional are mapped to
        corresponding argument names by inspecting the command method
        definition, so whether the arguments are passed as positional or keyword
        can't be distinguished.

        When the command method accepts variable positional arguments, such as
        `*args`, these arguments will appear in the returned dictionary as a
        tuple keyed by the argument name including the initial `*`.

        >>> class Greeter(CommandHandler):
        ...     @Command.define
        ...     def greet(self, name, polite=True, shout=False, greeting='Hello'):
        ...         result = '{}, {}.'.format(greeting, name)
        ...         if polite:
        ...             result += ' How are you?'
        ...         if shout:
        ...             result = result.upper()
        ...         return result
        ...
        ...     @Command.define
        ...     def greet_people(self, greeting, *names, **kwargs):
        ...         people = ', '.join(names[:-1]) + (' and ' if len(names) > 1 else '') + names[-1]
        ...         return self.greet(people, greeting=greeting, **kwargs)
        ...

        >>> g = Greeter()
        >>> Command(g.greet, 'Peter').args
        {'name': 'Peter'}
        >>> command = Command(g.greet, 'Peter', True, True)
        >>> command.args == {'name': 'Peter', 'polite': True, 'shout': True}
        True
        >>> command.invoke()
        'HELLO, PETER. HOW ARE YOU?'
        >>> command = Command(g.greet, 'Bob', shout=False)
        >>> command.args == {'name': 'Bob', 'shout': False}
        True
        >>> command.invoke()
        'Hello, Bob. How are you?'
        >>> command = Command(g.greet_people, 'Hi', 'Peter', 'Ann', polite=False)
        >>> command.args == {'greeting': 'Hi', '*names': ('Peter', 'Ann'), 'polite': False}
        True
        >>> command.invoke()
        'Hi, Peter and Ann.'

        """
        # TODO NOPY2: Transform the doctests with dictionaries.  Instead of
        # comparison move the dict to the second line (expected output).
        # This does not work in Python 2 due to non-deterministic key ordering.
        named_positionals = [(k, v) for k, v in zip(argument_names(self._method), self._args)]
        if len(named_positionals) < len(self._args):
            names = argument_names(self._method, var_positional=True)
            name = names[-1] if names[-1].startswith('*') else '*args'
            named_positionals.append((name, self._args[len(named_positionals):]))
        return dict(named_positionals, **self._kwargs)

    def bind(self, handler):
        """Return a new instance of this command bound to given handler instance.

        Unless the command is bound to a particular handler instance, the
        instance will be obtained from the defining class of the handler method
        (passed to the constructor) using its `command_handler_instance` class
        method.

        """
        assert isinstance(handler, CommandHandler), handler
        assert isinstance(handler, self.definer), (handler, self.definer)
        return self.__class__(getattr(handler, self._method.__name__),
                              *self._args, **self._kwargs)

    @property
    def handler(self):
        """Return the corresponding command handler instance.

        The command is either statically bound to a particular `CommandHandler`
        instance (if the method passed to the constructor was a bound instance
        method) or the instance is determined in runtime (if the method passed
        to the constructor was unbound).

        """
        if self._handler:
            handler = self._handler
        else:
            handler = self.definer.command_handler_instance()
        return handler

    @property
    def enabled(self):
        """Return True if the command is enabled with its arguments."""
        handler = self.handler
        if handler and handler.command_enabled(self):
            return True
        else:
            return False

    def invoke(self):
        """Invoke the command if enabled.

        Invokes the command method on command handler instance, passing it all
        positional and keyword arguments from the constructor.

        Availability of the command is first checked using the `enabled`
        property and if it returns True, the method is invoked and its return
        value is returned.  If the command is not enabled, None is returned.

        """
        handler = self.handler
        cmdstr = str(self)
        if not self._handler:
            # Bound commands (self._handler defined) already contain
            # handler info in their str representation.
            cmdstr += ' on ' + str(handler)
        if self.enabled:
            log(EVENT, "Invoking command:", cmdstr)
            return handler.invoke_command(self)
        else:
            log(EVENT, "Command disabled:", cmdstr)
            return None


class CommandHandlerMetaClass(type):
    """Metaclass assigning the defining class to each command handling method."""
    def __init__(cls, name, bases, dict):
        for name, attr in cls.__dict__.items():
            if hasattr(attr, 'command_defining_class'):
                attr.command_defining_class = cls


class CommandHandler(with_metaclass(CommandHandlerMetaClass, object)):
    """Mix-in class for objects capable of handling user commands.

    This class adds the ability to define user commands and process them.

    Classes derived from this class are capable of handling user commands
    defined using the `Command` class.  Commands are defined by command handler
    classes (classes derived from `CommandHandler`) and handled by their
    instances.  To locate the handler instance, the derived classes must
    implement the method `command_handler_instance`.  The handler instance is
    then queried for availability of the particular command using the
    `command_enabled` instance method and if the command is available, it is
    invoked on the instance using the `invoke_command` instance method.

    """

    @classmethod
    def command_handler_instance(cls):
        """Find the `CommandHandler` instance capable of handling commands.

        Commands are either bound to a particular command handler instance or
        the instance must be looked up.  The lookup is performed by calling this
        method on the class that defines given command.

        Each class derived from `CommandHandler` must define this method and
        return an instance of itself which is currently active to process its
        commands or None if no such instance is active in the application.

        """
        raise pytis.util.ProgramError("This method must be overriden in a derived class.")

    def command_enabled(self, command):
        """Return true if given command is enabled (can be invoked).

        The commands which are not compatible with this `CommandHandler`
        instance are automatically inactive (compatible handler is of the same
        class or its descendant as the command defining class).  For compatible
        handlers, command availability is further determined by calling the
        handler's method `_can_<command-name>` matching the command name. If
        that method returns True or if no such method is defined, True is
        returned.

        """
        if isinstance(self, command.definer):
            method = getattr(self, '_can_' + command.method.__name__, None)
            if method:
                enabled = self._call_command_method(command, method)
                if not isinstance(enabled, bool):
                    log(OPERATIONAL, "Invalid return value:", (method, enabled))
                    enabled = bool(enabled)
                return enabled
            else:
                return True
        else:
            return False

    def invoke_command(self, command):
        """Invoke given command.

        Returns:
          The return value of the command handler method.

        """
        # Note, we need the corresponding instance method of the
        # handler instance, not the class method of the command
        # definer class.  The handler may also be a derived class
        # which overrides the method!
        method = getattr(self, command.method.__name__)
        return self._call_command_method(command, method)

    def _call_command_method(self, command, method):
        return method(*command._args, **command._kwargs)


class MenuItem(object):
    """Menu item specification."""

    def __init__(self, title, command, state=None, help=None, hotkey=None, icon=None):
        """Initialize the instance.

        Arguments:
          title (str): Menu item title, non-empty string.
          command: Defines the command invoked when this menu item is activated
            as a `Command` instance.
          state: Function (called without arguments) that returns True/False
            depending on whether this item is in the 'on' or 'off' state.
          help (str): String describing the menu item's action in more detail,
            but still not longer than one line.  May be displayed for example in
            status line or as a tooltip.
          hotkey: String or a sequence of strings defining the shortcut to
            invoke this menu item from keyboard.  The form of the specification
            is described in the `command` module.
          icon (str): Explicit icon for this menu item.  Must be a valid
            argument of function `get_icon`.  If not defined, default command
            icon may be used if defined by pytis.

        """
        assert isinstance(command, Command), command
        assert isinstance(title, basestring), title
        assert help is None or isinstance(help, basestring), help
        assert hotkey is None or isinstance(hotkey, (basestring, tuple, list)), hotkey
        assert icon is None or isinstance(icon, basestring), icon
        assert state is None or callable(state), state
        if isinstance(hotkey, basestring):
            hotkey = (hotkey,)
        elif isinstance(hotkey, list):
            hotkey = tuple(hotkey)
        self._title = title
        self._command = command
        self._help = help
        self._hotkey = hotkey
        self._icon = icon
        self._state = state

    @property
    def title(self):
        return self._title

    @property
    def command(self):
        return self._command

    @property
    def state(self):
        return self._state

    @property
    def help(self):
        return self._help

    @property
    def hotkey(self):
        return self._hotkey

    @property
    def icon(self):
        return self._icon


class MenuSeparator(object):
    pass


def merge_menus(*menus):
    """Return the union of given menus.

    Arguments:
      menus: Sequences of menu items (`Menu`, `MenuItem` and `MenuSeparator`
        instances), such as the results of `Application.menu()`.

    Submenus of the same title (ignoring the '&' marking the keyboard
    accelerator) are merged recursively and menu items of the same title and
    command are included only once, all in the order of their first occurrence.
    Repeated separators and separators at the beginning or end of a menu are
    omitted.  Useful for `Application.help_menu()` of applications with menus
    varying by user.

    Returns a tuple of menu items.

    """
    def key(item):
        return item.title.replace('&', '')
    result = []
    for menu in menus:
        for item in menu:
            if isinstance(item, Menu):
                index = [i for i, x in enumerate(result)
                         if isinstance(x, Menu) and key(x) == key(item)]
                if index:
                    existing = result[index[0]]
                    result[index[0]] = Menu(existing.title, merge_menus(existing.items, item.items),
                                            id=existing.id, autoindex=existing.autoindex)
                    continue
                item = Menu(item.title, merge_menus(item.items), id=item.id,
                            autoindex=item.autoindex)
            elif isinstance(item, MenuItem):
                if any(isinstance(x, MenuItem) and key(x) == key(item) and x.command == item.command
                       for x in result):
                    continue
            elif isinstance(item, MenuSeparator):
                if not result or isinstance(result[-1], MenuSeparator):
                    continue
            result.append(item)
    while result and isinstance(result[-1], MenuSeparator):
        result.pop()
    return tuple(result)


class CheckListItem(object):
    """Checkable item of the dialog displayed by 'pytis.api.app.checklist()'.

    The item consists of one or more values displayed in the dialog (one value
    per dialog column), the initial state of its checkbox and the information
    whether the user is allowed to change this state.

    """

    def __init__(self, *values, **kwargs):
        """Initialize the instance.

        Arguments:
          values: Displayed values of the item as positional arguments.  The
            number of values must match the number of columns of the dialog
            (just one value when the dialog has no columns).  The values are
            converted to strings for display.
          checked (bool): Initial state of the item's checkbox.
          enabled (bool): If False, the item is displayed, but the user is not
            able to change the state of its checkbox.  Use for items which can
            not be processed, but should still be visible, typically together
            with another column describing the reason.

        """
        checked = kwargs.pop('checked', False)
        enabled = kwargs.pop('enabled', True)
        assert isinstance(checked, bool), checked
        assert isinstance(enabled, bool), enabled
        assert not kwargs, ("Extra initialization arguments", tuple(kwargs.keys()))
        self._values = values
        self._checked = checked
        self._enabled = enabled

    @property
    def values(self):
        return self._values

    @property
    def checked(self):
        return self._checked

    @property
    def enabled(self):
        return self._enabled


class Application(SpecificationBase):
    """Specification of a Pytis application.

    Derive this class within your application's specification modules under the
    name 'Application' and override its methods and attributes described below
    to customize the application's look and behavior.

    Custom DMP commands may be used in menu items using string identifiers. For
    all such identifiers, the derived class must also define a method named as
    this identifier with a prefix `cmd_`.  This method, when called with no
    arguments, must return the `pytis.presentation.Command` instance. For
    example when command identifier is 'my_form', the application must define a
    method named `cmd_my_form`.

    """

    def init(self):
        """Run custom application initialization code before startup forms are opened.

        This code is run before any forms are opened.  Use `post_init` for
        initialization after all automatically started forms are opened.

        """
        pass

    def post_init(self):
        """Run custom application initialization code after startup forms are opened.

        This code is run after all startup forms are opened.  Use `init` for
        initialization before any automatically started forms are opened.

        """
        pass

    def login_hook(self, success):
        """Run custom code after login attempt.

        The boolean argument indicates login success (True when login was
        successful, False otherwise).

        The method may be called several times during application startup as
        long as the login attempts are unsuccessful (with one or none final
        successful call).

        """

    def params(self):
        """Return a sequence of `pytis.presentation.SharedParams` instances.

        Shared parameters provide a way to share global and user specific values
        between the database and the application code.  Once defined here, they
        may be accessed through `pytis.form.app.param.namespace.parameter`.

        Each `pytis.presentation.SharedParams` instance defines one namespace of
        application specific shared parameters.  See its docstring for more
        info.

        """
        return ()

    def resource_path(self):
        """Return a sequence of application specific resource directory names.

        Resources, such as style sheets or images referred from the contents
        displayed through the built in browser, are searched in these
        directories.  They are searched after the directories given by the
        configuration option 'resource_path' and before Pytis and LCG built-in
        resource directories (see `pytis.util.resource_dirs()`).

        """
        return ()

    def stylesheets(self):
        """Return a sequence of application specific style sheet file names.

        These style sheets are used for contents displayed through the built in
        browser in addition to (after) the style sheets given by the
        configuration option 'stylesheets' (see
        `pytis.util.default_stylesheets()`).  The files are searched in
        resource directories (see `resource_path()`).

        """
        return ()

    def menu(self):
        """Return the application's main menu as a sequence of `Menu` instances."""
        return ()

    def help_menu(self):
        """Return the menu described by the help generated by 'python -m pytis.help'.

        The help exported to Markdown files and the check of the references in
        the help texts cover the specifications reachable from this menu.
        Applications with menus varying by user (such as by user roles) may
        return the union of all the variants (see `merge_menus()`), so that the
        help covers all their functions.  The help browser of a running
        application always describes the menu of the current user.

        Returns the result of `menu()` by default.

        """
        return self.menu()

    def styles(self):
        """Return the styles shared within the application to be described in the help.

        Returns a sequence of `Style` instances with a label and a description
        (see `Style`), typically the styles used consistently in different
        views to highlight the records of the same meaning (such as inactive
        records).  The help of the application lists them with their samples
        and the help of a view refers to them when its style rules use them.

        Returns an empty sequence by default.

        """
        return ()

    def keymap(self):
        """Return the sequence of custom keyboard shortcuts as (KEY, COMMAND) pairs.

        See the docstring of `pytis.form.Keymap.define_key` for description of
        the items of the sequence.  COMMAND may be a tuple (COMMAND, ARGS) when
        arguments need to be passed.

        """
        return ()

    def status_fields(self):
        """Return status bar fields as a list of `StatusField` instances.

        The application's main window status bar will be created according to
        this specification.  By default, the following fields are returned:

        - message: Displays various non-interactive messages
          set by `app.echo`.
        - list-position: Displays the current position in the list of
          records (such as 3/168) when a list form is active.
        - user: Displays the current DB username and DB name and host in
          the tooltip.
        - remote-status: Displays the current status of remote
          communication.

        Derived application can extend, reorder or redefine the fields as
        needed.

        """
        import pytis.form
        return pytis.form.app.status_fields()


class HelpProc(object):
    """Special class to mark procedures allowed to be called from pytis help.

    Don't use directly, just mark the procedure using the `help_proc` decorator.

    """
    def __init__(self, func):
        self._func = func

    def __call__(self, **kwargs):
        import pytis.form
        action = 'proc/%s/%s/' % (self._func.__name__, self._func.__module__)
        if not pytis.form.app.action_has_access(action):
            app.error(_(u"You don't have priviledges to invoke the action '%s'.\n"
                        u"Please contact the access rights administrator.") % (action,))
        else:
            self._func(**kwargs)


def help_proc(func):
    """Decorator to mark functions allowed to be run from Pytis help.

    Use this decorator on Python functions which are allowed to be called from
    within the Pytis help content using the link in the form:

    `[call:module_name.procedure_name?argument=value Link label]`

    Note that module_name is a full Python module name and not a specification
    name and thus it is not limited to Pytis resolver modules.  Thus help
    procedures can be located in any Python module, they just must be marked by
    this decorator.

    """
    return HelpProc(func)


class _SpecificationMetaclass(type):

    def __init__(cls, clsname, bases, clsdict):
        type.__init__(cls, clsname, bases, clsdict)
        cls._pytis_map_db_name_to_spec(clsdict)

    def _pytis_map_db_name_to_spec(cls, clsdict):
        db_table = clsdict.get('table')
        if db_table is None:
            return
        if ((not isinstance(db_table, type) or
             not issubclass(db_table, pytis.data.gensqlalchemy.SQLObject))):
            return
        Specification.add_specification_by_db_spec_name(db_table.__name__, cls)


class Specification(with_metaclass(_SpecificationMetaclass, SpecificationBase)):
    """Aggregate specification class that assembles specifications automatically.

    This class simplifies specification creation by defining its own rules for
    assembling both the presentation and data specification based solely on a
    single field specification and a few other attributes.

    Usage: Create a specification by deriving the view specification class from
    this class and overriding its public attributes. This makes it easier to
    create view variants using inheritance.

    Meaning of attributes: Some attributes are defined directly by this class
    and their meaning is documented in their docstrings. The class may also
    define attributes corresponding to the constructor arguments of `ViewSpec`.
    The default value of the `help` argument for `ViewSpec` is the docstring of
    the specification class.  Use the `help()` decorator instead when the text
    must be translatable (docstrings are not translated) or when the docstring
    is reserved for developer documentation.  The decorator takes precedence
    over the docstring as well as over the `help` attribute, which is still
    supported for backwards compatibility.  Unlike the attribute, the docstring
    and the decorator are not inherited, so a derived specification with
    neither of its own has no help (assign `__doc__ = Base.__doc__` to take
    over the docstring help of the base class).

    The attribute `description` (a brief description of the view) is
    deprecated.  It is still supported for backwards compatibility: when
    defined, it is prepended to the help as its first paragraph (or used as
    the help when the specification has no other help).  Write the
    description as the first paragraph of the help instead.

    Set the `public` attribute to True in specifications intended to be used for
    opening forms or running procedures in the user interface.

    """
    public = False
    """Flag indicating whether the specification may be used in interactive calls.

    Specifications can be either public or private. Public specifications can be
    used by forms and procedures run by the user. Private specifications are
    only available to internal procedures.

    Each specification should explicitly set this attribute to make the status
    of the specification clear. Set it to True iff the specification is public.

    Note: This attribute is currently ignored in web applications based on
    Wiking.

    """

    table = None
    """Database specification of the data table, view or function.

    It must be a subclass of `pytis.sqlalchemy.SQLObject`.

    For backward compatibility the value of this attribute may also be a string,
    the name of the database object. In such a case there is no database
    specification available and all fields must be defined explicitly, while
    database introspection is used to define some of their attributes.

    """

    key = None
    """Data object key column identifier as a string or a sequence of strings.

    A sequence may be used if the data object has a multi-column key. In any
    case, all named columns must exist in the `fields` specification. If `key`
    is not defined, the first column from `fields` is used.

    """

    fields = ()
    """Field specification as a sequence of `Field` instances.

    Default fields are created from the underlying database specification given
    by the `table` attribute. You can specify here additional (virtual) fields
    and add or override attributes of fields created from the database
    specification. All fields and attributes are merged together, with fields
    specified here taking precedence.

    May also be defined as a method of the same name.

    """

    arguments = None
    """Specification of all table arguments as a sequence of `Field` instances.

    Useful only when the table is actually a row-returning function; otherwise
    it must be None.

    May also be defined as a method of the same name.

    """

    argument_provider = None
    """Function generating database table function arguments.

    It is a function of a single argument returning a dictionary mapping
    database function argument names (strings) to `pytis.data.Value` instances.
    If it is None, no arguments are provided. If it returns None, the select
    should be cancelled. The function argument is the current dictionary of
    arguments; this is useful, e.g. when updating previously supplied arguments.

    This specification makes sense only for database table functions; it should
    be None for standard tables and views.

    """

    access_rights = None
    """Access rights for the view as an `AccessRights` instance.

    May also be defined as a method of the same name.

    """

    crypto_names = ()
    """Sequence of crypto names (strings) required by the table.

    Field crypto names are added to this sequence automatically. Explicitly
    setting other crypto names here is useful when the underlying database table
    is actually a view or a function performing decryption (and possibly also
    encryption) transparently, assuming the passwords for given crypto names are
    already provided.

    """

    condition = None
    """A hardcoded condition filtering data of the underlying data object.

    This condition is applied permanently and the user cannot switch it off or
    even know that it exists. It has the same effect as implementing the
    condition in the underlying data source. The value is a
    `pytis.data.Operator` instance.

    """

    distinct_on = None
    """Sequence of column names used to filter distinct rows of the underlying data object."""

    data_cls = pytis.data.DBDataDefault
    """Data class used to create the data object."""

    connection = None
    """Name of the database connection to use.

    If None, the default database connection is used. Otherwise the value is a
    string identifier of connection options defined in the `dbconnections`
    configuration option.

    """

    bindings = {}
    """Specification of bindings for use in dual forms.

    A dictionary where the key is the name of the side form specification and
    the value is a `BindingSpec` instance describing how the current view is
    connected to the given side form in a dual form.

    May also be defined as a method of the same name.

    """

    cb = CodebookSpec()
    """`CodebookSpec` instance defining properties of the view when used as a codebook.

    May also be defined as a method of the same name.

    """

    sorting = None
    """Default sorting specification.

    May also be defined as a method of the same name.

    """

    prints = None
    """A sequence of print specifications as pairs (TITLE, NAME)."""

    folding = None
    """Initial folding state as a `Folding` instance.

    None means use the standard folding.

    Obviously useful only in foldable forms.

    """

    ro_select = True
    """If true, database select operations are set to read-only if possible.

    This reduces load on the database server and avoids various problems. It
    does not work if the underlying database object performs write operations,
    e.g. creates temporary tables; in such cases this property must be set to
    False.

    """

    data = None
    """MemData object initial data rows.

    May contain initial data for a MemData data object as a sequence of
    `pytis.data.Row` instances or a sequence of tuples of internal Python
    values. In the latter case the values appear in the order of `columns` and
    must match their types (`TypeError` is raised if not).

    """

    _specifications_by_db_spec_name = {}
    _access_rights = None

    class _Fields(list):
        """Wrapper around a field list.

        Behaves like a normal field list but adds helper methods for retrieving,
        setting, removing and modifying fields.

        """

        def get(self, id_):
            """Return the field with given id from the field list.

            Arguments:
              id_ (str): Id of the field.

            Raises:
              `KeyError`: If no such field exists.

            """
            for f in self:
                if f.id() == id_:
                    return f
            raise KeyError(id_)

        def set(self, id_, field):
            """Replace the field with given id by field in the field list.

            Arguments:
              id_ (str): Id of the replaced field.
              field: New field to be put at the given position as a `Field`
                instance.

            Raises:
              `KeyError`: If no such field exists.

            """
            for i in range(len(self)):
                if self[i].id() == id_:
                    self[i] = field
                    return field
            raise KeyError(id_)

        def _modify(self, field_ids, **properties):
            for id_ in field_ids:
                property_field = Field(id_, **properties)
                self.set(id_, self.get(id_).clone(property_field))

        def modify(self, field_id, **properties):
            """Modify properties of the field identified by `field_id`.

            Arguments:
              field_id (str): Id of the field to modify.
              **properties: Mapping of property names (strings) to their values.

            Raises:
              `KeyError`: If field_id is not found.

            """
            self._modify((field_id,), **properties)

        def modify_many(self, field_ids, **properties):
            """Modify properties of the fields identified by `field_ids`.

            Arguments:
              field_ids: Sequence of field ids (strings) to modify.
              **properties: Mapping of property names (strings) to their values.

            Raises:
              `KeyError`: If any of the field_ids is not found.

            """
            self._modify(field_ids, **properties)

        def modify_except(self, field_ids, **properties):
            """Modify properties of all fields except those with given `field_ids`.

            Arguments:
              field_ids: Sequence of field ids (strings) to exclude from
                modification.
              **properties: Mapping of property names (strings) to their values.

            If you want to modify properties of all fields, pass an empty
            sequence as `field_ids`.

            """
            field_ids_to_modify = set([f.id() for f in self]) - set(field_ids)
            self._modify(field_ids_to_modify, **properties)

        def set_property(self, property_, **settings):
            """Set the field property named `property_` on several fields.

            Arguments:
              property_ (str): Name of the field property to set.
              **settings: Mapping of field ids (strings) to property values.

            Raises:
              `KeyError`: If any of the field ids is not found.

            """
            for id_, value in settings.items():
                self._modify((id_,), **{property_: value})

        def override(self, *fields):
            """Override the fields bound to the same database columns by `fields`.

            Arguments:
              *fields: `Field` instances.  Each of them replaces the field
                bound to the same database column (see `Field.dbcolumn()`).
                The replacement keeps the attributes of the replaced field,
                which are not given by the overriding field (see
                `Field.clone()`).  The identifier of the overriding field is
                used, so it may differ from the database column (passed as
                `dbcolumn` in this case).

            Use this method instead of `modify()` when the overriding field is
            created by a function or by a constructor of a `Field` subclass
            computing some of its attributes, or when its identifier differs
            from the database column.

            Raises:
              `KeyError`: If no field is bound to the database column of any
                of `fields`.

            """
            for field in fields:
                dbcolumn = field.dbcolumn()
                for i, f in enumerate(self):
                    if not f.virtual() and f.dbcolumn() == dbcolumn:
                        self[i] = f.clone(field)
                        break
                else:
                    raise KeyError(dbcolumn)

        def exclude(self, field_ids):
            """Remove fields with ids in `field_ids` from the list.

            Arguments:
              field_ids: Sequence of field ids (strings) identifying fields to
                remove.

            Raises:
              `KeyError`: If any of the field ids is not found.

            """
            fields_to_remove = [self.get(id_) for id_ in field_ids]
            for f in fields_to_remove:
                self.remove(f)

        def __add__(self, other):
            return self.__class__(list(self) + list(other))

    @staticmethod
    def _init_access_rights(connection_data):
        """Read access rights of data specifications from the database.

        Arguments:
          connection_data: `pytis.data.DBConnection` instance.

        This is actually a public method, but pytis doesn't allow its name to
        start with anything other than an underscore.

        """
        # Read in and check roles
        try:
            roles_data = pytis.data.dbtable('ev_pytis_user_roles', ('roleid',), connection_data)
            roles = roles_data.select()
            roles_data.close()
        except pytis.data.DBException:
            return
        if roles == 0:
            Specification._access_rights = 'nonuser'
            return
        access_rights = {}
        # Assign computed user rights
        S = pytis.data.String()
        rights_data = pytis.data.dbtable('pytis_view_user_rights',
                                         (('shortname', S,), ('rights', S,), ('columns', S,),),
                                         connection_data, arguments=())

        def process(row):
            shortname, rights_string, columns_string = \
                row[0].value(), row[1].value(), row[2].value()
            if columns_string:
                columns = columns_string.split(' ')
            else:
                # This trick sets default permissions without adding them to
                # column-specific permissions in AccessRights
                columns = ['__pytis_magic_column']
            shortname_rights = access_rights.get(shortname)
            if shortname_rights is None:
                shortname_rights = access_rights[shortname] = {}
            if rights_string:
                rights = [r.upper() for r in rights_string.split(' ') if r != 'show']
                if '*' in rights:
                    rights.remove('*')
                    for r in pytis.data.Permission.all_permissions():
                        if r not in rights:
                            rights.append(r)
            else:
                rights = []
            for c in columns:
                if c == '__pytis_magic_column':
                    shortname_rights[False] = rights
                else:
                    shortname_rights[c] = rights
        rights_data.select_map(process)

        # Transform access rights specifications to AccessRights instances
        def process(column, permissions):
            return (column, (None,) + tuple(permissions),)
        for shortname, rights in access_rights.items():
            access_rights_spec = [process(column, permissions)
                                  for column, permissions in rights.items()]
            access_rights[shortname] = pytis.data.AccessRights(*access_rights_spec)
        # Forbid actions without any rights for the current user
        actions_data = pytis.data.dbtable('e_pytis_action_rights',
                                          ('shortname', 'system', 'status',),
                                          connection_data)
        condition = pytis.data.AND(pytis.data.EQ('system',
                                                 pytis.data.Value(pytis.data.Boolean(), True)),
                                   pytis.data.LE('status',
                                                 pytis.data.Value(pytis.data.Integer(), 0)))
        for value in actions_data.distinct('shortname', condition=condition):
            shortname = value.value()
            if shortname not in access_rights:
                access_rights[shortname] = pytis.data.AccessRights()
        # That's all
        Specification._access_rights = access_rights

    def __init__(self):
        for attr in ('fields', 'arguments', 'crypto_names', 'access_rights', 'condition',
                     'distinct_on', 'bindings', 'cb', 'check', 'sorting', 'profiles', 'filters',
                     'folding', 'query_fields', 'ro_select',):
            if hasattr(self, attr):
                value = getattr(self, attr)
                if callable(value) and len(argument_names(value)) == 0:
                    setattr(self, attr, value())
        assert isinstance(self.fields, (list, tuple)), self.fields
        assert self.arguments is None or isinstance(self.arguments, (list, tuple))
        self._view_spec_kwargs = {'help': self.__class__.__doc__}
        for attr in ('title', 'singular', 'layout', 'list_layout', 'columns',
                     'actions', 'sorting', 'grouping', 'group_heading', 'check', 'cleanup',
                     'on_new_record', 'on_copy_record', 'on_edit_record', 'on_delete_record',
                     'redirect', 'focus_field', 'help', 'row_style', 'row_styles',
                     'profiles', 'filters', 'default_filter',
                     'aggregations', 'grouping_functions', 'aggregated_views',
                     'orientation', 'folding',
                     'arguments', 'argument_provider', 'condition_provider',
                     'query_fields', 'referer', 'spec_name', 'public'):
            if hasattr(self, attr):
                value = getattr(self, attr)
                if callable(value) and attr in ('layout', 'list_layout', 'actions',
                                                'columns', 'grouping', 'row_styles'):
                    value = value()
                self._view_spec_kwargs[attr] = value
        if '_pytis_help' in self.__class__.__dict__:
            # Defined by the help() decorator, which (like the docstring) is not inherited.
            self._view_spec_kwargs['help'] = self.__class__._pytis_help
        description = getattr(self, 'description', None)
        if description:
            # The deprecated attribute 'description' is the first paragraph of the help.
            import lcg
            help_text = self._view_spec_kwargs['help']
            self._view_spec_kwargs['help'] = (lcg.concat(description, help_text, separator='\n\n')
                                              if help_text else description)
        if isinstance(self.bindings, (tuple, list)):
            # Only pass new style bindings to ViewSpec; old style bindings are accessed through the
            # 'binding_spec' resolver function.
            self._view_spec_kwargs['bindings'] = self.bindings
        else:
            assert isinstance(self.bindings, dict)
        table = self.table
        fields = self.fields
        if callable(fields):
            fields = fields()
        if table is not None and not isinstance(table, basestring):
            fields = self._init_from_db_fields(table, fields)
            if issubclass(table, pytis.data.gensqlalchemy.SQLFunctional):
                self.arguments = [Field(a.id(), type=a.type())
                                  for a in table.arguments if not a.out()]
        if not isinstance(fields, self._Fields):
            fields = self._Fields(fields)
        self._customize_fields(fields)
        for field in fields:
            # We need to init virtual fields after _customize_fields() because
            # additional fields may be appended there.
            if field.virtual():
                kwargs = field.type_kwargs()
                if kwargs:
                    ftype = field.type()
                    if ftype is not None:
                        if not isinstance(ftype, pytis.data.Type):
                            if issubclass(ftype, pytis.data.Array):
                                ftype = ftype(inner_type=kwargs['inner_type'])
                            else:
                                ftype = ftype()
                        field.set_type(ftype.clone(ftype.__class__(**kwargs)))
        self._view_spec_kwargs['fields'] = fields
        self._fields = fields

    def _init_from_db_fields(self, table, fields):
        xfields = []
        xfields_map = {}
        self_spec_name = self._spec_name()
        i = 0
        for c in table.specification_fields():
            type_ = c.type()
            editable = not isinstance(type_, pytis.data.Serial)
            codebook = None
            ref = c.references()
            if ref is not None:
                if isinstance(ref, pytis.data.gensqlalchemy.Arguments):
                    args = ref.args()
                    assert len(args) > 0, ("Invalid reference", c,)
                    ref = args[0]
                try:
                    ref = ref.id  # make Reference from ColumnLookup if needed
                except Exception:
                    pass
                db_spec_name = ref.specification_name()
                codebook = self._codebook_by_db_spec_name(db_spec_name)
                if codebook == self_spec_name:
                    # We ignore self references here to avoid infinite
                    # recursion in the resolver.
                    codebook = None
            orig_sqla_column = c.original_column() # The sqlalchemy.sql.schema.Column instance.
            if orig_sqla_column is not None:
                # Get the corresponding pytis.data.gensqlalchemy.Column instance
                original_column = next((c for c in orig_sqla_column.table.specification_fields()
                                        if c.id() == orig_sqla_column.name), None)
            else:
                original_column = None
            default = c.default()
            if default is None and isinstance(type_, pytis.data.Serial):
                if isinstance(table, pytis.data.gensqlalchemy.SQLTable):
                    default = nextval('%s_%s_seq' % (table.pytis_name(real=True), c.id(),),
                                      connection_name=self.connection)
                elif orig_sqla_column is not None:
                    default = nextval('%s_%s_seq' % (orig_sqla_column.table.name,
                                                     orig_sqla_column.name),
                                      connection_name=self.connection)
            label = c.label()
            if label is None and original_column is not None:
                label = original_column.label()
            descr = c.doc()
            if descr is None and original_column is not None:
                descr = original_column.doc()
            f = Field(c.id(), label, type=type_, descr=descr, default=default,
                      editable=editable, codebook=codebook,
                      # not_null=type_.not_null(),
                      crypto_name=c.crypto_name())
            xfields.append(f)
            xfields_map[c.id()] = i
            i += 1
        for f in fields:
            n = xfields_map.get(f.dbcolumn())
            if f.virtual():
                if n is not None:
                    raise Exception("Virtual field collides with a database column", f.id())
                xfields.append(f)
            else:
                if n is None:
                    raise Exception("Field not present in the database specification", f.id())
                db_field = xfields[n]
                if not issubclass(f.__class__, db_field.__class__):
                    raise Exception("Field type incompatible with database specification", f.id())
                xfields[n] = result_field = db_field.clone(f)
                if f.codebook() is not None:
                    result_field.set_type(result_field.type())
        if __debug__:
            for f in xfields:
                assert f.type() is not None, ("Field type not specified", self, f.id(),)
        return xfields

    def _action_spec_name(self):
        spec_name = self.__class__.__name__
        if self.__class__.__module__:
            spec_name = self.__class__.__module__ + '.' + spec_name
        spec_name = spec_name.replace('/', '.')
        return specification_path(spec_name)[1]

    def _create_data_spec(self):
        kwargs = dict(condition=self.condition)
        if issubclass(self.data_cls, pytis.data.DBData):
            Column = pytis.data.DBColumnBinding
            table = self.table
            if table is None:
                table_name = camel_case_to_lower(self.__class__.__name__, '_')
            elif isinstance(table, basestring):
                table_name = table
            else:
                kwargs['db_spec'] = table
                table_name = table.pytis_name(real=True)
            columns = [Column(f.id(), table_name, f.dbcolumn(), type_=f.type(),
                              crypto_name=f.crypto_name(), encrypt_empty=f.encrypt_empty(),
                              **f.type_kwargs())
                       for f in self._fields if not f.virtual()]
            columns.extend(Column(f.inline_display(), table_name, f.inline_display())
                           for f in self._fields
                           if (f.inline_display() and
                               f.inline_display() not in [c.id() for c in columns]))
            if self.arguments is not None:
                kwargs['arguments'] = [
                    Column(f.id(), table_name, f.dbcolumn(), type_=f.type(), **f.type_kwargs())
                    for f in self.arguments
                ]
            kwargs.update(
                distinct_on=self.distinct_on,
                crypto_names=self.crypto_names,
                # These are actually specific to pytis.data.DBDataPostgreSQL
                # but in practice it currently makes no real difference.
                ro_select=self.ro_select,
                connection_name=self.connection,
            )
        else:
            def type_(f):
                t = f.type() or pytis.data.String
                if not isinstance(t, pytis.data.Type):
                    t = t()
                type_kwargs = f.type_kwargs()
                if type_kwargs:
                    t = t.clone(t.__class__(**type_kwargs))
                return t
            columns = [pytis.data.ColumnSpec(f.id(), type_(f))
                       for f in self._fields if not f.virtual()]
        if issubclass(self.data_cls, pytis.data.MemData) and self.data:
            kwargs['data'] = self.data
        if issubclass(self.data_cls, pytis.data.RestrictedData):
            access_rights = self.data_access_rights('form/' + self._action_spec_name())
            if access_rights is None:
                access_rights = self.access_rights
                if access_rights is None:
                    perm = pytis.data.Permission.ALL
                    access_rights = pytis.data.AccessRights((None, (None, perm)))
            kwargs['access_rights'] = access_rights
        if self.key:
            keyid = self.key
            if isinstance(keyid, (list, tuple)):
                if len(keyid) == 1:
                    keyid = keyid[0]
                else:
                    raise ProgramError("Multicolumn keys no longer supported: %s" % keyid)
            key = find(keyid, columns, key=lambda c: c.id())

            assert key is not None, ("Invalid key column:", keyid)
        else:
            key = columns[0]
        kwargs['key'] = key
        return pytis.data.DataFactory(self.data_cls, columns, **kwargs)

    def _create_view_spec(self, title=None, **kwargs):
        if not title:
            title = ' '.join(split_camel_case(self.__class__.__name__))
        return ViewSpec(title, **kwargs)

    def _db_fields(self):
        table = self.table
        if table is None or isinstance(table, basestring):
            return ()
        return self._init_from_db_fields(table, ())

    def _customize_fields(self, fields):
        """Customize fields defined by the parent class or db specification.

        This method may be used to manipulate the list of specification fields.
        The `fields` argument is a `Specification._Fields` instance. Use the
        methods of this class to customize the fields.

        An alternative way of modifying inherited fields is the method
        `_inherited_fields`.  Use whichever makes more sense in your case.

        """
        pass

    def _inherited_fields(self, cls, override=(), exclude=()):
        """Helper method for simplification of field inheritance.

        Sample usage: `def fields(self):`.

        This will return a tuple of all fields defined by the parent class
        except for fields 'a' and 'b'.  Fields 'x', 'y' and 'z' will be modified
        by the attributes passed to the corresponding `Field` constructors, but
        their other attributes will remain as in the parent class.

        An alternative way of modifying inherited fields is the method
        `_customize_fields`.  Use whichever makes more sense in your case.

        """
        fields = super(cls, self).fields
        if fields is None or fields == ():
            fields = self._db_fields()
        elif callable(fields):
            fields = fields()
        if not isinstance(fields, self._Fields):
            fields = self._Fields(fields)
        for o in override:
            fid = o.id()
            fields.set(fid, fields.get(fid).clone(o))
        if exclude:
            fields.exclude(exclude)
        return tuple(fields)

    def _check_row_styles(self, row_style, row_styles):
        # ViewSpec refuses the combination too, but it doesn't know where the attributes
        # come from.  One of them is typically inherited from a class in another module.
        def origin(attr):
            for cls in self.__class__.__mro__:
                if attr in cls.__dict__:
                    return '%s.%s' % (cls.__module__, cls.__name__)
            return 'the instance'
        assert row_style is None or row_styles is None, (
            "%s: Both 'row_style' (defined by %s) and 'row_styles' (defined by %s) given.  "
            "Convert 'row_style' to 'row_styles' (see StyleRule)." %
            (self._action_spec_name(), origin('row_style'), origin('row_styles')))

    def view_spec(self):
        """Return the presentation specification as a `ViewSpec` instance."""
        try:
            spec = self._view_spec
        except AttributeError:
            kwargs = self._view_spec_kwargs
            self._check_row_styles(kwargs.get('row_style'), kwargs.get('row_styles'))
            spec = self._view_spec = self._create_view_spec(spec_name=self._action_spec_name(),
                                                            **kwargs)
        return spec

    def data_spec(self):
        """Return the data specification as a `pytis.data.DataFactory` instance."""
        try:
            spec = self._data_spec
        except AttributeError:
            spec = self._data_spec = self._create_data_spec()
        return spec

    def cb_spec(self):
        """Return the codebook specification as a `CodebookSpec` instance."""
        return self.cb

    def binding_spec(self):
        """Return the dual-form binding specification as a dictionary."""
        return self.bindings

    def print_spec(self):
        """Return a sequence of print view specifications."""
        prints = self.prints or ()
        if callable(prints):
            prints = prints()
        return [p if isinstance(p, PrintAction) else
                PrintAction('__print_action_%d' % (i,), p[0], p[1])
                for i, p in enumerate(prints)]

    def access_spec(self):
        """Return the `access_rights` attribute value.

        This is here to make access rights easily accessible by method call from
        resolvers.

        """
        return self.access_rights

    @classmethod
    def data_access_rights(class_, name):
        """Return `pytis.data.AccessRights` for form name read from the database.

        If no access rights (of any form) are stored in the database, return
        `None`.

        """
        if class_._access_rights is None:
            access_rights = None
        else:
            access_rights_spec = class_._access_rights
            if access_rights_spec == 'nonuser':
                access_rights = pytis.data.AccessRights()
            else:
                access_rights = access_rights_spec.get(name)
            if access_rights is None:
                perm = pytis.data.Permission.ALL
                access_rights = pytis.data.AccessRights((None, (None, perm)))
        return access_rights

    @classmethod
    def _spec_name(class_):
        full_name = class_.__module__ + '.' + class_.__name__
        return specification_path(full_name)[1]

    @classmethod
    def _codebook_by_db_spec_name(class_, db_spec_name):
        specification_names = class_._specifications_by_db_spec_name.get(db_spec_name)
        if not specification_names:
            return None
        elif len(specification_names) != 1:
            log(OPERATIONAL, "Multiple codebook candidates, no codebook assigned: ",
                (db_spec_name, specification_names,))
            return None
        else:
            return specification_names[0]

    @classmethod
    def add_specification_by_db_spec_name(class_, db_spec_name, specification):
        if specification.cb is not None:
            # Note, we cannot store specification classes here
            # because they may become obsolete after reloading the
            # resolver.  We are only interested in specification
            # names, so we store just the names.
            mapping = class_._specifications_by_db_spec_name
            try:
                specification_names = mapping[db_spec_name]
            except Exception:
                specification_names = mapping[db_spec_name] = []
            name = specification._spec_name()
            if name not in specification_names:
                specification_names.append(name)

    @classmethod
    def create_from_kwargs(class_, resolver, **kwargs):
        class Spec(class_):
            pass
        for key, value in kwargs.items():
            if key != 'data_cls' and callable(value):
                # This is necessary to avoid calling functions (such as 'check'
                # or 'row_style') as methods.
                function = value
                if len(argument_names(function)) > 0:
                    # This is an ugly hack.  It is necessary to make the introspection
                    # in Specification.__init__ work.  It actually makes sure that the
                    # condition len(argument_names(value)) == 0 returns the same results
                    # for 'value' and for 'function'.
                    def value(self, x, *args, **kwargs):
                        return function(x, *args, **kwargs)
                else:
                    def value(self, *args, **kwargs):
                        return function(*args, **kwargs)
            setattr(Spec, key, value)
        return Spec()
