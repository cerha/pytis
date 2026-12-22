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

"""References to specifications and their parts in help texts.

The help texts (specification docstrings, `descr` of fields, actions,
profiles and bindings) refer to views and their parts by references in
backticks, such as `UctoVypisy.Vypis` or `datum`.  The help generator
replaces them by the current titles and labels, so that the texts don't
contain technical names and stay correct when the titles change.  See
`doc/standards/help.md` for the description of the syntax.

The help generator (`pytis.help`) converts the references to links, the user
interfaces display them as plain text titles in tooltips (see `plain_text()`).

"""

from __future__ import unicode_literals

from past.builtins import basestring

import re
import sys
import textwrap

import pytis
import pytis.util

_ = pytis.util.translations('pytis-data')


class Reference(object):
    """Resolved reference to a view, its part or a topic found in a help text."""

    VIEW = 'view'
    FIELD = 'field'
    ACTION = 'action'
    PROFILE = 'profile'
    BINDING = 'binding'
    TOPIC = 'topic'

    def __init__(self, source, target, text, spec_name=None, kind=None, identifier=None,
                 title=None, error=None):
        """Arguments:

          source (str): The whole reference as written in the text (without
            the backticks).
          target (str): The target part of the reference (before the first space).
          text (Optional[str]): Custom text displayed instead of the title
            (after the first space) or None.
          spec_name (Optional[str]): Name of the referred specification (None
            for a topic).
          kind (Optional[str]): One of the kind constants of this class.
          identifier (Optional[str]): Identifier of the field, action, profile
            or binding within the specification (None for the view itself) or
            the name of the topic.
          title (Optional[str]): Current title of the view, label of its part
            or title of the topic.
          error (Optional[str]): Error message when the reference can not be
            resolved (other attributes except for 'source', 'target' and
            'text' are None in this case).

        """
        self.source = source
        self.target = target
        self.text = text
        self.spec_name = spec_name
        self.kind = kind
        self.identifier = identifier
        self.title = title
        self.error = error

    def __repr__(self):
        return '<Reference `%s`>' % self.source

    def anchor(self):
        """Return the anchor of the referred part on the help page of its view or None."""
        if self.identifier and self.kind != self.TOPIC:
            return '%s-%s' % (self.kind, self.identifier)
        return None

    def uri(self):
        """Return the help URI of the referred view, its part or topic."""
        if self.kind == self.TOPIC:
            return 'help:topic/' + self.identifier
        uri = 'help:spec/' + self.spec_name
        if self.identifier:
            uri += '#' + self.anchor()
        return uri

    def label(self):
        """Return the displayed text: the custom text or the current title."""
        return self.text or self.title


class References(object):
    """Resolve references in help texts.

    The references are resolved relative to the specification whose help
    text contains them (if any), see 'resolve()'.  The instance remembers all
    the resolved references, so that they can be checked afterwards, see
    'references()'.

    The texts outside specifications (the topics of the application help)
    may also refer to the topics by their names (see the constructor).

    """
    _MATCHER = re.compile(r'`([A-Za-z_][\w.-]*)(?: +([^`]+?))? *`')

    _KINDS = {
        'actions': Reference.ACTION,
        'profiles': Reference.PROFILE,
        'bindings': Reference.BINDING,
    }

    def __init__(self, topics=None):
        """Arguments:

          topics (Optional[Dict[str, str]]): The titles of the topics of the
            application help by their names.  A reference to a single name in
            a text outside specifications refers to the topic of that name.

        """
        self._topics = topics or {}
        self._view_specs = {}
        self._references = []

    def _view_spec(self, spec_name):
        try:
            return self._view_specs[spec_name]
        except KeyError:
            try:
                view_spec = pytis.config.resolver.get(spec_name, 'view_spec')
            except pytis.util.ResolverError:
                view_spec = None
            except Exception:
                # Invalid names (such as 'foo.Bar' where 'foo' is a field)
                # may fail in various ways in the resolver.
                view_spec = None
            self._view_specs[spec_name] = view_spec
            return view_spec

    def _item(self, spec_name, path):
        # Return (kind, identifier, title) of given path within the specification.
        view_spec = self._view_spec(spec_name)
        if view_spec is None:
            return None
        if not path:
            return (Reference.VIEW, None, view_spec.title())
        elif len(path) == 1:
            field = view_spec.field(path[0])
            if field:
                return (Reference.FIELD, field.id(), field.label() or field.column_label())
        elif len(path) == 2 and path[0] in self._KINDS:
            kind, identifier = self._KINDS[path[0]], path[1]
            if kind == Reference.ACTION:
                items = view_spec.actions(unnest=True)
            elif kind == Reference.PROFILE:
                items = view_spec.profiles().unnest()
            else:
                items = view_spec.bindings()
            for item in items:
                if item.id() == identifier:
                    return (kind, identifier, item.title())
        return None

    def _resolve(self, target, spec_name):
        # Return a list of possible (spec_name, (kind, identifier, title)) resolutions.
        path = target.split('.')
        result = []
        if not spec_name and target in self._topics:
            result.append((None, (Reference.TOPIC, target, self._topics[target])))
        if spec_name and (len(path) == 1 or len(path) == 2 and path[0] in self._KINDS):
            item = self._item(spec_name, path)
            if item:
                result.append((spec_name, item))
        # The specification name is the longest prefix of at least two
        # components naming an existing specification.
        for i in range(len(path), 1, -1):
            name = '.'.join(path[:i])
            if self._view_spec(name) is not None:
                item = self._item(name, path[i:])
                if item:
                    result.append((name, item))
                break
        return result

    def resolve(self, source, spec_name=None):
        """Return a 'Reference' instance for given reference.

        Arguments:
          source (str): The reference as written in the text without the backticks.
          spec_name (Optional[str]): Name of the specification whose help
            text contains the reference.  References to its fields, actions,
            profiles and bindings may omit the specification name.

        """
        match = self._MATCHER.match('`' + source + '`')
        if not match:
            reference = Reference(source, source, None, error="Invalid reference")
        else:
            target, text = match.groups()
            resolutions = self._resolve(target, spec_name)
            if not resolutions:
                reference = Reference(source, target, text, error="Unknown target")
            elif len(resolutions) > 1:
                reference = Reference(source, target, text, error="Ambiguous target")
            else:
                name, (kind, identifier, title) = resolutions[0]
                reference = Reference(source, target, text, spec_name=name, kind=kind,
                                      identifier=identifier, title=title)
        self._references.append((spec_name, reference))
        return reference

    def split(self, text, spec_name=None):
        """Split text into a list of strings and 'Reference' instances.

        Arguments:
          text (str): The help text.
          spec_name (Optional[str]): Name of the specification whose help
            text it is, see 'resolve()'.

        """
        result = []
        position = 0
        for match in self._MATCHER.finditer(text):
            if match.start() > position:
                result.append(text[position:match.start()])
            result.append(self.resolve(text[match.start() + 1:match.end() - 1], spec_name))
            position = match.end()
        if position < len(text):
            result.append(text[position:])
        return result

    def lcg_text(self, text, spec_name=None):
        """Return the text with references replaced by LCG structured text links.

        Unresolved references are replaced by their text (or the target
        when the text is not given) to keep the text readable.

        """
        def link(reference):
            if reference.error:
                return reference.text or reference.target
            # The label of an LCG link can't contain brackets nor the pipe.
            label = re.sub(r'[\[\]|]', '', reference.label())
            return '[%s %s]' % (reference.uri(), label)
        return ''.join(link(part) if isinstance(part, Reference) else part
                       for part in self.split(text, spec_name))

    def plain_text(self, text, spec_name=None):
        """Return the text with references replaced by plain text.

        The titles (not the custom texts) are enclosed in quotation marks of
        the current language.

        """
        def label(reference):
            if reference.error or reference.text:
                return reference.text or reference.target
            return _("“%s”", reference.title)
        # Keep translatable titles and quotation marks translatable (web forms
        # translate them later to the language of the request).
        return _concat(*[label(part) if isinstance(part, Reference) else part
                         for part in self.split(text, spec_name)])

    def references(self):
        """Return all references resolved so far.

        Returns a list of pairs (spec_name, reference), where 'spec_name' is
        the specification whose help text contains the reference (or None)
        and 'reference' is the 'Reference' instance.

        """
        return self._references


def plain_text(text, spec_name=None):
    """Return help text with references replaced by plain text titles.

    Intended for displaying help texts outside the help (tooltips, status
    bar help), where links are not possible.  See `References.plain_text()`.

    Arguments:
      text (Optional[str]): The help text (returned unchanged when empty).
      spec_name (Optional[str]): Name of the specification whose help text it
        is, see `References.resolve()`.

    """
    if not text or '`' not in text:
        return text
    return References().plain_text(text, spec_name)


def _field_type(field, data_type=None):
    # Return the pair (type class, not null) of the field.  The type given in
    # the specification takes precedence over 'data_type' (the type of the
    # data column), as it does in the forms.
    import pytis.data
    ftype = field.type()  # The type class or instance (if given).
    if isinstance(ftype, pytis.data.Type):
        return ftype.__class__, ftype.not_null()
    kwargs = field.type_kwargs()
    if isinstance(data_type, pytis.data.Type):
        return (ftype or data_type.__class__,
                kwargs['not_null'] if 'not_null' in kwargs else data_type.not_null())
    return ftype, kwargs.get('not_null', False)


def _mandatory(field, data_type=None):
    # Return true if the user must fill in the field.
    import pytis.data
    ftype, not_null = _field_type(field, data_type)
    # A boolean field always has a value, a serial is assigned automatically.
    return bool(not_null and field.computer() is None and field.editable() is not False and
                not (ftype and issubclass(ftype, (pytis.data.Serial, pytis.data.Boolean))))


def _constraints(field, data_type=None):
    # Return the descriptions of the constraints of the value of an editable field.
    import pytis.data
    import pytis.presentation
    ftype = field.type()
    if not isinstance(ftype, pytis.data.Type):
        ftype = data_type if isinstance(data_type, pytis.data.Type) else None
    kwargs = field.type_kwargs()

    def value(name):
        if name in kwargs:
            return kwargs[name]
        method = getattr(ftype, name, None)
        return method() if method else None

    def number(value):
        return int(value) if isinstance(value, float) and value.is_integer() else value

    cls = _field_type(field, data_type)[0] or type(None)
    if field.editable() is False or field.codebook() or value('enumerator'):
        # The value is not entered by the user (it is selected or not edited at all).
        return []
    result = []
    if issubclass(cls, pytis.data.String):
        minlen, maxlen = value('minlen'), value('maxlen')
        if minlen and maxlen:
            result.append(_.ngettext("Length %(min)d to %(n)d character.",
                                     "Length %(min)d to %(n)d characters.",
                                     n=maxlen, min=minlen))
        elif maxlen:
            result.append(_.ngettext("At most %d character.", "At most %d characters.", maxlen))
        elif minlen:
            result.append(_.ngettext("At least %d character.", "At least %d characters.", minlen))
    if issubclass(cls, pytis.data.Number):
        minimum, maximum = number(value('minimum')), number(value('maximum'))
        if minimum is not None and maximum is not None:
            result.append(_("The value is from %(min)s to %(max)s.", min=minimum, max=maximum))
        elif minimum is not None:
            result.append(_("The value is at least %s.", minimum))
        elif maximum is not None:
            result.append(_("The value is at most %s.", maximum))
    if issubclass(cls, pytis.data.Float) and not issubclass(cls, pytis.data.Monetary):
        # The two decimal places of an amount are obvious.
        precision = value('precision')
        if precision is not None:
            result.append(_("Decimal places: %d.", precision))
    if value('unique'):
        result.append(_("The value must be unique within the whole view "
                        "(it can't repeat in another record)."))
    text_filter = field.filter()
    if text_filter in (pytis.presentation.TextFilter.INCLUDE_LIST,
                       pytis.presentation.TextFilter.EXCLUDE_LIST):
        characters = ' '.join(field.filter_list() or ())
        if characters and text_filter == pytis.presentation.TextFilter.INCLUDE_LIST:
            result.append(_("Only the following characters can be entered: %s", characters))
        elif characters:
            result.append(_("The following characters can't be entered: %s", characters))
    elif text_filter:
        result.append({
            pytis.presentation.TextFilter.ASCII: _("Only characters without diacritics can be "
                                                   "entered."),
            pytis.presentation.TextFilter.ALPHA: _("Only letters can be entered."),
            pytis.presentation.TextFilter.FLOAT: _("Only digits and the decimal point can be "
                                                   "entered."),
            pytis.presentation.TextFilter.ALPHANUMERIC: _("Only letters and digits can be "
                                                          "entered."),
            pytis.presentation.TextFilter.NUMERIC: _("Only digits can be entered."),
        }[text_filter])
    post_process = field.post_process()
    if post_process == pytis.presentation.PostProcess.UPPER:
        result.append(_("Letters are converted to uppercase."))
    elif post_process == pytis.presentation.PostProcess.LOWER:
        result.append(_("Letters are converted to lowercase."))
    elif post_process and _function_descr(post_process):
        result.append(_function_descr(post_process))
    return result


def _condition_node(condition, spec_name):
    # Return the description of a simple condition (an Operator) on the
    # fields of the view 'spec_name' or None when the condition is not simple
    # enough to be described automatically.  The description is a tree: the
    # text of a comparison or a pair (NAME, NODES) for the operators 'AND'
    # and 'OR' (see '_condition_clause()').
    import pytis.data
    view_spec = References()._view_spec(spec_name) if spec_name else None

    def field_and_reference(column):
        field = view_spec and view_spec.field(column)
        if not field:
            raise ValueError(column)
        return field, '`%s.%s`' % (spec_name, column)

    def value_text(field, value):
        value = value.value()
        if isinstance(value, bool):
            return _("yes") if value else _("no")
        display = field.display()
        enumerator = field.type_kwargs().get('enumerator')
        if (isinstance(enumerator, pytis.data.FixedEnumerator) and callable(display) and
                pytis.util.argument_names(display) != ('row',)):
            return display(value)
        return '%s' % value

    def describe(operator):
        name, args = operator.name(), operator.args()
        if name == 'NOT' and args[0].name() == 'EQ':
            return describe(pytis.data.NE(*args[0].args()))
        elif name in ('AND', 'OR'):
            nodes = []
            for arg in args:
                node = describe(arg)
                if isinstance(node, tuple) and node[0] == name:
                    # Nested operands of the same operator are its operands.
                    nodes.extend(node[1])
                else:
                    nodes.append(node)
            if not nodes:
                raise ValueError(operator)
            return nodes[0] if len(nodes) == 1 else (name, nodes)
        elif (name in ('EQ', 'NE', 'LT', 'LE', 'GT', 'GE') and len(args) == 2 and
              isinstance(args[0], basestring) and isinstance(args[1], pytis.data.Value)):
            field, reference = field_and_reference(args[0])
            value = args[1].value()
            if name in ('EQ', 'NE') and value is None:
                return (_("the field %s is empty", reference) if name == 'EQ' else
                        _("the field %s is not empty", reference))
            elif name in ('EQ', 'NE') and isinstance(value, bool):
                return (_("the field %s is checked", reference) if (name == 'EQ') == value else
                        _("the field %s is not checked", reference))
            elif value is not None:
                kwargs = dict(field=reference, value=value_text(field, args[1]))
                if name == 'EQ':
                    return _("the field %(field)s has the value %(value)s", **kwargs)
                elif name == 'NE':
                    return _("the field %(field)s doesn't have the value %(value)s", **kwargs)
                elif name == 'LT':
                    return _("the field %(field)s is less than %(value)s", **kwargs)
                elif name == 'LE':
                    return _("the field %(field)s is at most %(value)s", **kwargs)
                elif name == 'GT':
                    return _("the field %(field)s is greater than %(value)s", **kwargs)
                else:
                    return _("the field %(field)s is at least %(value)s", **kwargs)
        raise ValueError(operator)
    try:
        return describe(condition)
    except ValueError:
        return None


def _condition_clause(node, indent='  '):
    # Return the description of a condition tree (see '_condition_node()') as
    # a pair (CLAUSE, ITEMS).  CLAUSE is the clause "where ..." to be used in a
    # sentence, ITEMS is None when the condition is described by the clause
    # itself, otherwise the clause ends by a colon in the sentence and ITEMS
    # is the (nested) bulleted list of the operands with given indentation.
    # A list is used for 'AND' and 'OR' with more than two operands or with
    # nested 'AND' and 'OR' operands.
    def needs_list(node):
        return isinstance(node, tuple) and (len(node[1]) > 2 or
                                            any(isinstance(n, tuple) for n in node[1]))

    def inline(node, nested=False):
        if not isinstance(node, tuple):
            return node
        name, nodes = node
        texts = [inline(n, nested=True) for n in nodes]
        if name == 'AND':
            text = _concat(_concat(*texts[:-1], separator=', '), _(" and "), texts[-1])
        else:
            text = _concat(*texts, separator=_(" or "))
        return _concat('(', text, ')') if nested else text

    def intro(node):
        if node[0] == 'AND':
            return _("all of the following conditions hold")
        else:
            return _("at least one of the following conditions holds")

    def items(node, indent):
        lines = []
        for n in node[1]:
            if needs_list(n):
                lines.append(_concat(indent, '* ', intro(n), ':'))
                lines.append(items(n, indent + '    '))
            else:
                lines.append(_concat(indent, '* ', inline(n)))
        return _concat(*lines, separator='\n')

    if needs_list(node):
        return _("where %s", intro(node)), items(node, indent)
    return _("where %s", inline(node)), None


def _color_name(color):
    # Return the name of a color (an RGB tuple) for the user or None if it has no name.
    import pytis.presentation
    c = pytis.presentation.Color
    for value, name in (
            # Translators: Names of colors used in the descriptions of the look
            # of highlighted records, such as "red text" or "red background"
            # (an adjective agreeing with both).
            (c.WHITE, _("white")),
            (c.BLACK, _("black")),
            (c.RED, _("red")),
            (c.RED20, _("light red")),
            (c.GREEN, _("green")),
            (c.BLUE, _("blue")),
            (c.YELLOW, _("yellow")),
            (c.LIGHTYELLOW, _("light yellow")),
            (c.BLANCHETALMOND, _("beige")),
            (c.PEACHPUFF2, _("peach")),
            (c.SLATEGRAY2, _("light blue-gray")),
            (c.LIGHTSALMON, _("salmon")),
    ):
        if color == value:
            return name
    if len(set(color)) == 1:
        # One of the shades of gray.
        return _("light gray") if color[0] >= 150 else _("dark gray")
    return None


def style_look(style, color_codes=False):
    """Return the description of the look of a style for the user.

    Returns a translated text, such as "red text, light yellow background,
    bold", or None when the style defines no visible property.

    Arguments:
      style (pytis.presentation.Style): The style to describe.
      color_codes (bool): If true, the names of colors are accompanied by
        their hexadecimal values, such as "red text (#ff0000)".  Otherwise
        the text contains no codes and the colors without a name are only
        described as "colored text" or "colored background".

    """
    def code(color):
        return '#%02x%02x%02x' % tuple(color)

    def color_text(color, text):
        return _concat(text, ' (', code(color), ')') if color_codes else text

    def foreground(color):
        name = _color_name(color)
        if not name and not color_codes:
            return _("colored text")
        # Translators: Description of the look of a highlighted record in the
        # help.  The parameter is the name of a color, such as "red".
        return (color_text(color, _("%s text", name)) if name else
                # Translators: The parameter is a color code, such as "#ff0000".
                _("text %s", code(color)))

    def background(color):
        name = _color_name(color)
        if not name and not color_codes:
            return _("colored background")
        return (color_text(color, _("%s background", name)) if name else
                _("background %s", code(color)))

    parts = [text for text in (
        style.foreground() and foreground(style.foreground()),
        style.background() and background(style.background()),
        style.bold() and _("bold"),
        style.slanted() and _("italics"),
        style.overstrike() and _("struck through"),
        style.underline() and _("underlined"),
    ) if text]
    return _concat(*parts, separator=', ') if parts else None


def style_help(style, spec_name=None, style_sample=None, color_codes=False):
    """Return the description of a style or of style rules for the user.

    Returns LCG structured text or None when there is nothing to describe.
    The rules (`pytis.presentation.StyleRule` instances) are described by a
    list of the variants of the style with the description of their look
    (see `style_look()`), the label of the style and the description of the
    rule (see `StyleRule` for its precedence).  The rules with no description
    are left out.  A function computing the style is described by its help
    (see `pytis.presentation.help()`), a style by its description.

    Arguments:
      style: A `Style` instance, a function computing the style or a sequence
        of `StyleRule` instances, as given by the field or view
        specification, or a sequence of `Style` instances (the styles of the
        application, see `pytis.presentation.Application.styles()`).
      spec_name (str): Name of the specification, the view whose fields the
        conditions of the rules refer to.
      style_sample (Optional[Callable[[Style, str], str]]): Function of the
        style and a text (the label of the style or the description of its
        look) returning the LCG structured text displaying the text in given
        style.  By default, the look is only described verbally.
      color_codes (bool): See `style_look()`.

    """
    import pytis.data
    import pytis.presentation

    def item(style, descr):
        look = style_look(style, color_codes=color_codes)
        label = style.label()
        title = label or look
        if look and style_sample:
            title = style_sample(style, title)
        if label and look:
            title = _concat(title, ' (', look, ')')
        return _concat('  * ', title or '', ': ' if title else '', descr)

    if isinstance(style, pytis.presentation.Style):
        return _concat(item(style, style.descr())) if style.descr() else None
    elif isinstance(style, (tuple, list)):
        items = []
        for rule in style:
            if isinstance(rule, pytis.presentation.Style):
                # The shared styles of the application (see 'Application.styles()').
                if rule.descr() or rule.label():
                    items.append(item(rule, rule.descr() or ''))
                continue
            condition = rule.condition()
            if isinstance(condition, pytis.presentation.Computer):
                descr = condition.descr()
            elif isinstance(condition, pytis.data.Operator):
                descr = _function_descr(condition)
                node = not descr and _condition_node(condition, spec_name)
                if node:
                    # The list of the conditions is nested in the item.
                    clause, conditions = _condition_clause(node, indent='      ')
                    if conditions:
                        descr = _concat(_("Records %s:", clause), '\n', conditions)
                    else:
                        descr = _("Records %s.", clause)
            else:
                descr = None
            descr = rule.descr() or descr or rule.style().descr()
            if descr:
                items.append(item(rule.style(), descr))
        return _concat(*items, separator='\n') if items else None
    elif style is not None:
        return _function_descr(style)
    return None


def field_type_label(field, data_type=None):
    """Return a brief label of the kind of the value of a field for the user.

    Returns a translated label, such as "date", "number" or "text", or None
    when the type is unknown or the label would not help the user: the value
    of a codebook field is described by the codebook (see
    `field_properties()`), the type of other fields with an enumeration is
    labeled "selection".

    Arguments:
      field (pytis.presentation.Field): The field specification.
      data_type (Optional[pytis.data.Type]): The type of the data column of
        the field (from the data object) used when the specification gives
        no type.

    """
    import pytis.data
    if field.codebook() is not None:
        return None
    ftype = _field_type(field, data_type)[0]
    if ftype is None:
        return None
    if not issubclass(ftype, pytis.data.Boolean):
        spec_type = field.type()
        enumerator = field.type_kwargs().get('enumerator')
        if enumerator is None and isinstance(spec_type, pytis.data.Type):
            enumerator = spec_type.enumerator()
        if enumerator is not None:
            return _("selection")
    for cls, label in (
            (pytis.data.Boolean, _("yes/no")),
            (pytis.data.DateRange, _("period")),
            (pytis.data.DateTimeRange, _("period")),
            (pytis.data.Range, _("range")),
            (pytis.data.Monetary, _("amount")),
            (pytis.data.Number, _("number")),
            (pytis.data.Date, _("date")),
            (pytis.data.Time, _("time")),
            (pytis.data.DateTime, _("date and time")),
            (pytis.data.TimeInterval, _("duration")),
            (pytis.data.Iban, _("IBAN")),
            (pytis.data.Email, _("e-mail")),
            (pytis.data.Color, _("color")),
            (pytis.data.Password, _("password")),
            (pytis.data.Image, _("image")),
            (pytis.data.Binary, _("file")),
            (pytis.data.String, _("text")),
    ):
        if issubclass(ftype, cls):
            return label
    return None


def _insert_only(field):
    # Return true if the field can only be edited when inserting a record.
    import pytis.presentation
    editable = field.editable()
    return (isinstance(editable, pytis.presentation.Computer) and
            editable.function() is pytis.presentation.once)


def field_properties(field, data_type=None):
    """Return brief labels of the basic properties of a field for the user.

    Returns a list of translated labels of the properties which apply to the
    field: the kind of the value (see `field_type_label()`) or codebook (the
    value is selected from a codebook, in place of the kind of the value),
    mandatory, read-only (can not be edited at all), insert only (can only be
    edited when inserting a record) and computed (the value is computed).  The
    help page displays them next to the field label (see the argument
    'properties' of `field_help()`).

    Arguments:
      field (pytis.presentation.Field): The field specification.
      data_type (Optional[pytis.data.Type]): The type of the data column of
        the field, see `field_type_label()`.

    """
    type_label = field_type_label(field, data_type)
    return [label for label, condition in (
        (type_label, type_label is not None),
        (_("codebook"), field.codebook() is not None),
        (_("mandatory"), _mandatory(field, data_type)),
        (_("read-only"), field.editable() is False),
        (_("insert only"), _insert_only(field)),
        (_("computed"), field.computer() is not None),
    ) if condition]


def field_help(field, spec_name=None, properties=True, data_type=None, style_sample=None,
               color_codes=False):
    """Return the help of a field as a pair of LCG structured texts.

    Returns a pair (descr, details), where 'descr' is the field description
    (`Field.descr()`) followed by the sentence about a mandatory field and
    'details' are the additional details composed from the descriptions of
    the field computers (`Computer.descr()`) for the field value,
    editability, visibility, codebook selection restriction and integrity
    check and from texts generated automatically from the specification (a
    value taken from a codebook, a field which can not be edited, the fields
    a computer without a description depends on, the constraints of the
    value given by its data type (the length of a text, the range and the
    decimal places of a number, a unique value) when the user enters it, the
    values of a fixed enumeration, the related views: the codebook and the
    links of the field).
    Each computer description forms a paragraph starting with a label of the
    property it describes ("Source" for a 'CbComputer', as the value is not
    computed, but taken from the codebook).

    The texts are returned with references unresolved (to be processed by
    `References.lcg_text()`, `plain_text()` or `formatted_text()` as needed).
    Any of them is None when there is nothing to say.

    Arguments:
      field (pytis.presentation.Field): The field specification.
      spec_name (Optional[str]): Name of the specification containing the
        field (needed to describe the codebook of a 'CbComputer' fully).
      properties (bool): If false, the texts saying that the field is
        mandatory, read-only or editable only when inserting a record are left
        out, as these properties are displayed separately (see
        `field_properties()`).
      data_type (Optional[pytis.data.Type]): The type of the data column of
        the field (from the data object) used to find out whether the field
        is mandatory and the constraints of its value when the specification
        gives no type.
      style_sample (Optional[Callable]): See `style_help()`.
      color_codes (bool): See `style_look()`.

    """
    import pytis.data
    import pytis.presentation
    references = References()

    def descr(computer):
        return _function_descr(computer, exclude=field.id())

    def fixed_enumerator():
        ftype = field.type()
        enumerator = field.type_kwargs().get('enumerator')
        if enumerator is None and isinstance(ftype, pytis.data.Type):
            enumerator = ftype.enumerator()
        return enumerator if isinstance(enumerator, pytis.data.FixedEnumerator) else None

    def display(value):
        # Return the label of a value of a fixed enumeration if possible.
        function = field.display()
        if (fixed_enumerator() and callable(function) and
                pytis.util.argument_names(function) != ('row',)):
            return function(value)
        return '%s' % value

    def boolean():
        ftype = _field_type(field, data_type)[0]
        return ftype is not None and issubclass(ftype, pytis.data.Boolean)

    def values():
        # Return the list of the values of a fixed enumeration (their labels if possible).
        enumerator = fixed_enumerator()
        if boolean() or enumerator is None:
            # The values of a check box are obvious.
            return None
        return _concat(*[_concat('  * ', display(value)) for value in enumerator.values()],
                       separator='\n')

    def default():
        # Return the description of the default value of a field edited by the user.
        value = field.default()
        if editable is False or computer is not None or value is None:
            return None
        elif callable(value):
            return descr(value)
        elif boolean():
            return _("checked") if value else None
        elif value == '':
            return None
        return display(value)

    def validity():
        # Return the description of the records of the codebook offered for selection.
        condition = field.validity_condition()
        text = condition is not None and _function_descr(condition)
        codebook = field.codebook()
        if text or not codebook:
            return text or None

        column = field.validity_column()
        if column:
            # The validity column and condition can't be combined.
            node = has_field(codebook, column) and _("the field %s is checked",
                                                     '`%s.%s`' % (codebook, column))
        else:
            node = condition is not None and _condition_node(condition, codebook)
        if not node:
            # No condition or not simple enough to be described automatically.
            return None
        clause, items = _condition_clause(node)
        if items:
            return _concat(_("Only the records %s are offered:", clause), '\n\n', items)
        return _("Only the records %s are offered.", clause)

    def has_field(spec_name, field_id):
        view_spec = references._view_spec(spec_name) if spec_name else None
        return view_spec is not None and view_spec.field(field_id) is not None

    def codebook_text(computer):
        # Return the automatic description of a 'CbComputer'.
        view_spec = references._view_spec(spec_name) if spec_name else None
        cbfield = view_spec and view_spec.field(computer.field())
        codebook = cbfield and cbfield.codebook()
        if codebook and has_field(codebook, computer.column()):
            return _("The value is taken from the column %(column)s of the record of the "
                     "view %(view)s selected in the field %(field)s.",
                     column='`%s.%s`' % (codebook, computer.column()),
                     view='`%s`' % codebook, field='`%s`' % computer.field())
        elif codebook:
            return _("The value is taken from the record of the view %(view)s selected in "
                     "the field %(field)s.",
                     view='`%s`' % codebook, field='`%s`' % computer.field())
        else:
            return _("The value is taken from the record selected in the field %s.",
                     '`%s`' % computer.field())

    def link_text(link):
        if has_field(link.name(), link.column()):
            text = _("The context menu of the field opens the record of the view %(view)s "
                     "whose field %(column)s matches the value of this field.",
                     view='`%s`' % link.name(),
                     column='`%s.%s`' % (link.name(), link.column()))
        else:
            text = _("The context menu of the field opens the related record of the view %s.",
                     '`%s`' % link.name())
        if link.descr():
            text = _concat(text, ' ', link.descr())
        return text

    descriptions = [field.descr()] if field.descr() else []
    details = []
    computer = field.computer()
    editable = field.editable()
    if properties and _mandatory(field, data_type):
        descriptions.append(_("The field is mandatory."))
    if isinstance(computer, pytis.presentation.CbComputer):
        # The value is not computed, it is taken from a codebook.
        computation = (_("Source:"), descr(computer) if computer.descr() else
                       codebook_text(computer))
    else:
        computation = (_("Computation:"), descr(computer))
    constraints = _constraints(field, data_type)
    restriction = [text for text in (validity(), descr(field.runtime_filter()),
                                     descr(field.runtime_arguments())) if text]
    for label, text in (
            computation,
            (_("Availability:"), (
                None if not properties and (editable is False or _insert_only(field)) else
                _("The value can not be changed.") if editable is False else
                descr(editable)
            )),
            (_("Visibility:"), descr(field.visible())),
            (_("Selection restriction:"), '\n\n'.join(restriction)),
            (_("Check:"), descr(field.check())),
            (_("Constraints:"), _concat(*constraints, separator=' ') if constraints else None),
            (_("Default value:"), default()),
            (_("Copy of the record:"), _("The value is not taken over to a copy of the record.")
             if field.nocopy() and computer is None else None),
    ):
        if text:
            details.append(_concat('*', label, '* ', text))
    style = field.style_rules() if field.style_rules() is not None else field.style()
    highlighting = style_help(style, spec_name, style_sample=style_sample,
                              color_codes=color_codes)
    if highlighting and callable(style):
        details.append(_concat('*', _("Highlighting:"), '* ', highlighting))
    elif highlighting:
        # The list of the variants of the style.
        details.append(_concat('*', _("Highlighting:"), '*'))
        details.append(highlighting)
    enumeration = values()
    if enumeration:
        details.append(_concat('*', _("Values:"), '*'))
        details.append(enumeration)
    related = [_concat('  * ', text) for text in (
        [_("The value is selected from the view %s.", '`%s`' % field.codebook())]
        if field.codebook() else []
    ) + [link_text(link) for link in field.links()]]
    if related:
        details.append(_concat('*', _("Related views:"), '*'))
        details.append(_concat(*related, separator='\n'))
    return (_concat(*descriptions, separator='\n\n') if descriptions else None,
            _concat(*details, separator='\n\n') if details else None)


def _function_descr(function, exclude=None):
    # Return the user help of a specification function or None.  The help of a
    # 'Computer' is its description or, if not given, the list of the fields it
    # depends on (except for the field 'exclude'), the help of a plain function
    # is defined by help() or its docstring.
    import pytis.presentation
    from pytis.presentation.spec import _function_help
    if not isinstance(function, pytis.presentation.Computer):
        return _function_help(function)
    if function.descr():
        return function.descr()
    depends = ['`%s`' % x for x in function.depends() if x != exclude]
    if len(depends) == 1:
        return _("Depends on the field %s.", depends[0])
    elif depends:
        return _("Depends on the fields %s.", ', '.join(depends))
    return None


def action_help(action):
    """Return the help of an action as a pair of LCG structured texts.

    Returns a pair (descr, details), where 'descr' is the action description
    (`Action.descr()`) and 'details' are the additional details composed from
    the help of the function 'enabled' defined by `pytis.presentation.help()`
    or its docstring (the description of a `Computer` or the fields it depends
    on).  See also `field_help()`.

    Arguments:
      action (pytis.presentation.Action): The action specification.

    """
    availability = _function_descr(action.enabled())
    return (action.descr() or None,
            _concat('*', _("Availability:"), '* ', availability) if availability else None)


def profile_help(profile, spec_name=None):
    """Return the help of a profile as a pair of LCG structured texts.

    Returns a pair (descr, details), where 'descr' is the profile description
    (`Profile.descr()`) and 'details' describe its filter: the help of the
    condition defined by `pytis.presentation.help()` or the automatic
    description of a simple condition (comparisons of the fields of the view
    with constants, see `field_help()`).  See also `action_help()`.

    Arguments:
      profile (pytis.presentation.Profile): The profile specification.
      spec_name (str): Name of the specification of the view, whose fields
        the filter refers to.

    """
    condition = profile.filter()
    text = None
    if condition is not None:
        text = _function_descr(condition)
        node = not text and _condition_node(condition, spec_name)
        if node:
            clause, items = _condition_clause(node)
            if items:
                text = _concat(_("Shows the records %s:", clause), '\n\n', items)
            else:
                text = _("Shows the records %s.", clause)
    return (profile.descr() or None,
            _concat('*', _("Filter:"), '* ', text) if text else None)


def record_check_help(view_spec):
    """Return the descriptions of the record integrity checks of a view.

    Returns a list of LCG structured texts, one for each check function
    (`ViewSpec.check()`) with a description (`Computer.descr()`, defined by
    `pytis.presentation.help()` or the docstring of the function).  The
    checks without a description are left out.

    Arguments:
      view_spec (pytis.presentation.ViewSpec): The view specification.

    """
    return [check.descr() for check in view_spec.check() if check.descr()]


def binding_help(binding, spec_name=None):
    """Return the help of a side form as a pair of LCG structured texts.

    Returns a pair (descr, details), where 'descr' is the binding description
    (`Binding.descr()`) and 'details' are the additional details composed from
    the relation of the side form records to the main form record generated
    from the binding column and from the help of the binding functions
    ('condition', 'arguments', 'prefill' and 'enabled') defined by
    `pytis.presentation.help()` or their docstrings (the description of a
    `Computer` or the fields it depends on).  See also `field_help()`.

    Arguments:
      binding (pytis.presentation.Binding): The binding specification.
      spec_name (Optional[str]): Name of the main form specification.

    """
    references = References()

    def field(spec_name, field_id):
        view_spec = references._view_spec(spec_name) if spec_name and field_id else None
        return view_spec and view_spec.field(field_id)

    def ref(spec_name, field_id):
        return '`%s.%s`' % (spec_name, field_id)

    def relation():
        name, column = binding.name(), binding.binding_column()
        view = '`%s`' % name
        if not column:
            return None
        elif binding.single():
            if field(spec_name, column):
                return _("The record of the view %(view)s selected in the field %(field)s "
                         "of the current record.",
                         view=view, field=ref(spec_name, column))
            return _("The related record of the view %s.", view)
        side_field = field(name, column)
        if not side_field:
            return _("Records of the view %s related to the current record.", view)
        # The key of the main form is mostly a technical identifier without a label, so
        # the field of the main form is only named when it is given explicitly.
        main_field = field(spec_name, side_field.value_column())
        if main_field and main_field.label():
            return _("Records of the view %(view)s whose field %(column)s refers to "
                     "the field %(field)s of the current record.",
                     view=view, column=ref(name, column), field=ref(spec_name, main_field.id()))
        return _("Records of the view %(view)s whose field %(column)s refers to "
                 "the current record.",
                 view=view, column=ref(name, column))

    details = []
    for label, texts in (
            (_("Form content:"), (relation(), _function_descr(binding.condition()),
                                  _function_descr(binding.arguments()))),
            (_("Prefill:"), (_function_descr(binding.prefill()),)),
            (_("Availability:"), (_function_descr(binding.enabled()),)),
    ):
        texts = [text for text in texts if text]
        if texts:
            details.append(_concat('*', label, '* ', _concat(*texts, separator='\n\n')))
    return (binding.descr() or None,
            _concat(*details, separator='\n\n') if details else None)


def _concat(*items, **kwargs):
    # Concatenate texts keeping translatable texts translatable.
    try:
        import lcg
    except ImportError:
        return kwargs.get('separator', '').join(items)
    else:
        return lcg.concat(*items, **kwargs)


def formatted_text(text, spec_name=None, width=60, max_lines=None):
    """Return help text formatted as plain text for display outside the help.

    The text is parsed as LCG structured text and exported into plain text
    with paragraphs, lists and semantic blocks (tips, warnings etc.) preserved
    and lines wrapped to 'width' characters.  References are replaced by
    titles as in `plain_text()`.  Intended for tooltips, which can not display
    the formatting and links of the help browser.

    Arguments:
      text (str): The help text.
      spec_name (Optional[str]): Name of the specification whose help text it
        is, see `References.resolve()`.
      width (int): Maximal line width in characters.
      max_lines (Optional[int]): The text is shortened to given number of
        lines when longer (the last line ends with an ellipsis).

    Returns a pair (text, complete), where 'complete' is false when the
    returned text doesn't represent the help text fully: it was shortened or
    it contains references, links or images which can be only displayed by
    the help browser.

    """
    import lcg
    references = References()
    complete = [not any(isinstance(part, Reference) and not part.error
                        for part in references.split(text, spec_name))]

    class Exporter(lcg.TextExporter):

        def _export_container(self, context, element):
            exported = super(Exporter, self)._export_container(context, element)
            admonition = self._admonition(element)
            if admonition:
                exported = self.concat(admonition[1], ': ', exported)
            return exported

        def _export_link(self, context, element):
            complete[0] = False
            return element.descr() or self._export_container(context, element)

        def _export_inline_image(self, context, element):
            complete[0] = False
            return element.title() or ''

    if sys.version_info[0] < 3:
        # TODO NOPY2: LCG for Python 2 fails to export lists to plain text and
        # has no semantic blocks, so the text is only wrapped.
        exported = references.plain_text(text, spec_name)
    else:
        content = lcg.Container(lcg.Parser().parse(references.plain_text(text, spec_name)))
        exporter = Exporter()
        exported = exporter.export(exporter.context(
            lcg.ContentNode('help', title='', content=content),
            pytis.util.environment_language(),
        ))
    lines = []
    for line in exported.strip('\n').split('\n'):
        stripped = line.lstrip(' ')
        indent = ' ' * (len(line) - len(stripped))
        if stripped:
            subsequent = indent + ('  ' if stripped.startswith('\u2022 ') else '')
            lines.extend(textwrap.wrap(stripped, width, initial_indent=indent,
                                       subsequent_indent=subsequent))
        elif lines and lines[-1]:
            lines.append('')
    if max_lines is not None and len(lines) > max_lines:
        lines = lines[:max_lines]
        while lines and not lines[-1]:
            lines.pop()
        lines[-1] += ' \u2026'
        complete[0] = False
    return '\n'.join(lines), complete[0]
