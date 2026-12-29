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

"""Descriptions of fields, actions and other parts of views for the user help.

The descriptions consist of the texts written in the specifications (`descr`,
docstrings, `pytis.presentation.help()`) and of the texts generated from the
specifications.  They are built as LCG content (see `Descriptions`).  Only the
texts written by people are parsed as LCG structured text (see `HelpText`),
the generated ones are composed of content elements, so that the values are
never interpreted as markup and the exporters decide on the presentation.

The content is displayed by the help generator (`pytis.help`) and by the forms
(tooltips and dialogs, see `formatted_text()`).

"""

from __future__ import unicode_literals

from past.builtins import basestring

import re
import textwrap

import lcg
import pytis
import pytis.data
import pytis.presentation
import pytis.util

from .references import Reference, References, displayed_query_fields
from .spec import function_help

_ = pytis.util.translations('pytis-data')


class _HelpTextParser(lcg.Parser):
    # Parser of help texts keeping the titles in the links translatable (they
    # would be translated to the environment language as a part of the text).

    def __init__(self, labels):
        # 'labels' is a dictionary of the link labels by the source text of the link.
        super(_HelpTextParser, self).__init__()
        self._labels = labels

    def _link_markup_handler(self, link, label=None, **kwargs):
        return super(_HelpTextParser, self)._link_markup_handler(
            link, label=self._labels.get(link, label), **kwargs)


class HelpText(lcg.Container):
    """Help text written in a specification as LCG structured text with references.

    The references (see `References`) are displayed as links.  The exporters
    which display them in another way (see `formatted_text()` and
    `source_text()`) use the source text.  A translatable text is translated
    when it is exported.

    """

    def __init__(self, text, spec_name=None, references=None, prefix=(), inline=False):
        """Arguments:

          text (str): The help text.
          spec_name (Optional[str]): Name of the specification whose help
            text it is, see `References.resolve()`.
          references (Optional[References]): Used to resolve the references
            (and to remember them).
          prefix (Sequence[lcg.Content]): Inline content put at the beginning
            of the first paragraph (such as a label).
          inline (bool): If true, the text is parsed as a part of a paragraph,
            otherwise as a sequence of paragraphs, lists etc.

        """
        self._text = text
        self._spec_name = spec_name
        self._prefix = tuple(prefix)
        self._inline = inline
        parts = (references or References()).split(text, spec_name)
        links = [part for part in parts if isinstance(part, Reference)]
        super(HelpText, self).__init__(self.parse(
            ''.join(part.lcg_text() if isinstance(part, Reference) else part for part in parts),
            labels={link.lcg_text(): link.label() for link in links if not link.error},
        ))

    def text(self):
        """Return the source text."""
        return self._text

    def spec_name(self):
        """Return the name of the specification passed to the constructor."""
        return self._spec_name

    def prefix(self):
        """Return the inline content preceding the text as a tuple."""
        return self._prefix

    def inline(self):
        """Return true if the text is a part of a paragraph."""
        return self._inline

    def parse(self, text, labels=None):
        """Return the content of given variant of the source text including the prefix.

        Arguments:
          text (str): LCG structured text.
          labels (Optional[Dict[str, str]]): The (translatable) labels of the
            links by the source texts of the links.

        """
        parser = _HelpTextParser(labels or {})
        if self._inline:
            return self._prefix + (parser.parse_inline_markup(text),)
        blocks = tuple(parser.parse(text))
        if self._prefix and blocks and isinstance(blocks[0], lcg.Paragraph):
            blocks = (lcg.Paragraph(self._prefix + tuple(blocks[0].content())),) + blocks[1:]
        elif self._prefix:
            blocks = (lcg.Paragraph(self._prefix),) + blocks
        return blocks

    def export(self, context):
        if isinstance(self._text, lcg.Localizable):
            return HelpText(context.localize(self._text), self._spec_name, prefix=self._prefix,
                            inline=self._inline).export(context)
        return super(HelpText, self).export(context)


class ReferenceLink(lcg.Link):
    """Link to a view or its part in a generated description."""

    def __init__(self, reference):
        """Arguments:

          reference (Reference): Successfully resolved reference.

        """
        self._reference = reference
        super(ReferenceLink, self).__init__(reference.uri(), label=reference.label())

    def reference(self):
        """Return the reference passed to the constructor."""
        return self._reference


class Sentence(lcg.Container):
    """Translatable sentence containing other content, such as links.

    The content is put into the sentence after its translation, so that it may
    be anywhere in the translated sentence.

    """
    _MATCHER = re.compile('\ue000(\\d+)\ue001')

    def __init__(self, template, *args, **kwargs):
        """Arguments:

          template (str): Translatable text with the variables for string
            formatting (not interpolated).
          args, kwargs: The values of positional or named variables; anything
            accepted by `lcg.coerce()`.

        """
        assert not (args and kwargs), (args, kwargs)
        self._template = template
        names = sorted(kwargs)
        super(Sentence, self).__init__(
            [lcg.coerce(x) for x in args or [kwargs[name] for name in names]]
        )
        markers = ['\ue000%d\ue001' % i for i in range(len(self.content()))]
        self._markers = dict(zip(names, markers)) if kwargs else tuple(markers)

    def export(self, context):
        parts = self._MATCHER.split(context.localize(self._template) % self._markers)
        # The odd parts are the indexes of the contained elements.
        return context.exporter().concat(*[
            (self.content()[int(part)] if i % 2 else lcg.TextContent(part)).export(context)
            for i, part in enumerate(parts) if part
        ])


class StyleLook(lcg.Content):
    """Verbal description of the look of a style, see `style_look()`.

    The codes of the colors are displayed in Markdown and in the source text
    (see `source_text()`), where the color itself can't be displayed.  They
    are left out in HTML (the colors are displayed by `StyleSample`) and in
    tooltips.

    """

    def __init__(self, style):
        """Arguments:

          style (pytis.presentation.Style): The described style.

        """
        super(StyleLook, self).__init__()
        self._style = style

    def style(self):
        """Return the style passed to the constructor."""
        return self._style

    def text(self, color_codes=False):
        """Return the description, see `style_look()`."""
        return style_look(self._style, color_codes=color_codes)

    def export(self, context):
        color_codes = not isinstance(context.exporter(),
                                     (lcg.HtmlExporter, _PlainTextExporter))
        return lcg.TextContent(self.text(color_codes=color_codes)).export(context)


class StyleSample(lcg.Container):
    """Text displayed in given style in HTML (as a plain text elsewhere)."""

    def __init__(self, style, label=None):
        """Arguments:

          style (pytis.presentation.Style): The style.
          label (Optional[str]): The displayed text, the description of the
            look of the style when None.

        """
        self._style = style
        super(StyleSample, self).__init__(lcg.TextContent(label) if label else StyleLook(style))

    def _css(self):
        def color(value):
            return '#%02x%02x%02x' % tuple(value) if isinstance(value, (tuple, list)) else value
        style = self._style
        decoration = ' '.join(name for name, value in (('line-through', style.overstrike()),
                                                       ('underline', style.underline())) if value)
        return '; '.join(name + ': ' + value for name, value in (
            ('color', color(style.foreground())),
            ('background-color', color(style.background())),
            ('font-weight', 'bold' if style.bold() else None),
            ('font-style', 'italic' if style.slanted() else None),
            ('text-decoration', decoration),
        ) if value)

    def export(self, context):
        exported = super(StyleSample, self).export(context)
        if isinstance(context.exporter(), lcg.HtmlExporter):
            exported = context.generator().span(
                exported, cls='style-sample',
                # The exact colors are only available in the tooltip.
                title=context.localize(style_look(self._style, color_codes=True)),
                style=self._css(),
            )
        return exported


class PropertyLabel(lcg.Container):
    """Label of a property (see `field_properties()`).

    The label is distinguished by a color and an icon in HTML.  They are
    assigned by the style sheet of the help ('pytis-help.css') according to the
    CSS class 'property-<property_name>', so the same property always looks
    the same.

    """

    def __init__(self, property_name, label, tooltip=None):
        """Arguments:

          property_name (str): Identifier of the property, such as
            'mandatory'.  Unlike the label, it doesn't depend on the language.
          label (str): The displayed text.
          tooltip (Optional[str]): The text of the tooltip in HTML.  It is not
            accessible from the keyboard, so it must not be the only place with
            the information.

        """
        self._property_name = property_name
        self._tooltip = tooltip
        super(PropertyLabel, self).__init__(lcg.TextContent(label))

    def property_name(self):
        """Return the identifier of the property."""
        return self._property_name

    def export(self, context):
        exported = super(PropertyLabel, self).export(context)
        if isinstance(context.exporter(), lcg.HtmlExporter):
            exported = context.generator().span(
                exported, cls='section-label property-label property-' + self._property_name,
                title=context.localize(self._tooltip) if self._tooltip else None,
            )
        return exported


class _CryptoAreas(object):
    """Descriptions of the encryption areas from their codebook in the database.

    The codebook is only read once, as the descriptions of fields are created
    repeatedly for the tooltips in forms.

    """
    def __init__(self):
        self._descriptions = None

    def _read(self):
        try:
            data = pytis.util.data_object('crypto.CryptoAreas', quiet=True)
            with data.rows() as rows:
                return {row['name'].value(): row['description'].value() for row in rows}
        except (pytis.util.ResolverError, pytis.util.ProgramError, pytis.data.DBException) as e:
            pytis.util.log(pytis.util.OPERATIONAL,
                           "Descriptions of encryption areas not available:", e)
            return {}

    def title(self, name, quote=False):
        """Return the description of the area followed by its name in parentheses.

        The name is included, as it appears in the messages of the application.
        Only the name is returned when the description is not available.

        Arguments:
          name (str): The name of the area ('crypto_name' of a field).
          quote (bool): Put the description (or the name when used in its
            place) in quotation marks.

        """
        if self._descriptions is None:
            self._descriptions = self._read()
        description = self._descriptions.get(name)
        title = description or name
        return lcg.concat(_("“%s”", title) if quote else title,
                          ' (%s)' % name if description else '')


_crypto_areas = _CryptoAreas()


def _field_type(field, data_type=None):
    # Return the pair (type class, not null) of the field.  The type given in
    # the specification takes precedence over 'data_type' (the type of the
    # data column), as it does in the forms.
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
    ftype, not_null = _field_type(field, data_type)
    # A boolean field always has a value, a serial is assigned automatically.
    return bool(not_null and field.computer() is None and field.editable() is not False and
                not (ftype and issubclass(ftype, (pytis.data.Serial, pytis.data.Boolean))))


def _constraints(field, data_type=None):
    # Return the constraints of the value of an editable field as a pair
    # (SENTENCES, TEXTS): the list of generated sentences and the list of the
    # help texts of the type constraints and the function 'post_process'.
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
        return [], []
    result = []
    if field.filename_extensions():
        # The extensions only filter the file selection dialog.
        result.append(_("Files offered for selection: %s.",
                        ', '.join(x.upper() for x in field.filename_extensions())))
    if issubclass(cls, pytis.data.Binary) and value('maxlen'):
        result.append(_("The maximal file size is %s.",
                        pytis.util.format_byte_size(value('maxlen'))))
    if field.nested_rows():
        minlen, maxlen = value('minlen'), value('maxlen')
        if minlen:
            result.append(_.ngettext("At least %d row is required.",
                                     "At least %d rows are required.", minlen))
        if maxlen:
            result.append(_.ngettext("At most %d row is allowed.",
                                     "At most %d rows are allowed.", maxlen))
    if issubclass(cls, pytis.data.String):
        minlen, maxlen = value('minlen'), value('maxlen')
        if minlen and minlen == maxlen:
            result.append(_.ngettext("Length %d character.", "Length %d characters.", maxlen))
        elif minlen and maxlen:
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
    texts = [function_help(f) for f in tuple(value('constraints') or ()) + (post_process,)]
    return result, [text for text in texts if text]


def _color_name(color):
    # Return the name of a color (an RGB tuple) for the user or None if it has no name.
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
        return lcg.concat(text, ' (', code(color), ')') if color_codes else text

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
    return lcg.concat(*parts, separator=', ') if parts else None


_VALUE_KINDS = (
    # The kinds of the values of fields as (NAME, LABEL, EXPLANATION).
    ('text', _("text"), _("The value is a text.")),
    ('number', _("number"), _("The value is a number.")),
    ('amount', _("amount"), _("The value is an amount of money.")),
    ('date', _("date"), _("The value is a date.")),
    ('time', _("time"), _("The value is a time of day.")),
    ('datetime', _("date and time"), _("The value is a date with a time.")),
    ('duration', _("duration"), _("The value is a length of time.")),
    ('period', _("period"), _("The value is a period given by its beginning and end.")),
    ('range', _("range"), _("The value is a range given by its lower and upper bound.")),
    ('boolean', _("yes/no"), _("The value is a check box, checked or unchecked.")),
    ('selection', _("selection"), _("The value is selected from a fixed list of options.")),
    ('codebook', _("codebook"), _("The value is selected from the records of another view.")),
    ('iban', _("IBAN"), _("The value is an international bank account number.")),
    ('email', _("e-mail"), _("The value is an e-mail address.")),
    ('color', _("color"), _("The value is a color.")),
    ('password', _("password"), _("The value is a password, the entered characters are hidden.")),
    ('image', _("image"), _("The value is an image file.")),
    ('file', _("file"), _("The value is a file.")),
)
_BEHAVIOR_PROPERTIES = (
    # The properties saying how a field behaves as (NAME, LABEL, EXPLANATION).
    ('mandatory', _("mandatory"), _("The value must be filled in.")),
    ('read-only', _("read-only"), _("The value can not be changed.")),
    ('insert-only', _("insert only"),
     _("The value can only be entered when a new record is inserted.")),
    ('computed', _("computed"), _("The value is computed or taken over from elsewhere "
                                  "automatically.")),
    ('encrypted', _("encrypted"), _("The value is stored encrypted, only users with access to "
                                    "its encryption area can display it.")),
)


def _property_label(property_name, details=None):
    # Return the 'PropertyLabel' of given property with its explanation
    # followed by 'details' (if any) in the tooltip.
    label, explanation = {name: (label, explanation) for name, label, explanation
                          in _VALUE_KINDS + _BEHAVIOR_PROPERTIES}[property_name]
    return PropertyLabel(property_name, label, tooltip=(
        lcg.concat(explanation, ' ', details) if details else explanation))


def property_legend():
    """Return the explanation of all labels of field properties as LCG content.

    The explanations are the same as in the tooltips of the labels (see
    `field_properties()`), which are not accessible from the keyboard.

    """
    return lcg.Container((
        lcg.p(_("The help of a view displays brief labels of the basic properties of each field "
                "next to its name.  The same property always has the same color and icon.")),
        lcg.Section(_("Behavior of the field"), lcg.dl([
            (PropertyLabel(name, label), explanation)
            for name, label, explanation in _BEHAVIOR_PROPERTIES])),
        lcg.Section(_("Kind of the value"), lcg.dl([
            (PropertyLabel(name, label), explanation)
            for name, label, explanation in _VALUE_KINDS])),
    ))


def _value_kind(field, data_type=None):
    # Return the name of the kind of the value of a field (see '_VALUE_KINDS')
    # or None when unknown.
    if field.codebook() is not None:
        return 'codebook'
    ftype = _field_type(field, data_type)[0]
    if ftype is None:
        return None
    if not issubclass(ftype, pytis.data.Boolean):
        spec_type = field.type()
        enumerator = field.type_kwargs().get('enumerator')
        if enumerator is None and isinstance(spec_type, pytis.data.Type):
            enumerator = spec_type.enumerator()
        if enumerator is not None:
            return 'selection'
    for cls, name in (
            (pytis.data.Boolean, 'boolean'),
            (pytis.data.DateRange, 'period'),
            (pytis.data.DateTimeRange, 'period'),
            (pytis.data.Range, 'range'),
            (pytis.data.Monetary, 'amount'),
            (pytis.data.Number, 'number'),
            (pytis.data.Date, 'date'),
            (pytis.data.Time, 'time'),
            (pytis.data.DateTime, 'datetime'),
            (pytis.data.TimeInterval, 'duration'),
            (pytis.data.Iban, 'iban'),
            (pytis.data.Email, 'email'),
            (pytis.data.Color, 'color'),
            (pytis.data.Password, 'password'),
            (pytis.data.Image, 'image'),
            (pytis.data.Binary, 'file'),
            (pytis.data.String, 'text'),
    ):
        if issubclass(ftype, cls):
            return name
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
    kind = _value_kind(field, data_type)
    if kind == 'codebook':
        return None
    return {name: label for name, label, explanation in _VALUE_KINDS}.get(kind)


def field_label(field, localize=lambda text: text):
    """Return the label identifying a field in the help.

    It is the column label followed by the label (if different) in
    parentheses, as the user may know the field from both the table and the
    form.

    Arguments:
      field (Field): The field specification.
      localize (Callable): Function translating the labels to the output
        language, in which they are compared.  They are compared in the
        language of the environment by default.

    """
    label = field.column_label()
    if not label:
        label = field.label() or field.id()
    elif field.label() and localize(field.label()) != localize(label):
        label += ' (' + field.label() + ')'
    return label


def _insert_only(field):
    # Return true if the field can only be edited when inserting a record.
    editable = field.editable()
    return (isinstance(editable, pytis.presentation.Computer) and
            editable.function() is pytis.presentation.once)


def field_properties(field, data_type=None):
    """Return brief labels of the basic properties of a field for the user.

    Returns a list of `PropertyLabel` instances for the properties which apply
    to the field: the kind of the value (see `field_type_label()`) or codebook
    (the value is selected from a codebook, in place of the kind of the value),
    mandatory, read-only (can not be edited at all), insert only (can only be
    edited when inserting a record), computed (the value is computed) and
    encrypted.  Their tooltips explain them (see also `property_legend()`), the
    tooltip of an encrypted field also names the encryption area.  The help page
    displays them next to the field label (see the argument 'properties' of
    `Descriptions.field()`).

    Arguments:
      field (pytis.presentation.Field): The field specification.
      data_type (Optional[pytis.data.Type]): The type of the data column of
        the field, see `field_type_label()`.

    """
    kind = _value_kind(field, data_type)
    area = field.crypto_name()
    return [_property_label(name) for name, condition in (
        (kind, kind),
        ('mandatory', _mandatory(field, data_type)),
        ('read-only', field.editable() is False),
        ('insert-only', _insert_only(field)),
        ('computed', field.computer() is not None),
    ) if condition] + ([
        _property_label('encrypted', _("Encryption area: %s", _crypto_areas.title(area)))
    ] if area else [])


class Descriptions(object):
    """Build the descriptions of the parts of views as LCG content.

    The methods return `lcg.Content` instances or None when there is nothing
    to say.  The descriptions of fields, actions, profiles and side forms are
    pairs (descr, details), where 'descr' is the description written in the
    specification and 'details' are the additional details generated from the
    specification: paragraphs starting with a label and lists.

    The instance remembers the specifications and references used by the
    descriptions, so it should be shared when describing more objects.

    """

    def __init__(self, references=None):
        """Arguments:

          references (Optional[References]): Used to resolve the references
            in the texts (and to remember them).

        """
        self._references = references or References()

    # In the methods below, the texts written in the specifications are passed
    # as strings, the generated ones as LCG content.

    def _field(self, spec_name, field_id, query=False):
        # Return the specification of a field (or a query field) of given view or None.
        view_spec = self._references.view_spec(spec_name) if spec_name and field_id else None
        if view_spec and query:
            return pytis.util.find(field_id, displayed_query_fields(view_spec),
                                   key=lambda f: f.id())
        return view_spec and view_spec.field(field_id)

    def _link(self, target, spec_name=None):
        # Return the link to a view or its part (just a text if not found).
        reference = self._references.resolve(target, spec_name)
        return lcg.TextContent(target) if reference.error else ReferenceLink(reference)

    def _field_link(self, field_id, spec_name, query=False):
        # Return the link to a field (or a query field) of given view.
        if query and self._field(spec_name, field_id, query=True):
            return self._link('query_fields.' + field_id, spec_name)
        # A query field must not be confused with a field of the same name.
        return lcg.TextContent(field_id) if query else self._link(field_id, spec_name)

    def _text(self, text, spec_name, **kwargs):
        return HelpText(text, spec_name, self._references, **kwargs) if text else None

    def _function(self, function, spec_name, exclude=None, query=False):
        # Return the user help of a specification function (a string) or None.
        # The help of a 'Computer' is its description or, if not given, the
        # generated list of the fields it depends on (except for the field
        # 'exclude'), the help of a plain function is defined by help() or its
        # docstring.  The computers of query fields ('query') depend on other
        # query fields.
        if not isinstance(function, pytis.presentation.Computer):
            return function_help(function)
        if function.descr():
            return function.descr()
        depends = [self._field_link(x, spec_name, query) for x in function.depends()
                   if x != exclude]
        if len(depends) == 1:
            return Sentence(_("Depends on the field %s."), depends[0])
        elif depends:
            return Sentence(_("Depends on the fields %s."), lcg.join(depends, separator=', '))
        return None

    def _labeled(self, label, spec_name, *values):
        # Return the list of paragraphs, the first one starting with a label.
        # The values are strings (texts from the specification), inline
        # content, a list or a pair (inline content, list or None).
        result = []
        prefix = [lcg.strong(label)]
        for value in values:
            if not value:
                continue
            value, items = value if isinstance(value, tuple) else (value, None)
            if isinstance(value, lcg.ItemizedList):
                result.append(lcg.Paragraph(prefix))
                result.append(value)
            else:
                if prefix:
                    prefix.append(lcg.TextContent(' '))
                if isinstance(value, basestring):
                    result.append(self._text(value, spec_name, prefix=prefix))
                else:
                    result.append(lcg.Paragraph(prefix + [value]))
            if items:
                result.append(items)
            prefix = []
        return result

    def _condition(self, condition, spec_name):
        # Return the description of a simple condition (an Operator) on the
        # fields of the view 'spec_name' or None when the condition is not simple
        # enough to be described automatically.  The description is a tree: the
        # content describing a comparison or a pair (NAME, NODES) for the
        # operators 'AND' and 'OR' (see '_clause()').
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
                field = self._field(spec_name, args[0])
                if not field:
                    raise ValueError(args[0])
                value = args[1].value()
                # The described value is not important, even when it is empty.
                descr = function_help(args[1])
                link = self._link('%s.%s' % (spec_name, args[0]))
                if not descr and name in ('EQ', 'NE') and value is None:
                    return Sentence(_("the field %s is empty") if name == 'EQ' else
                                    _("the field %s is not empty"), link)
                elif not descr and name in ('EQ', 'NE') and isinstance(value, bool):
                    return Sentence(_("the field %s is checked") if (name == 'EQ') == value else
                                    _("the field %s is not checked"), link)
                elif descr or value is not None:
                    return Sentence({
                        'EQ': _("the field %(field)s has the value %(value)s"),
                        'NE': _("the field %(field)s doesn't have the value %(value)s"),
                        'LT': _("the field %(field)s is less than %(value)s"),
                        'LE': _("the field %(field)s is at most %(value)s"),
                        'GT': _("the field %(field)s is greater than %(value)s"),
                        'GE': _("the field %(field)s is at least %(value)s"),
                    }[name], field=link,
                                    value=lcg.em(descr) if descr else value_text(field, args[1]))
            raise ValueError(operator)
        try:
            return describe(condition)
        except ValueError:
            return None

    def _clause(self, node):
        # Return the description of a condition tree (see '_condition()') as a
        # pair (CLAUSE, ITEMS).  CLAUSE is the clause "where ..." to be used in
        # a sentence, ITEMS is None when the condition is described by the
        # clause itself, otherwise the clause ends by a colon in the sentence
        # and ITEMS is the (nested) list of the operands.  A list is used for
        # 'AND' and 'OR' with more than two operands or with nested 'AND' and
        # 'OR' operands.
        def needs_list(node):
            return isinstance(node, tuple) and (len(node[1]) > 2 or
                                                any(isinstance(n, tuple) for n in node[1]))

        def inline(node):
            # There are exactly two operands with no nested ones.
            if not isinstance(node, tuple):
                return node
            name, nodes = node
            return lcg.join(nodes, separator=_(" and ") if name == 'AND' else _(" or "))

        def intro(node):
            if node[0] == 'AND':
                return _("all of the following conditions hold")
            else:
                return _("at least one of the following conditions holds")

        def items(node):
            return lcg.ul([(intro(n), ':', items(n)) if needs_list(n) else inline(n)
                           for n in node[1]])

        if needs_list(node):
            return Sentence(_("where %s"), intro(node)), items(node)
        return Sentence(_("where %s"), inline(node)), None

    def _condition_sentence(self, condition, spec_name, sentence, list_sentence):
        # Return the pair (SENTENCE, ITEMS) describing a simple condition or None.
        # The clause (see '_clause()') is put into one of the given templates,
        # 'list_sentence' is used when it is followed by the list ITEMS.
        node = self._condition(condition, spec_name)
        if not node:
            return None
        clause, items = self._clause(node)
        return Sentence(list_sentence if items else sentence, clause), items

    def _style(self, style, spec_name):
        # Return the description of a style: a string for a function computing
        # the style, otherwise the list of styles or None.  See 'styles()'.
        def item(style, *descr):
            look, label = style_look(style), style.label()
            title = []
            if look:
                title.append(StyleSample(style, label))
                if label:
                    title.extend((' (', StyleLook(style), ')'))
            elif label:
                title.append(label)
            return title + ([': '] if title else []) + list(descr)

        def text(text):
            return self._text(text, spec_name, inline=True)

        if isinstance(style, pytis.presentation.Style):
            return lcg.ul([item(style, text(style.descr()))]) if style.descr() else None
        elif isinstance(style, (tuple, list)):
            items = []
            for rule in style:
                if isinstance(rule, pytis.presentation.Style):
                    # The shared styles of the application (see 'Application.styles()').
                    if rule.descr() or rule.label():
                        items.append(item(rule, text(rule.descr())))
                    continue
                condition = rule.condition()
                descr = rule.descr()
                generated = None
                if descr:
                    pass
                elif isinstance(condition, pytis.presentation.Computer):
                    descr = condition.descr()
                elif isinstance(condition, pytis.data.Operator):
                    descr = function_help(condition)
                    generated = not descr and self._condition_sentence(
                        condition, spec_name, _("Records %s."), _("Records %s:"))
                if generated:
                    items.append(item(rule.style(), *generated))
                elif descr or rule.style().descr():
                    items.append(item(rule.style(), text(descr or rule.style().descr())))
            return lcg.ul(items) if items else None
        elif style is not None:
            return function_help(style)
        return None

    def styles(self, style, spec_name=None):
        """Return the description of a style or of style rules.

        The rules (`pytis.presentation.StyleRule` instances) are described by a
        list of the variants of the style with a sample and the description of
        their look (see `StyleSample` and `StyleLook`), the label of the style
        and the description of the rule (see `StyleRule` for its precedence).
        The rules with no description are left out.  A function computing the
        style is described by its help (see `pytis.presentation.help()`), a
        style by its description.

        Arguments:
          style: A `Style` instance, a function computing the style or a
            sequence of `StyleRule` instances, as given by the field or view
            specification, or a sequence of `Style` instances (the styles of
            the application, see `pytis.presentation.Application.styles()`).
          spec_name (str): Name of the specification, the view whose fields
            the conditions of the rules refer to.

        """
        result = self._style(style, spec_name)
        return self._text(result, spec_name) if isinstance(result, basestring) else result

    def query_panel(self, view_spec):
        """Return the description of the panel with the query fields of a view or None.

        The description consists of the general information with a link to the
        Pytis user guide and of the way of applying the changed values.  The
        particular fields are described by `field()`.

        Arguments:
          view_spec (pytis.presentation.ViewSpec): The view specification.

        """
        query_fields = view_spec.query_fields()
        fields = displayed_query_fields(view_spec)
        if not fields and not (query_fields and query_fields.materialized_view()):
            return None
        link = lcg.link('help:pytis/query-fields', _("Query Fields"))
        sentences = []
        if fields:
            sentences.append(Sentence(_("The fields in the panel above the table determine which "
                                        "data are displayed, see %s."), link))
            if query_fields.autoapply():
                sentences.append(_("The changes of the values are applied immediately."))
            elif not query_fields.materialized_view():
                sentences.append(_("The changed values are applied by the button “Apply”."))
        if query_fields.materialized_view():
            # The button replaces the button "Apply".
            sentences.append(
                _("The data are calculated in advance and updated by the button “Refresh view”.")
                if query_fields.autoapply() or not fields else
                _("The data are calculated in advance.  The button “Refresh view” updates them "
                  "and applies the changed values.")
            )
        if not fields:
            sentences.append(Sentence(_("See also %s."), link))
        return lcg.p(lcg.join(sentences))

    def field(self, field, spec_name=None, properties=True, data_type=None, query=False):
        """Return the description of a field as a pair (descr, details).

        'descr' is the field description (`Field.descr()`) followed by the
        sentence about a mandatory field and 'details' are composed from the
        descriptions of the field computers (`Computer.descr()`) for the field
        value, editability, visibility, codebook selection restriction and
        integrity check and from texts generated automatically from the
        specification (a value taken from a codebook, a field which can not be
        edited, the fields a computer without a description depends on, the
        constraints of the value given by its data type (the length of a text,
        the range and the decimal places of a number, a unique value) when the
        user enters it, the encryption area, the variants of the style, the
        values of a fixed enumeration, the nested rows (their view or
        columns and limited number), the related views: the codebook and the
        links of the field).  Each computer description forms a paragraph
        starting with a label of the property it describes ("Source" for a
        'CbComputer', as the value is not computed, but taken from the codebook).

        Arguments:
          field (pytis.presentation.Field): The field specification.
          spec_name (Optional[str]): Name of the specification containing the
            field (needed to describe the codebook of a 'CbComputer' fully).
          properties (bool): If false, the texts saying that the field is
            mandatory, read-only or editable only when inserting a record are
            left out, as these properties are displayed separately (see
            `field_properties()`).
          data_type (Optional[pytis.data.Type]): The type of the data column of
            the field (from the data object) used to find out whether the field
            is mandatory and the constraints of its value when the specification
            gives no type.
          query (bool): True for a query field (see
            `pytis.presentation.QueryFields`) of the given specification.

        """
        def descr(function):
            return self._function(function, spec_name, exclude=field.id(), query=query)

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
                value = function(value)
            return lcg.TextContent(value if isinstance(value, basestring) else '%s' % value)

        def boolean():
            ftype = _field_type(field, data_type)[0]
            return ftype is not None and issubclass(ftype, pytis.data.Boolean)

        def values():
            # Return the list of the values of a fixed enumeration (their labels if possible).
            enumerator = fixed_enumerator()
            if boolean() or enumerator is None:
                # The values of a check box are obvious.
                return None
            return lcg.ul([display(value) for value in enumerator.values()])

        def default():
            # Return the description of the default value of a field edited by the user.
            value = field.default()
            if editable is False or computer is not None or value is None:
                return None
            elif callable(value):
                return descr(value)
            elif boolean():
                return lcg.TextContent(_("checked")) if value else None
            elif value == '':
                return None
            return display(value)

        def validity():
            # Return the description of the records of the codebook offered for selection.
            condition = field.validity_condition()
            codebook = field.codebook()
            text = descr(condition) if condition is not None else None
            if text or not codebook:
                return text or None
            sentence = _("Only the records %s are offered.")
            column = field.validity_column()
            if column:
                # The validity column and condition can't be combined.
                if not self._field(codebook, column):
                    return None
                return Sentence(sentence, self._clause(Sentence(
                    _("the field %s is checked"), self._link('%s.%s' % (codebook, column))
                ))[0])
            elif condition is not None:
                return self._condition_sentence(condition, codebook, sentence,
                                                _("Only the records %s are offered:"))
            return None

        def codebook_text(computer):
            # Return the automatic description of a 'CbComputer'.
            cbfield = self._field(spec_name, computer.field(), query)
            codebook = cbfield and cbfield.codebook()
            link = self._field_link(computer.field(), spec_name, query)
            if codebook and self._field(codebook, computer.column()):
                return Sentence(
                    _("The value is taken from the column %(column)s of the record of the "
                      "view %(view)s selected in the field %(field)s."),
                    column=self._link('%s.%s' % (codebook, computer.column())),
                    view=self._link(codebook, spec_name), field=link)
            elif codebook:
                return Sentence(
                    _("The value is taken from the record of the view %(view)s selected in "
                      "the field %(field)s."), view=self._link(codebook, spec_name), field=link)
            else:
                return Sentence(
                    _("The value is taken from the record selected in the field %s."), link)

        def link_text(link):
            if self._field(link.name(), link.column()):
                text = Sentence(
                    _("The context menu of the field opens the record of the view %(view)s "
                      "whose field %(column)s matches the value of this field."),
                    view=self._link(link.name(), spec_name),
                    column=self._link('%s.%s' % (link.name(), link.column())))
            else:
                text = Sentence(_("The context menu of the field opens the related record of "
                                  "the view %s."), self._link(link.name(), spec_name))
            if link.descr():
                return (text, ' ', self._text(link.descr(), spec_name, inline=True))
            return text

        def constraints():
            sentences, texts = _constraints(field, data_type)
            if len(texts) == 1 and not sentences:
                return texts[0]
            return lcg.join(sentences + [self._text(text, spec_name, inline=True)
                                         for text in texts]) if sentences or texts else None

        def nested_rows():
            # Return the label and the description of the rows edited within the record.
            nested = field.nested_rows()
            if nested is None:
                return '', None
            if nested.name():
                return _("Rows:"), Sentence(_("Records of the view %s."),
                                            self._link(nested.name(), spec_name))
            # The rows belong to no view, so there is no other place where
            # their columns are described.  Only their descriptions are
            # displayed, as the generated details refer to other nested fields.
            fields = {f.id(): f for f in nested.fields()}
            columns = [fields[x] for x in nested.columns() or
                       [f.id() for f in nested.fields() if f.label() != f.id()]]
            return _("Columns:"), lcg.ul([
                (lcg.strong(f.column_label() or f.label() or f.id()),) +
                ((': ', self._text(f.descr(), spec_name, inline=True)) if f.descr() else ())
                for f in columns
            ])

        def encryption():
            name = field.crypto_name()
            if not name:
                return None
            return Sentence(
                _("The value is stored encrypted in the area %s. Only users with access to "
                  "this area can display it.") if field.editable() is False else
                _("The value is stored encrypted in the area %s. Only users with access to "
                  "this area can display and edit it."),
                _crypto_areas.title(name, quote=True))

        descriptions = []
        if field.descr():
            descriptions.append(self._text(field.descr(), spec_name))
        if properties and _mandatory(field, data_type):
            descriptions.append(lcg.p(_("The field is mandatory.")))
        details = []
        computer = field.computer()
        editable = field.editable()
        if isinstance(computer, pytis.presentation.CbComputer):
            # The value is not computed, it is taken from a codebook.
            computation = (_("Source:"), computer.descr() or codebook_text(computer))
        else:
            computation = (_("Computation:"), descr(computer))
        style = field.style_rules() if field.style_rules() is not None else field.style()
        related = [Sentence(_("The value is selected from the view %s."),
                            self._link(field.codebook(), spec_name))] if field.codebook() else []
        related.extend(link_text(link) for link in field.links())
        for item in (
                computation,
                (_("Availability:"), (
                    None if not properties and (editable is False or _insert_only(field)) else
                    lcg.TextContent(_("The value can not be changed.")) if editable is False else
                    descr(editable)
                )),
                (_("Visibility:"), descr(field.visible())),
                (_("Encryption:"), encryption()),
                nested_rows(),
                (_("Selection restriction:"), validity(), descr(field.runtime_filter()),
                 descr(field.runtime_arguments())),
                (_("Check:"), descr(field.check())),
                (_("Constraints:"), constraints()),
                (_("Default value:"), default()),
                (_("Copy of the record:"),
                 lcg.TextContent(_("The value is not taken over to a copy of the record."))
                 if field.nocopy() and computer is None and not query else None),
                # The style is not used by query fields.
                (_("Highlighting:"), None if query else self._style(style, spec_name)),
                (_("Values:"), values()),
                (_("Related views:"), lcg.ul(related) if related else None),
        ):
            details.extend(self._labeled(item[0], spec_name, *item[1:]))
        return (lcg.Container(descriptions) if descriptions else None,
                lcg.Container(details) if details else None)

    def action(self, action, spec_name=None):
        """Return the description of an action as a pair (descr, details).

        'descr' is the action description (`Action.descr()`) and 'details' are
        composed from the help of the function 'enabled' defined by
        `pytis.presentation.help()` or its docstring (the description of a
        `Computer` or the fields it depends on).

        Arguments:
          action (pytis.presentation.Action): The action specification.
          spec_name (Optional[str]): Name of the specification of the view.

        """
        details = self._labeled(_("Availability:"), spec_name,
                                self._function(action.enabled(), spec_name))
        return (self._text(action.descr(), spec_name),
                lcg.Container(details) if details else None)

    def profile(self, profile, spec_name=None):
        """Return the description of a profile as a pair (descr, details).

        'descr' is the profile description (`Profile.descr()`) and 'details'
        describe its filter: the help of the condition defined by
        `pytis.presentation.help()` or the automatic description of a simple
        condition (comparisons of the fields of the view with constants).

        Arguments:
          profile (pytis.presentation.Profile): The profile specification.
          spec_name (str): Name of the specification of the view, whose fields
            the filter refers to.

        """
        condition = profile.filter()
        details = self._labeled(_("Filter:"), spec_name, condition is not None and (
            self._function(condition, spec_name) or
            self._condition_sentence(condition, spec_name, _("Shows the records %s."),
                                     _("Shows the records %s:"))
        ))
        return (self._text(profile.descr(), spec_name),
                lcg.Container(details) if details else None)

    def record_checks(self, view_spec, spec_name=None):
        """Return the descriptions of the record integrity checks of a view.

        Returns a list with the content for each check function
        (`ViewSpec.check()`) with a description (`Computer.descr()`, defined by
        `pytis.presentation.help()` or the docstring of the function).  The
        checks without a description are left out.

        Arguments:
          view_spec (pytis.presentation.ViewSpec): The view specification.
          spec_name (Optional[str]): Name of the specification of the view.

        """
        return [self._text(check.descr(), spec_name) for check in view_spec.check()
                if check.descr()]

    def binding(self, binding, spec_name=None):
        """Return the description of a side form as a pair (descr, details).

        'descr' is the binding description (`Binding.descr()`) and 'details' are
        composed from the relation of the side form records to the main form
        record generated from the binding column and from the help of the
        binding functions ('condition', 'arguments', 'prefill' and 'enabled')
        defined by `pytis.presentation.help()` or their docstrings (the
        description of a `Computer` or the fields it depends on).

        Arguments:
          binding (pytis.presentation.Binding): The binding specification.
          spec_name (Optional[str]): Name of the main form specification.

        """
        def descr(function):
            return self._function(function, spec_name)

        def relation():
            name, column = binding.name(), binding.binding_column()
            if not column:
                return None
            view = self._link(name, spec_name)
            if binding.single():
                if self._field(spec_name, column):
                    return Sentence(_("The record of the view %(view)s selected in the field "
                                      "%(field)s of the current record."), view=view,
                                    field=self._link('%s.%s' % (spec_name, column)))
                return Sentence(_("The related record of the view %s."), view)
            side_field = self._field(name, column)
            if not side_field:
                return Sentence(_("Records of the view %s related to the current record."), view)
            column = self._link('%s.%s' % (name, column))
            # The key of the main form is mostly a technical identifier without a label, so
            # the field of the main form is only named when it is given explicitly.
            main_field = self._field(spec_name, side_field.value_column())
            if main_field and main_field.label():
                return Sentence(_("Records of the view %(view)s whose field %(column)s refers to "
                                  "the field %(field)s of the current record."),
                                view=view, column=column,
                                field=self._link('%s.%s' % (spec_name, main_field.id())))
            return Sentence(_("Records of the view %(view)s whose field %(column)s refers to "
                              "the current record."), view=view, column=column)

        details = (
            self._labeled(_("Form content:"), spec_name, relation(), descr(binding.condition()),
                          descr(binding.arguments())) +
            self._labeled(_("Prefill:"), spec_name, descr(binding.prefill())) +
            self._labeled(_("Availability:"), spec_name, descr(binding.enabled()))
        )
        return (self._text(binding.descr(), spec_name),
                lcg.Container(details) if details else None)


class _TextExporter(lcg.TextExporter):
    """Common base class of the exporters of help content to text."""

    _BULLET = '\u2022 '

    def _define_export_methods(self):
        result = super(_TextExporter, self)._define_export_methods()
        result[HelpText] = self._export_help_text
        result[ReferenceLink] = self._export_reference_link
        return result

    def _export_itemized_list(self, context, element, lang=None):
        # The LCG exporter doesn't indent the items of nested lists equally
        # (and fails to export lists under Python 2).
        indent = ' ' * len(self._BULLET)
        items = []
        for item in element.content():
            lines = item.export(context).strip('\n').split('\n')
            items.extend([self._BULLET + lines[0]] + [indent + line for line in lines[1:]])
        return '\n'.join(items) + '\n\n'


class _PlainTextExporter(_TextExporter):
    """Export help content to plain text for tooltips, see `formatted_text()`."""

    complete = True
    """False when the exported text doesn't represent the content fully."""

    def _export_help_text(self, context, element):
        # The titles of the references are displayed in quotation marks.
        references = References()
        content = element.parse(context.localize(
            references.plain_text(element.text(), element.spec_name())))
        if any(not reference.error for spec_name, reference in references.references()):
            self.complete = False
        return self._export_container(context, lcg.Container(content))

    def _export_reference_link(self, context, element):
        self.complete = False
        return self.text(context, _("“%s”", element.reference().title))

    def _export_container(self, context, element):
        exported = super(_PlainTextExporter, self)._export_container(context, element)
        # TODO NOPY2: LCG for Python 2 has no semantic blocks.
        admonition = self._admonition(element) if hasattr(self, '_admonition') else None
        if admonition:
            exported = self.concat(admonition[1], ': ', exported)
        return exported

    def _export_link(self, context, element):
        self.complete = False
        return element.descr() or self._export_container(context, element)

    def _export_inline_image(self, context, element):
        self.complete = False
        return element.title() or ''


class _SourceTextExporter(_TextExporter):
    """Export help content to its source form, see `source_text()`."""

    _BULLET = '  * '

    def _export_help_text(self, context, element):
        prefix = self._export_container(context, lcg.Container(element.prefix()))
        text = element.text()
        return prefix + (text if element.inline() else text.strip('\n') + '\n\n')

    def _export_reference_link(self, context, element):
        return '`%s`' % element.reference().source

    def _export_strong(self, context, element):
        return '*%s*' % self._export_container(context, element)


def _export_text(exporter, content, lang):
    return exporter.export(exporter.context(
        lcg.ContentNode('help', title='', content=content), lang
    )).strip('\n')


def source_text(content, lang=None):
    """Return help content in the form in which the help texts are written.

    The texts written in the specifications are returned literally (including
    the references).  The generated ones are formatted the same way: links as
    references, labels as strong text and lists by the LCG syntax.  Intended
    for reviewing the texts by people, not for parsing, as the special
    characters in generated texts are not escaped.

    Arguments:
      content (lcg.Content): The help content, such as `HelpText` or the
        content returned by `Descriptions`.
      lang (Optional[str]): Language of the translatable texts, the current
        environment language by default.

    """
    return _export_text(_SourceTextExporter(translations=pytis.util.translation_path()),
                        content, lang or pytis.util.environment_language())


def formatted_text(content, width=60, max_lines=None, lang=None):
    """Return help content formatted as plain text for display outside the help.

    Paragraphs, lists and semantic blocks (tips, warnings etc.) are preserved
    and lines wrapped to 'width' characters.  References are replaced by
    titles as in `pytis.presentation.references.plain_text()`.  Intended for
    tooltips, which can not display the formatting and links of the help
    browser.

    Arguments:
      content (lcg.Content): The help content, such as `HelpText` or the
        content returned by `Descriptions`.
      width (int): Maximal line width in characters.
      max_lines (Optional[int]): The text is shortened to given number of
        lines when longer (the last line ends with an ellipsis).
      lang (Optional[str]): Language of the translatable texts, the current
        environment language by default.

    Returns a pair (text, complete), where 'complete' is false when the
    returned text doesn't represent the content fully: it was shortened or it
    contains references, links or images which can be only displayed by the
    help browser.

    """
    exporter = _PlainTextExporter(translations=pytis.util.translation_path())
    exported = _export_text(exporter, content, lang or pytis.util.environment_language())
    complete = exporter.complete
    lines = []
    for line in exported.split('\n'):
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
        complete = False
    return '\n'.join(lines), complete
