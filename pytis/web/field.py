# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2006-2017 OUI Technology Ltd.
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

import lcg
import lcg.widgets
import re
import pytis.data as pd
import pytis.util

from pytis.presentation import SelectionType, TextFormat, Orientation, NestedRowsType

_ = pytis.util.translations('pytis-web')


class UriType:
    """URI type for `uri_provider` `kind` argument.

    URI provider is a function passed to the form constructor (and from there to
    the field constructors) that returns different kinds of URIs.  The constants
    defined by this class define the different kinds of links which may be
    queried.

    """
    LINK = 'LINK'
    """Target of a link to which the field value references.

    If an URI is returned by URI provider for this URI kind and given field, the
    field value is rendered as a link pointing to given URI.  If None is
    returned, the field value is not rendered as a link.  The returned URI may
    be either a string or unicode or a `Link` instance.

    """
    RECORD = 'RECORD'
    """URI of the record itself or the URI of the form when the record is None.

    Used as the target of form submission, action buttons and asynchronous
    requests of the form.  Unlike `LINK` (with no target), which may be
    customized by the application to link a record elsewhere (such as to a
    related record in another module), this URI must always lead to the
    record (or the form) itself.  The target of the URI provider request is
    always None for this kind.

    The URI of a record is used as is, so it must be encoded.  The URI of the
    form (when the record is None) is also used as the base URI to which the
    form appends its request parameters by `lcg.HtmlGenerator.uri()`, which
    encodes it, so it must not be encoded.

    """
    ACTION = 'ACTION'
    """Link to a pytis record's action.

    Allows querying URIs for pytis actions.  The target of the URI provider
    request (the last argument of the provider call) is the
    `pytis.presentation.Action` instance.

    """
    IMAGE = 'IMAGE'
    """URI of an image which should be used to represent the field value.

    If an URI is returned by URI provider for this URI kind and given field, the
    field value is rendered as an image and the formatted text value of the
    field is used as image textual title.  If None is returned, the field value
    is not rendered as an image (the formatted textual value is displayed
    directly).

    """
    TOOLTIP = 'TOOLTIP'
    """URI for loading an asynchronous tooltip content for given field.

    If an URI is returned by URI provider for this URI kind and given field, the
    field will display the content loaded from this uri as a tooltip when the
    mouse hovers over the field value.  Any errors loading the URI are silently
    ignored and the tooltip is just not dispayed in this case.

    """
    PRINT = 'PRINT'
    """URI of a print field link for printable fields.

    If an URI is returned by URI provider for this URI kind and given field, the
    field will render a user interface control supposed to export the field's
    value into a PDF document.  The application is responsible for handling
    given URI by returning an 'application/pdf' content representing the printed
    field value.  If None is returned, the field is not supposed to be
    printable.  The provider will only be queried for fields with printable=True
    in their specification for this kind of URI.

    """


class Link:
    """Link representation for `uri_provider` returned value.

    The value returned by URI provider (function passed to the form constructor)
    is normally a string or unicode containing the URI.  If the URI provider
    wants to also specify the title or target of the link (as defined by the
    corresponding HTML A tag attributes) it may return an instance of this class
    instead of a string.

    """

    def __init__(self, uri, title=None, target=None):
        self._uri = uri
        self._title = title
        self._target = target

    def uri(self):
        return self._uri

    def title(self):
        return self._title

    def target(self):
        return self._target


def localizable_export(value, **kwargs):
    """Try to convert a pytis value into a corresponding `lcg.Localizable`.

    `lcg.LocalizableDateTime` instances may be included in LCG element's export
    result and will be automatically formatted according to the target locale
    during LCG export.  The function returns a string if the conversion is not
    possible (see below) or necessary (for null values).

    The conversion is applied only to base pytis.data.Date type and not to its
    descendants.  The derived classes may customize the export and since we are
    replacing the type's export here, the customized export would be ignored.
    Thus it is safer to limit special handling to direct pytis.data.Date
    instances here, although it is unpleasant that derived types are not
    localized automatically.

    Arguments:
      value: `pytis.data.Value` instance to be converted.

    """
    if value.value() is not None:
        type_cls = value.type().__class__
        if issubclass(type_cls, pd.Range):
            return tuple(localizable_export(pd.Value(value.type().base_type(), v))
                         for v in (value.value().lower(), value.value().upper()))
        elif type_cls in (pd.DateTime, pd.LocalDateTime):
            return lcg.LocalizableDateTime(value.value(), utc=value.type().utc())
        elif type_cls is pd.Date:
            return lcg.LocalizableDateTime(value.value())
        elif type_cls is pd.Time:
            return lcg.LocalizableTime(value.value().strftime('%H:%M:%S'))
        elif type_cls is pd.Monetary:
            return lcg.Monetary(value.value(), precision=value.type().precision())
        elif type_cls is pd.Float:
            return lcg.Decimal(value.value(), precision=value.type().precision())
        elif type_cls is pd.Integer:
            return lcg.Decimal(value.value())
        else:
            return value.export(**kwargs)
    else:
        return ''


class Content(pd.Type):
    """Data type for representation of lcg.Content within pytis fields.

    The type currently doesn't support DB serialization/deserialization and thus
    is only suitable for ineditable virtual fields.  It just allows to display
    arbitrary content in web forms.

    """
    pass


class Field:
    """Field value exporter for both read-only and editable field representations.

    An instance of this class represents a pytis form field an all kinds of
    pytis web forms.  It defines public methods and attributes to query field
    properties and methods `format` and `editor` which render the final HTML
    representation of the field (`format` renders the read-only representation
    and `editor` the editable field).  All public attributes must be treated as
    read-only!

    Subclasses of this class define specific kinds of fields with different user
    interface and behavior.  A new instance is created by the static method
    `create`, which automatically decides which particular subclass must be used
    for given field according to specification.

    """
    _JS_CLASS = 'pytis.Field'

    @staticmethod
    def create(row, spec, form, uri_provider, multirow=False, name=None, html_id=None):
        """Create a new instance of the corresponding Field subclass.

        Arguments:
          row: `pytis.presentation.PresentedRow` instance
          spec: `pytis.presentation.Field` specification instance of the field
            to create
          form: `pytis.web.Form` instance of the field's parent form
          uri_provider: URI provider function as described in `UriType` class
          multirow: boolean flag; True if the field appears in a multiline edit
            form, where the HTML field name and identifier must contain the row
            identification (will be suffixed by the exported row key value
            separated by a dash from the name and id of the field itself).  If
            False, no suffix is used.
          name (str): Explicit HTML name of the field's form controls (the
            field id by default), such as for the fields of nested rows.
          html_id (str): Explicit unique HTML id of the field (generated by
            default).

        """
        data_type = row.type(spec.id())
        if isinstance(data_type, NestedRowsType):
            cls = NestedRowsField
        elif isinstance(data_type, pd.Password):
            cls = PasswordField
        elif isinstance(data_type, pd.Color):
            cls = ColorField
        elif isinstance(data_type, pd.Binary) or spec.filename():
            cls = FileField
        elif isinstance(data_type, pd.DateRange):
            cls = DateRangeField
        elif isinstance(data_type, pd.Date):
            cls = DateField
        elif isinstance(data_type, pd.DateTime):
            cls = DateTimeField
        elif isinstance(data_type, Content):
            cls = ContentField
        elif isinstance(data_type, pd.Array):
            selection_type = spec.selection_type()
            if selection_type == SelectionType.CHECKLIST:
                cls = ChecklistField
            else:
                cls = ArrayField
        elif data_type.enumerator():
            selection_type = spec.selection_type()
            if selection_type == SelectionType.RADIO:
                cls = RadioField
            elif selection_type is None and isinstance(data_type, pd.Boolean):
                cls = CheckboxField
            else:
                # TODO: Use CodebookField for SelectionType.CODEBOOK and
                # SelectionType.LIST once it is fully implemented.  Until
                # then, ChoiceField makes the specifications usable on the web.
                cls = ChoiceField
        elif spec.text_format() == TextFormat.LCG:
            cls = StructuredTextField
        elif spec.text_format() == TextFormat.HTML:
            cls = HtmlField
        elif spec.height() > 1:
            cls = MultilineField
        elif isinstance(data_type, pd.Email):
            cls = EmailField
        elif isinstance(data_type, pd.String):
            cls = StringField
        elif isinstance(data_type, pd.Number):
            cls = NumericField
        else:
            cls = TextField
        return cls(row, spec, form, uri_provider, multirow=multirow, name=name, html_id=html_id)

    def __init__(self, row, spec, form, uri_provider, multirow=False, name=None, html_id=None):
        """Don't use directly - use 'Field.create()'."""
        from .form import ShowForm
        fid = spec.id()
        t = row.type(fid)
        self._html_id = html_id or "f%x" % id(self)
        self._name = name
        self._row = row
        self._form = form
        self._showform = isinstance(form, ShowForm)
        self._uri_provider = uri_provider
        self._format_cache = {}
        self._format_cache_context = None
        self._multirow = multirow
        self._key = row.data().key()[0].id()
        self._big = isinstance(t, (pd.Big, pd.Large))
        # All public attributes must be treated as read-only!
        self.id = fid
        self.type = t
        self.spec = spec
        # Duplicate selected specification options for simplified access
        self.style = spec.style()
        self.label = spec.label()
        self.column_label = spec.column_label()
        self.virtual = spec.virtual()

    def _format(self, context):
        """Return the formatted field value as a (localizable) string.

        This method is called as part of the public method `format` to provide
        the field's exported value.  The final result returned by `format` will
        also include the additional information returned by the method
        `_display` (if not None).  For fields represented by links, value
        returned by `_format` will be used as the link label and the `_display`
        result will be added outside the link.

        """
        value = self._row.format(self.id, export=localizable_export)
        if value and not isinstance(value, lcg.Localizable):
            numlines = len(value.splitlines())
            value = lcg.format_text(value)
            if numlines > 1:
                g = context.generator()
                height = self.spec.height()
                cls = 'multiline'
                style = None
                if self._showform and height > 1 and numlines > height + 2:
                    style = 'height: %dem;' % int(height * 1.4)
                    cls += ' scrolled'
                value = g.div(value, cls=cls, style=style)
        return value

    def _exported_value(self):
        invalid_string = self._row.invalid_string(self.id)
        if invalid_string is not None:
            return invalid_string
        else:
            return localizable_export(self._value())

    def _display(self, context):
        """Additional information about the field value (see `_format` for more info)."""
        return None

    def _value(self):
        """Return the field value as a 'pytis.data.Value' instance."""
        return self._row[self.id]

    def _editor_kwargs(self, context):
        """Return editor field keyword arguments as a dictionary.

        In this class the method returns the basic set of arguments common to
        all fields types.  Derived classes will usually just add field specific
        arguments (or may return completely different arguments when the field
        type requires it).

        """
        invalid = self._row.validation_error(self.id) is not None
        return dict(id=self.html_id(),
                    name=self.name(),
                    disabled=not self._row.editable(self.id) or None,
                    cls='invalid' if invalid else None,
                    aria_invalid='true' if invalid else None,
                    aria_describedby=self.error_html_id() if invalid else None)

    def _editor(self, context, **kwargs):
        """Return the field editor control as HTML string.

        The keyword arguments passed to this method are the values returned by
        `_editor_kwargs`.  This allows easier customization of the final result
        by independent overriding of either of the two methods.

        """
        return None

    def _validate(self, value, locale_data, **kwargs):
        return self._row.validate(self.id, value, **kwargs)

    def name(self):
        if self._name:
            return self._name
        name = self.id
        if self._multirow:
            key = self._row[self._key].export()
            if not key:
                key = 'pytis-inserted-row-%d' % self._row.inserted_row_number
            name += '-' + key
        return name

    def html_id(self):
        """Return the unique HTML identifier of the field."""
        html_id = self._html_id
        if self._multirow:
            html_id += '-' + self._row[self._key].export()
        return html_id

    def error_html_id(self):
        """Return the HTML identifier of the element displaying the field's validation error.

        The form displaying the error message gives the element this
        identifier and the field control refers to it as its description
        ('aria-describedby'), so that screen readers announce the error
        together with the field.

        """
        return self.html_id() + '-error'

    def indicate_not_null(self):
        """Return True if the field is NOT NULL (the value is required)."""
        return self.type.not_null()

    def label_in_front(self):
        """Return True if the label is in front of the field."""
        return True

    def validate(self, req, locale_data):
        """Validate the submitted field value and return `pytis.data.ValidationError` or None.

        Returns None if the field value in given request is valid.  Returns
        `pytis.data.ValidationError` if validation fails.

        The valid field value is propagated to the underlying
        `pytis.presentation.PresentedRow` instance as a side effect.  If the
        submitted value is invalid, it is also available later through
        `pytis.presentation.PresentedRow.invalid_string`.

        """
        error = self._validate(req.param(self.name()), locale_data)
        if error and error is self._row.validation_error(self.id) and self.type.not_null():
            # The invalid user input is not propagated to the row, so check the
            # input string (a tuple of strings for range fields) for emptiness.
            string = self._row.invalid_string(self.id)
            if not string or isinstance(string, tuple) and not any(string):
                # The data type's message "Empty value" alone doesn't tell the
                # user that the value is required (as in wx forms).
                error = pd.ValidationError(error.message() + ' (' +
                                           _("this field is mandatory") + ')')
        return error

    def format(self, context):
        """Return the exported read-only field representation."""
        if self._format_cache_context is not context:
            self._format_cache = {}
            self._format_cache_context = context
        field_value = self._value().value()
        try:
            value, info = self._format_cache[field_value]
        except (TypeError, KeyError):  # catch unhashable keys
            value = self._format(context)
            info = self._display(context)
            try:
                self._format_cache[field_value] = (value, info,)
            except TypeError:  # catch unhashable keys
                pass
        if self._uri_provider and (value or self._big):
            # Big values are not present in the select (value is None) but they may still
            # return URI (typically images).
            g = context.generator()
            src = self._uri_provider(self._row, UriType.IMAGE, self.id)
            if src:
                if info is not None:
                    value += ' (' + info + ')'
                    info = None
                value = g.img(src, alt=value)  # , cls=cls)
            if value:
                link = self._uri_provider(self._row, UriType.LINK, self.id)
                if link:
                    if callable(link):
                        kwargs = None  # Ignore array item links here
                    elif isinstance(link, str):
                        kwargs = dict(href=link)
                    else:
                        kwargs = dict(href=link.uri(), title=link.title(), target=link.target())
                    if kwargs:
                        tooltip_uri = self._uri_provider(self._row, UriType.TOOLTIP, self.id)
                        if tooltip_uri:
                            kwargs = dict(
                                kwargs,
                                onmouseover="pytis.show_tooltip(event, '%s')" % tooltip_uri,
                                onmouseout="pytis.hide_tooltip(this)",
                            )
                        value = g.a(value, **kwargs)
                if info is not None:
                    value += ' (' + info + ')'
        return value

    def editor(self, context):
        """Return the exported editable field control."""
        kwargs = self._editor_kwargs(context)
        return self._editor(context, **kwargs)

    def hidden(self, context):
        """Return a hidden form field for passing the current field value on form submission."""
        g = context.generator()
        return g.hidden(name=self.name(), value=self._exported_value())

    def state(self):
        """Return the string representation of field runtime filters and arguments state.

        We rely on the fact, that a stringified 'pytis.data.Operator' uniquely
        represents the corresponding runtime filter state.

        """
        if self.spec.runtime_filter() or self.spec.runtime_arguments():
            state = 'f=%s;a=%s' % (
                self._row.runtime_filter(self.id),
                self._row.runtime_arguments(self.id),
            )
        else:
            state = None
        return state

    def update_data(self, req, localize, state=None, send_value=False):
        """Return the field data for the AJAX form update response as a dictionary.

        The field must already be validated with the current request values.
        The result contains the field editability, the current value if it
        differs from the submitted value (only for computed fields unless
        'send_value' is true) and the new enumeration when the runtime filter
        or arguments changed (see `state()`).

        Arguments:
          req: The current request.
          localize: Function to localize the returned strings.
          state (str): The last state of the field known to the client (see
            `state()`) or None when not known.
          send_value (bool): Send the value also when the field is not
            computed, such as when the submitted value may be outdated.

        """
        row = self._row
        fid = self.id
        name = self.name()
        data = dict(editable=row.editable(fid))
        if ((self.spec.computer() or send_value) and row.invalid_string(fid) is None and
                not isinstance(self.type, pd.Binary)):
            exported_value = row[fid].export()
            localized_value = localize(localizable_export(row[fid]))
            # Values of disabled fields are not in the request, so send them always...
            if ((not req.has_param(name) or
                 req.param(name) not in (exported_value, localized_value))):
                data['value'] = exported_value
                data['localized_value'] = localized_value
        if state is not None:
            new_state = self.state()
            if new_state != state:
                enumeration = [(value, localize(label)) for value, label in row.enumerate(fid)]
                data['state'] = new_state
                data['enumeration'] = enumeration
                if isinstance(self.type, pd.Array) and self._uri_provider:
                    func = self._uri_provider(row, UriType.LINK, fid)

                    def link(value):
                        lnk = func(value)
                        if isinstance(lnk, Link):
                            return dict(href=lnk.uri(), title=localize(lnk.title()),
                                        target=lnk.target())
                        else:
                            return dict(href=lnk)
                    if func:
                        data['links'] = dict([(value, link(value))
                                              for (value, display) in enumeration])
        return data

    def javascript_constructor(self, context, form_id, layout_fields):
        """Return the JavaScript class name and constructor arguments of the field handler.

        Returns a pair (CLASS, ARGS), where CLASS is the name of the JavaScript
        class (string) and ARGS is a tuple of its constructor arguments.

        """
        return self._JS_CLASS, self._javascript_constructor_args(context, form_id, layout_fields)

    def javascript(self, context, form_id, layout_fields):
        """Return JavaScript code for creation of field handler instance."""
        g = context.generator()
        cls, args = self.javascript_constructor(context, form_id, layout_fields)
        return g.js_call("new %s" % cls, *args)

    def _javascript_constructor_args(self, context, form_id, layout_fields):
        active = self._row.depends(self.id, layout_fields)
        return (form_id, self.html_id(), self.name(), self.state(), active,
                self.indicate_not_null())


class TextField(Field):

    def _maxlen(self):
        return None

    def _autofill(self):
        autofill = self.spec.autofill()
        if callable(autofill):
            autofill = autofill(self._row)
        return autofill

    def _editor_kwargs(self, context):
        kwargs = super()._editor_kwargs(context)
        maxlen = self._maxlen()
        width = self.spec.width(maxlen)
        return dict(
            kwargs,
            # Use 'readonly' rather than 'disabled' for non-editable text fields.
            # Read-only fields are focusable, so the user (and the screen reader)
            # may read the value, and password managers may use them (such as the
            # login name in a password change form).  Note that the value of a
            # read-only field is submitted with the form, but the values of
            # non-editable fields are ignored in request processing anyway.
            disabled=None,
            readonly=kwargs['disabled'],
            autocomplete=self._autofill(),
            value=self._exported_value(),
            size=width,
            maxlength=maxlen,
            cls=((kwargs.get('cls') or '') + ' text-field' +
                 (' fullsize' if width and width >= 80 else '')).strip(),
        )

    def _editor(self, context, **kwargs):
        return context.generator().input(**kwargs)


class NumericField(TextField):

    def _validate(self, value, locale_data, **kwargs):
        if value:
            # Convert the value to 'C' locale formatting before validation.
            if isinstance(self.type, pd.Monetary):
                decimal_point = locale_data.mon_decimal_point
                thousands_sep = locale_data.mon_thousands_sep
            else:
                decimal_point = locale_data.decimal_point
                thousands_sep = locale_data.thousands_sep
            if thousands_sep:
                value = value.replace(thousands_sep, '')
            if decimal_point != '.':
                value = value.replace(decimal_point, '.')
        return super()._validate(value, locale_data, **kwargs)


class StringField(TextField):

    def _maxlen(self):
        return self.type.maxlen()


class PasswordField(StringField):
    _JS_CLASS = 'pytis.PasswordField'

    def _autofill(self):
        return (super()._autofill() or
                ('new-password' if self.type.verify() else 'current-password'))

    def _validate(self, value, locale_data, **kwargs):
        if self.type.verify():
            if isinstance(value, tuple) and len(value) == 2:
                value, kwargs['verify'] = value
            else:
                kwargs['verify'] = ''
        return super()._validate(value, locale_data, **kwargs)

    def _format(self, context):
        if self._showform:
            return None
        else:
            return super()._format(context)

    def _editor(self, context, **kwargs):
        g = context.generator()
        result = g.input(type='password', **kwargs)
        if self.type.verify():
            # Note, the 'confirm' substring in the id is important for Safari's password
            # suggestion functionality.
            kwargs['id'] += '-confirm-password'
            # Translators: Accessible label of password confirmation field (for entering
            # the password again to reveal possible typos.  Use imperative.
            # %s is replaced by the field label.
            label = _("Repeat %s", self.spec.label())
            result += g.br() + g.input(type='password', aria_label=label, **kwargs)
        return result


class EmailField(StringField):

    def _editor_kwargs(self, context):
        return dict(super()._editor_kwargs(context), type='email')


class MultilineField(Field):

    def _editor_kwargs(self, context):
        kwargs = super()._editor_kwargs(context)
        width = self.spec.width()
        return dict(
            kwargs,
            content=self._exported_value(),
            cols=width,
            rows=self.spec.height(),
            cls=((kwargs.get('cls') or '') + ' fullsize' if width >= 80 else '').strip() or None,
        )

    def _editor(self, context, **kwargs):
        return context.generator().textarea(**kwargs)


class StructuredTextField(MultilineField):

    def __init__(self, *args, **kwargs):
        self._parser = lcg.Parser()
        super().__init__(*args, **kwargs)

    def _format(self, context):
        blocks = self._parser.parse(context.localize(self._value().export()))
        if len(blocks) == 1 and isinstance(blocks[0], lcg.Paragraph):
            content = lcg.Container(blocks[0].content())
        else:
            content = lcg.Container(blocks)
        return context.generator().div(content.export(context))


class ContentField(MultilineField):

    def _format(self, context):
        content = self._value().value()
        return content.export(context)


class HtmlField(MultilineField):
    _JS_CLASS = 'pytis.HtmlField'

    class AcfRule:
        """A single ACF rule for CKEditor"""

        def __init__(self, elements, attributes=(), styles=(), classes=()):
            self.elements = elements
            self.attributes = attributes
            self.styles = styles
            self.classes = classes

        def __str__(self):
            res = " ".join(self.elements)
            if (self.attributes):
                res += " [" + ",".join(str(a) for a in self.attributes) + "]"
            if (self.styles):
                res += " {" + ", ".join(self.styles) + "}"
            if (self.classes):
                res += " (" + ", ".join(self.classes) + ")"
            return res

    class AcfRequiredAttribute:
        """Required attribute in ACF rule for CKEditor"""

        def __init__(self, attribute):
            self.attribute = attribute

        def __str__(self):
            return '!' + self.attribute

    def _format(self, context):
        exported = self._value().export()
        escape = not isinstance(exported, (lcg.HtmlEscapedUnicode, lcg.Concatenation))
        return lcg.HtmlEscapedUnicode(context.localize(exported), escape=escape)

    def _editor(self, context, **kwargs):
        content = super()._editor(context, **kwargs)
        if context.resource('ckeditor/ckeditor.js'):
            g = context.generator()
            context.resource('pytis-ckeditor.js')
            context.resource('swfobject.js')
            context.resource('flash.js')
            context.resource('ckeditor.css')
            context.resource('ASCIIMathML.js')
            toolbar = (
                ('clipboard', ('Cut', 'Copy', 'Paste', 'PasteText',  # 'PasteFromWord',
                               '-', 'Undo', 'Redo')),
                ('editing', ('Find', 'Replace', '-', 'SelectAll')),
                ('basicstyles', ('Bold', 'Italic', 'Underline',  # 'Strike',
                                 'Subscript', 'Superscript', '-', 'RemoveFormat')),
                ('tools', ('Source', 'Maximize', 'ShowBlocks', '-', 'About')),
                ('/', None),
                ('styles', ('Format', 'Language')),  # 'Font','FontSize')),
                ('paragraph', ('NumberedList', 'BulletedList', 'DefinitionList', '-',
                               'Outdent', 'Indent', '-', 'Blockquote', 'BlockquoteFooter', '-',
                               'JustifyLeft', 'JustifyCenter', 'JustifyRight', 'JustifyBlock',
                               # '-', 'BidiLtr','BidiRtl'
                               )),
                ('pytis', ('PytisImage', 'PytisAudio', 'PytisVideo', 'PytisResource',
                           'PytisExercise', 'PytisMathML')),
                ('links', ('Link', 'Unlink', 'Anchor', 'PytisIndexItem')),
                ('insert', ('Table', 'HorizontalRule', 'PageBreak', 'SpecialChar')),  # 'Smiley',
            )

            Rule = self.AcfRule
            R = self.AcfRequiredAttribute
            acf_rules = (
                # Text content
                # Links
                Rule(['a'], ['href', 'name', 'data-lcg-resource'],
                     classes=['lcg-video', 'lcg-audio']),
                Rule(['h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'h7', 'h8', 'h9'], ['align']),
                Rule(['p'], ['align']),
                Rule(['pre']),
                # Breaks and dividers
                Rule(['br']),
                Rule(['div'], styles=['page-break-after']),
                Rule(['hr']),
                # Tables and lists
                Rule(['table', 'tr', 'td'], ['align']),
                Rule(['table'], [R('data-lcg-transformations')]),
                Rule(['thead', 'tfoot', 'caption']),
                Rule(['th'], ['scope']),
                Rule(['ul', 'ol', 'dl', 'li', 'dt', 'dd']),
                # Quotations and footers
                Rule(['blockquote', 'footer']),
                # Inline markup
                Rule(['strong', 'em', 'u', 'strike', 'sub', 'sup']),
                # Pytis resources
                Rule(['a'], [R('href'), R('data-lcg-link-type')], classes=['lcg-image']),
                Rule(['img'], [R('src'), R('data-lcg-resource'), 'align', 'alt', 'title']),
                Rule(['a'], [R('href'), R('data-lcg-resource')], classes=['lcg-audio']),
                Rule(['a'], [R('href'), R('data-lcg-resource')], classes=['lcg-video']),
                Rule(['a'], [R('href'), R('data-lcg-resource')], classes=['lcg-resource']),
                # Exercises
                Rule(['pre'], classes=['lcg-exercise'],
                     attributes=['data-type', 'contenteditable'], styles=['display']),
                # Mathematics
                Rule(['span'], ['contenteditable'], styles=['display'], classes=['lcg-mathml']),
                Rule(['math'], ['contenteditable', 'xmlns'], styles=['display']),
                Rule(['maction', 'maligngroup', 'malignmark', 'menclose', 'merror', 'mfenced',
                      'mfrac', 'mglyph', 'mi', 'mlabeledtr', 'mlongdiv', 'mmultiscripts', 'mn',
                      'mo', 'mover', 'mpadded', 'mphantom', 'mroot', 'mrow', 'ms', 'mscarries',
                      'mscarry', 'msgroup', 'msline', 'mspace', 'msqrt', 'msrow', 'mstack',
                      'mstyle', 'msub', 'msup', 'msubsup', 'mtable', 'mtd', 'mtext', 'mtr',
                      'munder', 'munderover', 'semantics', 'annotation'], ['*']),
                # Language marking
                Rule(['*'], ['lang'], classes=['cke-explicit-language']),
                Rule(['span'], [R('lang')], classes=['cke-explicit-language']),
                # Figures and captions
                Rule(['figure'], ['data-lcg-align']),
                Rule(['figcaption']),
            )
            config = dict(
                toolbar=[i and dict(name=n, items=i) or n for n, i in toolbar],
                language=context.lang(),
                removePlugins='forms,image',
                contentsCss=context.uri(lcg.Stylesheet('ckeditor-content.css')),
                entities=False,
                entities_greek=False,
                entities_latin=False,
                entities_processNumerical=False,
                allowedContent="; ".join(str(x) for x in acf_rules),
            )
            html_id = self.html_id()
            if self._row.attachment_storage(self.id) is not None:
                from lcg import exercises
                config['extraPlugins'] = 'pytis-attachments'
                config['pytisFieldId'] = html_id
                config['lcgExerciseTypes'] = [(cls.__name__,
                                               context.localize(cls.name()),
                                               context.localize(cls.authoring().export(context)))
                                              for cls in (exercises.HiddenAnswers,
                                                          exercises.TrueFalseStatements,
                                                          exercises.MultipleChoiceQuestions,
                                                          exercises.GapFilling,
                                                          exercises.Selections,
                                                          exercises.WrittenAnswers,
                                                          exercises.NumberedCloze,
                                                          exercises.Cloze,
                                                          exercises.ModelCloze,
                                                          )]
            content += g.script(g.js_call('CKEDITOR.replace', html_id, config))
        return content


class DateTimeField(TextField):
    _JS_CLASS = 'pytis.DateTimeField'
    _WHITESPACE_AFTER_PUNCTUATION = re.compile(r'(?<=[^\w\s])\s+')

    def datetime_format(self, locale_data):
        if hasattr(self.type, 'exact') and not self.type.exact():  # for wiking.DateTime
            time_format = locale_data.time_format
        else:
            time_format = locale_data.exact_time_format
        return locale_data.date_format + ' ' + time_format

    def input_format(self, locale_data):
        """Return the format for parsing the user input normalized by 'normalize_input()'."""
        return self.normalize_input(self.datetime_format(locale_data))

    def normalize_input(self, string):
        """Return the user input 'string' without whitespace following punctuation.

        The locale formats may contain such whitespace (such as the Czech date
        format '%d. %m. %Y'), but the users may omit it on input.

        """
        return self._WHITESPACE_AFTER_PUNCTUATION.sub('', string)

    def _maxlen(self):
        # TODO: Respect date format!
        return 21

    def _editor(self, context, **kwargs):
        # The wrapper keeps the calendar button (added by JavaScript) next to the field.
        return context.generator().span(super()._editor(context, **kwargs), cls='calendar-field')

    def _javascript_constructor_args(self, context, form_id, layout_fields):
        locale_data = context.locale_data()
        return super()._javascript_constructor_args(context, form_id, layout_fields) + (dict(
            format=self.datetime_format(locale_data),
            day_names=[context.localize(lcg.week_day_name(i)) for i in range(7)],
            short_day_names=[context.localize(lcg.week_day_name(i, abbrev=True)) for i in range(7)],
            month_names=[context.localize(lcg.month_name(i)) for i in range(12)],
            short_month_names=[context.localize(lcg.month_name(i, abbrev=True)) for i in range(12)],
            first_week_day=locale_data.first_week_day,
        ),)

    def _validate(self, value, locale_data, **kwargs):
        if isinstance(value, tuple):
            value = tuple(v and self.normalize_input(v) for v in value)
        elif value:
            value = self.normalize_input(value)
        return super()._validate(value, locale_data,
                                 format=self.input_format(locale_data), **kwargs)


class DateField(DateTimeField):

    def datetime_format(self, locale_data):
        return locale_data.date_format

    def _maxlen(self):
        # TODO: Respect date format!
        return 12


class RangeField(Field):

    def _editor(self, context, value, id, **kwargs):
        g = context.generator()
        return lcg.concat([super()._editor(context, value=v, id=id_, **kwargs)
                           for v, id_ in zip(value or ('', ''), (id, id + '-upper'))],
                           separator=g.span('–', cls='range-field-separator'))

    def hidden(self, context):
        g = context.generator()
        return lcg.concat([
            g.hidden(name=self.name(), value=v)
            for v in localizable_export(self._value())
        ])


class DateRangeField(RangeField, DateField):
    pass


class TimeField(DateTimeField):

    def datetime_format(self, locale_data):
        return locale_data.exact_time_format


class ColorField(StringField):

    def _format(self, context):
        g = context.generator()
        color = self._value().export()
        return (g.span(color or '&nbsp;', cls="color-value") + ' ' +
                g.span('&nbsp;', cls="color-display", style="background-color: %s;" % color))


class CheckboxField(Field):
    _JS_CLASS = 'pytis.CheckboxField'

    def _format(self, context):
        # Translators: Boolean value display.  Should be Yes/No in the meaning True/False.
        return self._row.display(self.id) or self._row[self.id].value() and _("Yes") or _("No")

    def _editor(self, context, **kwargs):
        return context.generator().checkbox(value='T', checked=self._value().value(), **kwargs)

    def _validate(self, value, locale_data, **kwargs):
        if value is None:
            value = 'F'
        return super()._validate(value, locale_data, **kwargs)

    def indicate_not_null(self):
        return False

    def label_in_front(self):
        return False


class FileField(Field):
    """Field with uploadable/downloadable content.

    File fields are either binary fields or string fields with 'filename'
    specification.  When displayed, the user interface doesn't show the value
    itself, but provides a link to download it as a file.  When edited, the
    contents is uploaded as a file.

    """
    _JS_CLASS = 'pytis.FileField'

    def _validate(self, value, locale_data, **kwargs):
        if value is not None:
            kwargs = dict(kwargs, filename=value.filename(), mime_type=value.mime_type())
            value = value.file()
        elif not self._row.new():
            # The original file is kept if no file is uploaded to replace it,
            # so empty field is ok.
            return None
        return super()._validate(value, locale_data, **kwargs)

    def _format(self, context):
        value = self._value().value()
        if value:
            if hasattr(value, 'filename') and value.filename():
                return value.filename()
            filename = self._row.filename(self.id)
            if filename:
                return filename
            elif isinstance(self.type, pd.Image):
                # Translators: The label "image"/"file" is used in textual representation of binary
                # data values, usually as a link to download the actual binary file.
                return _("image")
            else:
                return _("file")
        else:
            return ""

    def _display(self, context):
        value = self._value().value()
        if value:
            return pytis.util.format_byte_size(len(value))
        else:
            return None

    def _editor(self, context, **kwargs):
        return context.generator().upload(size=50, **kwargs)

    def indicate_not_null(self):
        return self.type.not_null() and self._row.new()

    def validate(self, req, locale_data):
        if req.param(self.name()) is None:
            # Handle AJAX request for validation of file size (only
            # size is sent by the form to prevent uploading potentially
            # large files through AJAX requests before form submission).
            size = req.param('_pytis_file_size_' + self.name())
            if size and size.isdigit():
                size = int(size)
                if self.type.minlen() is not None and size < self.type.minlen():
                    error = _("Minimal size %(minlen)s not satisfied",
                              minlen=pytis.util.format_byte_size(self.type.minlen()))
                    return pd.ValidationError(error)
                if self.type.maxlen() is not None and size > self.type.maxlen():
                    error = _("Maximal size %(maxlen)s exceeded",
                              maxlen=pytis.util.format_byte_size(self.type.maxlen()))
                    return pd.ValidationError(error)
                return None
        return super().validate(req, locale_data)

    def hidden(self, context):
        raise NotImplementedError()


class EnumerationField(Field):

    def _format(self, context):
        fid = self.id
        if self._row.prefer_display(fid):
            return self._row.display(fid, export=localizable_export)
        if isinstance(self.type, pd.Boolean):
            # Boolean fields may be also rendered as radio, etc. when
            # selection_type is defined.
            value = self._row[fid].value() and _("Yes") or _("No")
        else:
            value = localizable_export(self._value())
        if self._showform:
            # The display value is returned by the _display method in this case...
            return value
        display = self._row.display(fid, export=localizable_export)
        if display and value:
            return context.generator().abbr(value, title=display)
        else:
            return value

    def _display(self, context):
        # Display is only shown in showform.  In other form types it is shown
        # as ABBR within the value (see _format).  This is quite a hack and
        # should probably be handled in the same way for all field types on the
        # level of the form.
        if self._showform and not self._row.prefer_display(self.id):
            return self._row.display(self.id, export=localizable_export) or None
        else:
            return None

    def _format_display_value(self, context, display):
        g = context.generator()
        if isinstance(display, lcg.Localizable):
            display = context.localize(display)
        return g.noescape(g.escape(display).replace(' ', '&nbsp;').replace("\n", "<br/>"))


class RadioField(EnumerationField):
    _JS_CLASS = 'pytis.RadioField'

    def _editor(self, context, id, **kwargs):
        g = context.generator()
        value = self._value()
        radios = []
        choices = self._row.enumerate(self.id, export=localizable_export)
        if not value.type().not_null():
            null_display = self.spec.null_display()
            if null_display:
                choices.insert(0, (None, null_display))
        if self.spec.orientation() == Orientation.VERTICAL or self.spec.height() > 1:
            wrap = g.div
        else:
            wrap = g.span
        for i, (val, display) in enumerate(choices):
            radio_id = id + '-' + str(i)
            radio = g.radio(value=self.type.export(val),
                            checked=(val == value.value()),
                            id=radio_id, **kwargs)
            label = g.label(self._format_display_value(context, display), radio_id)
            radios.append(wrap(radio + label))
        return wrap(radios, id=id, cls='radio-group')


class ChoiceField(EnumerationField):
    _JS_CLASS = 'pytis.ChoiceField'

    def _editor(self, context, **kwargs):
        g = context.generator()
        enumeration = self._row.enumerate(self.id, export=localizable_export)
        value = self._value().value()
        selected = []

        def is_selected(val):
            if val == value:
                selected.append(val)
                return True
            else:
                return False
        options = [g.option(self._format_display_value(context, display),
                            value=self.type.export(val), selected=is_selected(val))
                   for val, display in enumeration]
        if not self.type.not_null() or not selected:
            options.insert(0, g.option(self.spec.null_display() or g.noescape("&nbsp;"), value=""))
        return g.select(content=options, **kwargs)


class ArrayField(EnumerationField):

    def _validate(self, value, locale_data, **kwargs):
        if value:
            value = pytis.util.xtuple(value)
        else:
            value = ()
        return super()._validate(value, locale_data, **kwargs)

    def _format(self, context):
        g = context.generator()
        if self.spec.display():
            values = self._row.display(self.id, export=localizable_export, single=False)
        else:
            values = [v.export() for v in self._value().value()]
        return lcg.concat([g.span(value) for value in values], separator=', ')

    def _display(self, context):
        return None

    def _editor(self, context, **kwargs):
        raise NotImplementedError("Array field editing unsupported.")

    def hidden(self, context):
        g = context.generator()
        return lcg.concat([
            g.hidden(name=self.name(), value=value.export())
            for value in self._value().value()
        ])


class ChecklistField(ArrayField):
    _JS_CLASS = 'pytis.ChecklistField'

    def _format(self, context):
        if self._showform:
            return self._editor(context, id=self.html_id(), readonly=True)
        else:
            return super()._format(context)

    def _editor(self, context, id, name=None, disabled=None, readonly=False, cls=None,
                aria_invalid=None, aria_describedby=None):
        # TODO: Indicate the invalid state (aria_invalid, aria_describedby).
        g = context.generator()
        values = [v.value() for v in self._value().value() or ()]
        # URI provider must return a function of the array value for array fields.
        if self._uri_provider:
            uri_provider = self._uri_provider(self._row, UriType.LINK, self.id)
        else:
            uri_provider = None

        def checkbox(i, value, display):
            # Beware!  Any changes in checkbox rendering made here should be
            # also reflected in the javascript code rendering the items
            # dynamically on form changes.
            checkbox_id = id + '-' + str(i)
            checked = value in values
            if readonly:
                onchange = "this.checked=" + (checked and 'true' or 'false')
            else:
                onchange = None
            exported_value = self.type.inner_type().export(value)
            result = (g.checkbox(id=checkbox_id, name=name, value=exported_value, checked=checked,
                                 disabled=disabled, onchange=onchange) +
                      g.noescape('&nbsp;') +
                      g.label(self._format_display_value(context, display), checkbox_id))
            if uri_provider:
                uri = uri_provider(value)
                if uri:
                    if isinstance(uri, str):
                        link = g.a(exported_value, href=uri)
                    else:
                        link = g.a(exported_value, href=uri.uri(), title=uri.title(),
                                   target=uri.target())
                    result += (g.noescape('&nbsp;[') + link + g.noescape(']'))
            return result
        checkboxes = [g.div(checkbox(i, val, display))
                      for i, (val, display) in
                      enumerate(self._row.enumerate(self.id, export=localizable_export))]
        return g.div(checkboxes, id=id, cls='checkbox-group')


class CodebookField(EnumerationField, TextField):
    pass


class NestedRowsField(Field):
    """Field editing nested rows (see `pytis.presentation.NestedRows`) as a table.

    The table contains the column headings, one row for each nested row with
    the editors of its fields and a button invoking the menu of actions with
    the row (inserting a new row above or below, moving and removing the row)
    and the optional footer row with the fields of the main row given by the
    `footer` specification.  The button adding a new row at the end is in the
    last column of the footer row (or of an extra row when there is no
    footer).  The rows are added, moved and removed on the client side, the
    new rows are created from a template row and their values are then
    updated through the AJAX form update requests.

    The form controls of the nested rows are named '<field>/<token>/<column>',
    where the token ('r1', 'r2', ...) identifies the nested row within the
    form.  The tokens of the rows are submitted in the order of the rows as
    the values of the field named by the field id itself (one hidden control
    in each row and one empty hidden control to make the parameter present
    even when there are no rows).  The key of an existing nested row is
    submitted as '<field>/<token>/_key', the rows without a key are new.

    """
    _JS_CLASS = 'pytis.NestedRowsField'
    _TEMPLATE_TOKEN = '__row__'

    def __init__(self, row, spec, form, uri_provider, **kwargs):
        super().__init__(row, spec, form, uri_provider, **kwargs)
        nested_rows = spec.nested_rows()
        if nested_rows.name():
            view = row.resolver().get(nested_rows.name(), 'view_spec')
            columns = nested_rows.columns() or [c for c in view.columns()
                                                if c != nested_rows.binding_column()]
            self._column_specs = [view.field(c) for c in columns]
            self._checks = view.check()
        else:
            specs = dict((f.id(), f) for f in nested_rows.fields())
            columns = nested_rows.columns() or [f.id() for f in nested_rows.fields()]
            self._column_specs = [specs[c] for c in columns]
            self._checks = ()
        specs = dict((f.id(), f) for f in row.fields())
        footer = nested_rows.footer() or ()
        assert len(footer) <= len(columns), footer
        self._footer = [Field.create(row, specs[fid], form, uri_provider) if fid else None
                        for fid in footer]
        # Pairs (nested row, token) of the rows already identified by tokens.
        self._tokens = []
        self._last_token = 0

    def _token(self, row):
        # Return the token identifying given nested row in the form.
        for r, token in self._tokens:
            if r is row:
                return token
        self._last_token += 1
        token = 'r%d' % self._last_token
        self._tokens.append((row, token))
        return token

    def _prefix(self, token):
        # Return the prefix of the names of the form controls of the nested row.
        return '%s/%s/' % (self.name(), token)

    def _row_fields(self, row, token):
        # Return the Field instances of the columns of given nested row.
        prefix = self._prefix(token)
        return [Field.create(row, spec, self._form, self._uri_provider,
                             name=prefix + spec.id(),
                             html_id='%s-%s-%s' % (self.html_id(), token, spec.id()))
                for spec in self._column_specs]

    def _template_row(self):
        # Return a new nested row (not present in the nested rows) as a template.
        nested = self._row.nested(self.id)
        row = nested.append()
        nested.remove(row)
        return row

    def _read_rows(self, req):
        # Set the nested rows according to the request: their order, the
        # existing rows (identified by their key), the new rows and the
        # removed rows (missing in the request).
        name = self.name()
        current = self._row[self.id].value()
        rows = []
        tokens = []
        for token in pytis.util.xtuple(req.param(name)):
            if not re.match(r'^r\d+$', token or '') or token in tokens:
                # Ignore the empty value (see the class docstring) and invalid values.
                continue
            tokens.append(token)
            row = next((r for r, t in self._tokens if t == token), None)
            if row is None:
                key = req.param(self._prefix(token) + '_key')
                if key:
                    row = next((r for r in current if r.key()[0].export() == key), None)
                    if row is None:
                        # The row was removed in the meantime (or the key is invalid).
                        continue
                else:
                    row = self._row.nested(self.id).append()
                self._tokens.append((row, token))
                self._last_token = max(self._last_token, int(token[1:]))
            rows.append(row)
        self._row[self.id] = tuple(rows)

    def _check_row(self, row):
        # Perform the integrity checks of the nested rows specification.  Return
        # the error message or None.
        for check in self._checks:
            result = check(row)
            if result is not None:
                # The result is a field id, a message or a pair (field id, message).
                if isinstance(result, (tuple, list)):
                    msg = result[1]
                elif result in [f.id() for f in row.fields()]:
                    msg = None
                else:
                    msg = result
                return msg or _("Invalid value")
        return None

    def validate(self, req, locale_data):
        self._read_rows(req)
        errors = []
        for i, row in enumerate(self._row[self.id].value(), 1):
            row_errors = []
            for field in self._row_fields(row, self._token(row)):
                if row.editable(field.id):
                    error = field.validate(req, locale_data)
                    if error:
                        row_errors.append(lcg.concat(field.column_label or field.label, ': ',
                                                     error.message()))
            if not row_errors:
                error = self._check_row(row)
                if error:
                    row_errors.append(error)
            errors.extend(lcg.concat(_("Row %d", i), ': ', error) for error in row_errors)
        for field in self._footer:
            if field and self._row.editable(field.id):
                error = field.validate(req, locale_data)
                if error:
                    errors.append(lcg.concat(field.label, ': ', error.message()))
        if not errors:
            error = self.type.check_constraints(self._row[self.id].value())
            if error:
                errors.append(error.message())
        if errors:
            return pd.ValidationError(lcg.concat(errors, separator='; '))
        return None

    def update_data(self, req, localize, state=None, send_value=False):
        return dict(editable=self._row.editable(self.id))

    def nested_update_data(self, req, localize, states):
        """Return the AJAX form update data of the fields of the nested rows and footer.

        Returns a dictionary of the update data (see `Field.update_data()`)
        keyed by the names of the fields of the nested rows and of the footer
        fields.  The values are sent also for non-computed fields of the rows
        created in the browser from the template row (as the template values
        may be outdated) and for non-editable fields.

        Arguments:
          req: The current request.
          localize: Function to localize the returned strings.
          states (dict): The field states sent by the client keyed by field names.

        """
        result = {}
        for row in self._row[self.id].value():
            token = self._token(row)
            new = req.has_param(self._prefix(token) + '_new')
            for field in self._row_fields(row, token):
                data = field.update_data(req, localize, states.get(field.name()),
                                         send_value=new or not row.editable(field.id))
                error = row.validation_error(field.id)
                if error:
                    data['error'] = localize(error.message())
                result[field.name()] = data
        for field in self._footer:
            if field:
                result[field.name()] = field.update_data(req, localize, states.get(field.name()))
        return result

    def _export_row(self, context, row, token, editable, template=False):
        g = context.generator()
        fields = self._row_fields(row, token)
        if editable:
            cells = [g.td(field.editor(context)) for field in fields]
            prefix = self._prefix(token)
            hidden = g.hidden(name=self.name(), value=token)
            if template:
                # Marks the rows created in the browser (see 'nested_update_data()').
                hidden += g.hidden(name=prefix + '_new', value='1')
            elif not row.new():
                hidden += g.hidden(name=prefix + '_key', value=row.key()[0].export())
            label = _("Row actions")
            cells.append(g.td(hidden + g.button(g.span('', cls='actions-icon', aria_hidden='true'),
                                                type='button', cls='row-menu', title=label,
                                                aria_label=label, aria_haspopup='true'),
                              cls='row-menu'))
        else:
            cells = [g.td(field.format(context)) for field in fields]
        return g.tr(cells, data_token=token)

    def _export_footer(self, context, editable):
        # The button adding a new row at the end is in the last column (of the
        # row menu buttons) of the footer row (an extra row if there is no footer).
        g = context.generator()
        cells = []
        for i, field in enumerate(self._footer):
            if field is None:
                if i + 1 < len(self._footer) and self._footer[i + 1]:
                    # The label of the following field in the empty cell on its left.
                    cells.append(g.td(g.label(self._footer[i + 1].label,
                                              self._footer[i + 1].html_id()), cls='label'))
                else:
                    cells.append(g.td(''))
            elif editable:
                cells.append(g.td(field.editor(context)))
            else:
                cells.append(g.td(field.format(context)))
        cells.extend(g.td('') for i in range(len(self._column_specs) - len(cells)))
        if editable:
            label = _("Add a new row at the end")
            cells.append(g.td(g.button(g.span('', cls='create-icon', aria_hidden='true'),
                                       type='button', cls='add-row', title=label,
                                       aria_label=label),
                              cls='row-menu'))
        return g.tfoot(g.tr(cells))

    def _export_table(self, context, editable):
        g = context.generator()
        rows = self._row[self.id].value()
        headings = [g.th(spec.column_label() or spec.label(), scope='col')
                    for spec in self._column_specs]
        if editable:
            headings.append(g.th('', scope='col'))
        return g.table(
            (g.thead(g.tr(headings)),
             g.tbody([self._export_row(context, row, self._token(row), editable)
                      for row in rows]),
             self._export_footer(context, editable) if self._footer or editable else ''),
            cls='nested-rows-table',
        )

    def _format(self, context):
        return self._export_table(context, editable=False)

    def _editor(self, context, id, name, disabled, cls, aria_invalid=None, aria_describedby=None):
        # The errors of the fields of the rows are indicated individually.
        g = context.generator()
        editable = not disabled
        content = [g.hidden(name=self.name(), value=''), self._export_table(context, editable)]
        if editable:
            items = [lcg.PopupMenuItem(label, callback='pytis.NestedRowsField.row_action',
                                       callback_args=(action,))
                     for action, label in (('insert-above', _("Insert row above")),
                                           ('insert-below', _("Insert row below")),
                                           ('move-up', _("Move up")),
                                           ('move-down', _("Move down")),
                                           ('remove', _("Remove row")))]
            template = self._export_row(context, self._template_row(), self._TEMPLATE_TOKEN,
                                        editable, template=True)
            content.extend((
                g.template(g.table(g.tbody(template))),
                lcg.widgets.PopupMenu(items, label=_("Row actions")).export(context),
            ))
        return g.div(content, id=id, cls=' '.join(c for c in ('nested-rows', cls) if c))

    def _javascript_constructor_args(self, context, form_id, layout_fields):
        args = super()._javascript_constructor_args(context, form_id, layout_fields)
        template_row = self._template_row()
        footer_ids = [f.id for f in self._footer if f]
        # All fields of the nested rows trigger form updates when some fields of
        # the main row depend on the nested rows.
        active = self._row.depends(self.id, list(layout_fields) + footer_ids)
        columns = []
        for field in self._row_fields(template_row, self._TEMPLATE_TOKEN):
            cls, field_args = field.javascript_constructor(context, form_id,
                                                           [s.id() for s in self._column_specs])
            # The fifth argument is the 'active' flag (see 'pytis.Field').
            columns.append((cls, field_args[:4] + (field_args[4] or active,) + field_args[5:]))
        footer = [f.javascript_constructor(context, form_id, layout_fields)
                  for f in self._footer if f]
        return args + (self._TEMPLATE_TOKEN, columns, footer)
