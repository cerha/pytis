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

import re
import sys
import textwrap

import pytis
import pytis.util

_ = pytis.util.translations('pytis-data')


class Reference(object):
    """Resolved reference to a view or its part found in a help text."""

    VIEW = 'view'
    FIELD = 'field'
    ACTION = 'action'
    PROFILE = 'profile'
    BINDING = 'binding'

    def __init__(self, source, target, text, spec_name=None, kind=None, identifier=None,
                 title=None, error=None):
        """Arguments:

          source (str): The whole reference as written in the text (without
            the backticks).
          target (str): The target part of the reference (before the first space).
          text (Optional[str]): Custom text displayed instead of the title
            (after the first space) or None.
          spec_name (Optional[str]): Name of the referred specification.
          kind (Optional[str]): One of the kind constants of this class.
          identifier (Optional[str]): Identifier of the field, action, profile
            or binding within the specification (None for the view itself).
          title (Optional[str]): Current title of the view or label of its part.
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
        if self.identifier:
            return '%s-%s' % (self.kind, self.identifier)
        return None

    def uri(self):
        """Return the help URI of the referred view or its part."""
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

    """
    _MATCHER = re.compile(r'`([A-Za-z_][\w.]*)(?: +([^`]+?))? *`')

    _KINDS = {
        'actions': Reference.ACTION,
        'profiles': Reference.PROFILE,
        'bindings': Reference.BINDING,
    }

    def __init__(self):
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


def field_help(field, spec_name=None):
    """Return the complete help text of a field as LCG structured text.

    The text is composed of the field description (`Field.descr()`), the
    descriptions of its computers (`Computer.descr()`) for the field value,
    editability, visibility, codebook selection restriction and integrity
    check and texts generated automatically from the specification where
    possible (a mandatory field, a value taken from a codebook, a field which
    can not be edited).  Each computer description forms a paragraph starting
    with a label of the property it describes.

    Returns the text with references unresolved (to be processed by
    `References.lcg_text()`, `plain_text()` or `formatted_text()` as needed)
    or None when there is nothing to say.

    Arguments:
      field (pytis.presentation.Field): The field specification.
      spec_name (Optional[str]): Name of the specification containing the
        field (needed to describe the codebook of a 'CbComputer' fully).

    """
    import pytis.presentation
    import pytis.data

    def descr(computer):
        if isinstance(computer, pytis.presentation.Computer):
            return computer.descr()
        return None

    def codebook_text(computer):
        # Return the automatic description of a 'CbComputer'.
        references = References()
        codebook = None
        view_spec = references._view_spec(spec_name) if spec_name else None
        cbfield = view_spec and view_spec.field(computer.field())
        if cbfield and cbfield.codebook():
            cb_view_spec = references._view_spec(cbfield.codebook())
            if cb_view_spec and cb_view_spec.field(computer.column()):
                codebook = cbfield.codebook()
        if codebook:
            return _("The value is taken from the column %(column)s of the record selected "
                     "in the field %(field)s.",
                     column='`%s.%s`' % (codebook, computer.column()),
                     field='`%s`' % computer.field())
        else:
            return _("The value is taken from the record selected in the field %s.",
                     '`%s`' % computer.field())

    paragraphs = []
    if field.descr():
        paragraphs.append(field.descr())
    computer = field.computer()
    editable = field.editable()
    ftype = field.type()  # The type class or instance (if given).
    if isinstance(ftype, pytis.data.Type):
        not_null, ftype = ftype.not_null(), ftype.__class__
    else:
        not_null = field.type_kwargs().get('not_null', False)
    if (not_null and computer is None and editable is not False and
            not (ftype and issubclass(ftype, (pytis.data.Serial, pytis.data.Boolean)))):
        # A boolean field always has a value, a serial is assigned automatically.
        paragraphs.append(_("The field is mandatory."))
    if isinstance(computer, pytis.presentation.CbComputer) and not computer.descr():
        computation = codebook_text(computer)
    else:
        computation = descr(computer)
    restriction = [text for text in (descr(field.runtime_filter()),
                                     descr(field.runtime_arguments())) if text]
    for label, text in (
            (_("Computation:"), computation),
            (_("Availability:"), (
                _("The value can not be changed.") if editable is False else
                descr(editable)
            )),
            (_("Visibility:"), descr(field.visible())),
            (_("Selection restriction:"), '\n\n'.join(restriction)),
            (_("Check:"), descr(field.check())),
    ):
        if text:
            paragraphs.append(_concat('*', label, '* ', text))
    if not paragraphs:
        return None
    return _concat(*paragraphs, separator='\n\n')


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
