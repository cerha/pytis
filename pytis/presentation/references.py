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
The descriptions generated from the specifications are built by
`pytis.presentation.descriptions`.

"""

from __future__ import unicode_literals

import re

import pytis
import pytis.presentation
import pytis.util

_ = pytis.util.translations('pytis-data')


def displayed_query_fields(view_spec):
    """Return the query fields displayed to the user in the order of their panel.

    Arguments:
      view_spec (pytis.presentation.ViewSpec): The view specification.

    Returns a list of `pytis.presentation.Field` instances, empty when the view
    has no query fields.

    """
    query_fields = view_spec.query_fields()
    if not query_fields:
        return []
    fields = {f.id(): f for f in query_fields.fields() if f.visible() is not False}
    layout = query_fields.view_spec_kwargs()['layout']
    if callable(layout):
        # The specification of the query form allows methods as `Specification`.
        layout = layout()
    if isinstance(layout, (tuple, list)):
        layout = pytis.presentation.VGroup(*layout)
    return [fields[x] for x in layout.order() if x in fields]


class Reference(object):
    """Resolved reference to a view, its part or a topic found in a help text."""

    VIEW = 'view'
    FIELD = 'field'
    QUERY_FIELD = 'query-field'
    ACTION = 'action'
    PROFILE = 'profile'
    BINDING = 'binding'
    TOPIC = 'topic'

    def __init__(self, source, target, text, spec_name=None, kind=None, identifier=None,
                 title=None, error=None, topic_uri='help:topic/'):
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
          topic_uri (str): Prefix of the help URI of a topic, see `References`.

        """
        self.source = source
        self.target = target
        self.text = text
        self.spec_name = spec_name
        self.kind = kind
        self.identifier = identifier
        self.title = title
        self.error = error
        self._topic_uri = topic_uri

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
            return self._topic_uri + self.identifier
        uri = 'help:spec/' + self.spec_name
        if self.identifier:
            uri += '#' + self.anchor()
        return uri

    def label(self):
        """Return the displayed text: the custom text or the current title."""
        return self.text or self.title

    def lcg_text(self):
        """Return the LCG structured text link replacing the reference in the text.

        An unresolved reference is replaced by its text (or the target when
        the text is not given) to keep the text readable.

        """
        if self.error:
            return self.text or self.target
        # The label of an LCG link can't contain brackets nor the pipe.
        return '[%s %s]' % (self.uri(), re.sub(r'[\[\]|]', '', self.label()))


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
        'query_fields': Reference.QUERY_FIELD,
        'actions': Reference.ACTION,
        'profiles': Reference.PROFILE,
        'bindings': Reference.BINDING,
    }

    def __init__(self, topics=None, topic_uri='help:topic/'):
        """Arguments:

          topics (Optional[Dict[str, str]]): The titles of the topics of the
            application help by their names.  A reference to a single name in
            a text outside specifications refers to the topic of that name.
          topic_uri (str): Prefix of the help URIs of the topics (followed by
            their names).

        """
        self._topics = topics or {}
        self._topic_uri = topic_uri
        self._view_specs = {}
        self._references = []

    def view_spec(self, spec_name):
        """Return the `ViewSpec` instance of given specification or None if not available."""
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
        view_spec = self.view_spec(spec_name)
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
            if kind == Reference.QUERY_FIELD:
                for field in displayed_query_fields(view_spec):
                    if field.id() == identifier:
                        return (kind, identifier, field.label() or field.column_label())
                return None
            elif kind == Reference.ACTION:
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
            if self.view_spec(name) is not None:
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
                                      identifier=identifier, title=title,
                                      topic_uri=self._topic_uri)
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

        See `Reference.lcg_text()`.  The titles in the result are not
        translatable any more, `pytis.presentation.descriptions.HelpText`
        keeps them translatable.

        """
        return ''.join(part.lcg_text() if isinstance(part, Reference) else part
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


def _concat(*items, **kwargs):
    # Concatenate texts keeping translatable texts translatable.
    try:
        import lcg
    except ImportError:
        return kwargs.get('separator', '').join(items)
    else:
        return lcg.concat(*items, **kwargs)
