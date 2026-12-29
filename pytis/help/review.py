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

"""Review of the changes of the help texts of an application.

The help texts written by the authors of the application (the help of the
views, the descriptions of fields, actions etc. and the topics) are dumped by
`help_texts()` for two versions of the application (such as two commits of
its repository) and the dumps are compared by `diff_html()`.

The parts of the application without a description are found by
`described_items()` and summarized by `coverage_report()`.

"""

from __future__ import unicode_literals

import difflib
import re
import xml.sax.saxutils

import lcg
import pytis
import pytis.presentation
import pytis.util

from pytis.presentation.descriptions import Descriptions, HelpText, source_text
from pytis.presentation.references import displayed_query_fields
from pytis.util import log, OPERATIONAL, translations

from .help import HelpTopics, application_help_dir, related_spec_names

_ = translations('pytis-data')


def _view_spec(spec_name):
    # Return the view specification or None if not available.
    try:
        return pytis.config.resolver.get(spec_name, 'view_spec')
    except Exception as e:
        # Any error of an application specification must not stop the processing.
        log(OPERATIONAL, "Specification %s not available:" % spec_name, e)
        return None


def _spec_names(topics, spec_names, topic_names):
    # Return the names of the specifications selected by the arguments (see
    # 'help_texts()') without duplicates.
    if spec_names is None and topic_names is None:
        result = [spec._spec_name() for name, spec in pytis.config.resolver.walk()
                  if spec.public]
    else:
        result = list(spec_names or ())
        for name in topic_names or ():
            for spec_name in topics.spec_names(name):
                result.append(spec_name)
                result.extend(related_spec_names(spec_name))
    seen = set()
    return [name for name in result if not (name in seen or seen.add(name))]


def _spec_texts(spec_name, lang, localize):
    # Return the help texts of given specification as a list of dumped items.
    view_spec = _view_spec(spec_name)
    if view_spec is None:
        return []

    descriptions = Descriptions()

    def item(kind, identifier, title, *contents, **kwargs):
        column_label = kwargs.get('column_label')
        return dict(source=spec_name, kind=kind, id=identifier,
                    title=localize(title) if title else None,
                    column_label=localize(column_label) if column_label else None,
                    text=source_text(lcg.coerce(contents), lang))
    return (
        [item('view', None, view_spec.title(),
              HelpText(view_spec.help(), spec_name) if view_spec.help() else None)] +
        [item('field', f.id(), f.label(), *descriptions.field(f, spec_name, properties=False),
              column_label=(f.column_label() if localize(f.column_label() or '') !=
                            localize(f.label() or '') else None))
         for f in view_spec.fields()] +
        [item('query-field', f.id(), f.label(),
              *descriptions.field(f, spec_name, properties=False, query=True))
         for f in displayed_query_fields(view_spec)] +
        [item('checks', None, None, *descriptions.record_checks(view_spec, spec_name))] +
        [item('row-styles', None, None,
              descriptions.styles(view_spec.row_styles() or view_spec.row_style(), spec_name))] +
        [item('profile', p.id(), p.title(), *descriptions.profile(p, spec_name))
         for p in view_spec.profiles().unnest()] +
        [item('action', a.id(), a.title(), *descriptions.action(a, spec_name))
         for a in view_spec.actions(unnest=True)] +
        [item('binding', b.id(), b.title(), *descriptions.binding(b, spec_name))
         for b in view_spec.bindings()]
    )


def _application_styles():
    # Return the shared styles of the application (see 'Application.styles()').
    try:
        return tuple(pytis.config.resolver.specification('Application').styles())
    except Exception as e:
        # Any error of an application specification must not stop the dump.
        log(OPERATIONAL, "Application specification not available:", e)
        return ()


def help_texts(spec_names=None, topic_names=None, lang=None):
    """Return the help texts of the application as a list of items.

    The texts are those displayed by the application help: the help of the
    views (`ViewSpec.help()`), the descriptions of their fields (including
    the descriptions of the field computers, see `Descriptions.field()`), record
    checks, profiles, actions and side forms and the topics of the
    application help (see `HelpTopics`).  The texts are in the form in which
    they are written, with the references unresolved (see `source_text()`).
    No database access is needed.

    Arguments:
      spec_names (Sequence[str]): Return only the texts of given
        specifications.
      topic_names (Sequence[str]): Return only given topics and the texts of
        their views and of the views directly related to them (together with
        'spec_names' if given).  All topics (including the index) and all
        public specifications are returned when both 'spec_names' and
        'topic_names' are None.
      lang (str): Language of the translatable texts, the current
        environment language by default.

    Each item is a dictionary with the keys 'source' (the name of the
    specification or the topic file such as 'help/statements.txt'), 'kind'
    ('topic', 'styles', 'view', 'field', 'query-field', 'checks',
    'row-styles', 'profile', 'action' or 'binding'),
    'id' (the identifier of the field, profile, action or side form, None
    for the other kinds), 'title' (the title of the described object, the
    label of a field, or None), 'column_label' (the column label of a field
    when it differs from its label, otherwise None) and 'text' (the text,
    empty when there is none).  The items with
    empty texts are included to make the additions and removals of the
    texts apparent.  The items (source, kind, id) are unique.

    """
    if lang is None:
        lang = pytis.util.environment_language()
    localize = lcg.Localizer(lang, translation_path=pytis.util.translation_path()).localize
    topics = HelpTopics(application_help_dir())
    selected = _spec_names(topics, spec_names, topic_names)
    if spec_names is None and topic_names is None:
        topic_names = topics.names()
        result = [dict(source='help/index.txt', kind='topic', id=None, title=None,
                       text=topics.text())] if topics.text() is not None else []
        result.append(dict(source='Application', kind='styles', id=None, title=None,
                           text=source_text(lcg.coerce(
                               [Descriptions().styles(_application_styles())]), lang)))
    else:
        topic_names = topic_names or ()
        result = []
    result.extend(dict(source='help/' + topics.filename(name), kind='topic', id=None,
                       title=topics.title(name), text=topics.text(name))
                  for name in topic_names)
    for spec_name in selected:
        result.extend(_spec_texts(spec_name, lang, localize))
    return result


def described_items(spec_names=None, topic_names=None):
    """Return the parts of the views which should be described by their author.

    The items are the views, their fields, query fields, profiles, actions
    and side forms.
    The fields without a label are left out, as they are mostly technical and
    not displayed to the user.  No database access is needed.

    Arguments:
      spec_names, topic_names: Limit the views as in `help_texts()`.

    Returns a list of tuples (source, kind, id, described), where 'source' is
    the name of the specification, 'kind' is 'view', 'field',
    'query-field', 'profile', 'action' or 'binding', 'id' is the identifier of the part (None for a
    view) and 'described' is true when it has a description written by the
    author.  The details generated from the specification are not considered a
    description.

    """
    result = []
    for name in _spec_names(HelpTopics(application_help_dir()), spec_names, topic_names):
        view_spec = _view_spec(name)
        if view_spec is None:
            continue
        # The label of a field defaults to its identifier.
        fields, query_fields = [
            [f for f in x if any(label and label != f.id()
                                 for label in (f.label(), f.column_label()))]
            for x in (view_spec.fields(), displayed_query_fields(view_spec))
        ]
        result.append((name, 'view', None, bool(view_spec.help())))
        for kind, items in (
                ('field', fields),
                ('query-field', query_fields),
                ('profile', view_spec.profiles().unnest()),
                ('action', view_spec.actions(unnest=True)),
                ('binding', view_spec.bindings()),
        ):
            result.extend((name, kind, x.id(), bool(x.descr())) for x in items)
    return result


def coverage_report(items, details=False):
    """Return a report of the missing descriptions as a list of lines.

    The report contains the numbers of the parts without a description by
    their kind and by the view, starting by the views with the most of them.

    Arguments:
      items: The result of `described_items()`.
      details (bool): If true, list also the particular parts without a
        description.

    """
    result = ['%-11s %8s %8s %8s' % ('', 'total', 'missing', 'covered')]
    for kind in ('view', 'field', 'query-field', 'profile', 'action', 'binding'):
        described = [x[3] for x in items if x[1] == kind]
        if described:
            result.append('%-11s %8d %8d %7d%%' % (
                kind, len(described), described.count(False),
                100 * described.count(True) // len(described),
            ))
    missing = {}
    for source, kind, identifier, described in items:
        if not described:
            missing.setdefault(source, []).append((kind, identifier))
    if missing:
        result.append('')
    for source in sorted(missing, key=lambda source: (-len(missing[source]), source)):
        result.append('%6d  %s' % (len(missing[source]), source))
        if details:
            result.extend('        ' + (kind if identifier is None else
                                        '%s %s' % (kind, identifier))
                          for kind, identifier in missing[source])
    return result


def _words(text):
    # Split text to words, whitespace and other characters for the diff.
    return re.findall(r'\w+|\s+|[^\w\s]', text, re.UNICODE)


def _changes(old, new):
    # Generate the triples (equal, removed, added) of the parts of the texts as HTML.
    escape = xml.sax.saxutils.escape
    a, b = _words(old), _words(new)
    for tag, i1, i2, j1, j2 in difflib.SequenceMatcher(None, a, b, autojunk=False).get_opcodes():
        yield tag == 'equal', escape(''.join(a[i1:i2])), escape(''.join(b[j1:j2]))


def _del(html):
    return '<del>%s</del>' % html if html else ''


def _ins(html):
    return '<ins>%s</ins>' % html if html else ''


def _inline_diff(old, new):
    # Return the HTML of the new text with the removed and added parts marked.
    return ''.join(added if equal else _del(removed) + _ins(added)
                   for equal, removed, added in _changes(old, new))


def _diff(old, new):
    # Return the HTML of the old and new text with the differences marked.
    changes = list(_changes(old, new))
    return (''.join(removed if equal else _del(removed) for equal, removed, added in changes),
            ''.join(added if equal else _ins(added) for equal, removed, added in changes))


_STYLE = '''
body { font-family: -apple-system, system-ui, sans-serif; font-size: 14px; margin: 1em; }
table { border-collapse: collapse; width: 100%; table-layout: fixed; }
th, td { border: 1px solid #ccc; padding: .3em .5em; vertical-align: top; text-align: left;
         overflow-wrap: anywhere; }
th { background: #eee; position: sticky; top: 0; }
col.source { width: 22%; } col.text { width: 39%; }
td.text { white-space: pre-wrap; }
.reference { font-family: monospace; font-size: .9em; color: #555; margin-top: .3em; }
summary { cursor: pointer; color: #666; }
.column-label { color: #666; }
tr.added td.new { background: #f0fff0; }
tr.removed td.old { background: #fff0f0; }
del { background: #fcc; color: #900; }
ins { background: #cfc; color: #060; text-decoration: none; }
'''


def diff_html(old, new, lang=None):
    """Return an HTML page with the changes of the help texts.

    Arguments:
      old (Sequence[dict]): The items of the original texts as returned by
        `help_texts()` (typically read from a file saved by the command
        'dump' of `pytis.help.__main__`).
      new (Sequence[dict]): The items of the changed texts.
      lang (str): Language of the page, the current environment language by
        default.

    The page contains a table of the changed texts (the original and the new
    text side by side with the changes marked by color), including the added
    and removed texts.  The first column shows the label of the item (and
    the column label of a field) with its changes marked the same way,
    followed by the reference to the item as written in the help texts (such
    as 'module.View.field' or 'module.View.actions.id', the topics by their
    file names).  The
    items with unchanged texts and labels are left out.  The same change in
    several specifications (typically of a text inherited from a common base
    class) forms one row listing all of them.

    """
    if lang is None:
        lang = pytis.util.environment_language()
    localize = lcg.Localizer(lang, translation_path=pytis.util.translation_path()).localize
    escape = xml.sax.saxutils.escape
    # The help item referred to as in the help texts (see `References`).
    paths = {
        'field': '%s.%s',
        'query-field': '%s.query_fields.%s',
        'profile': '%s.profiles.%s',
        'action': '%s.actions.%s',
        'binding': '%s.bindings.%s',
    }

    def key(item):
        return (item['source'], item['kind'], item['id'])

    def values(item):
        # The compared values of an item: the text and the labels.
        if item is None:
            return ('', None, None)
        return (item['text'], item['title'], item.get('column_label'))

    def source_list(kind, identifier, sources):
        # Many sources (views inheriting the text) are collapsed after the first few.
        names = [escape(paths[kind] % (source, identifier) if kind in paths else source)
                 for source in sources]
        html = ['<br>'.join(names[:3])]
        if len(names) > 4:
            html.append('<details><summary>%s</summary>%s</details>' % (
                escape(localize(_("%d more", len(names) - 3))), '<br>'.join(names[3:])))
        elif len(names) == 4:
            html.append('<br>' + names[3])
        return ''.join(html)

    def labels(kind, old_title, new_title, old_column_label, new_column_label):
        # The title (label) with the column label and their changes marked.
        if kind in ('checks', 'row-styles', 'styles'):
            return escape(localize({'checks': _("Record checks"),
                                    'row-styles': _("Row highlighting"),
                                    'styles': _("Highlighting")}[kind]))
        html = _inline_diff(old_title or '', new_title or '')
        if old_column_label or new_column_label:
            html += '<br><span class="column-label">%s: %s</span>' % (
                escape(localize(_("Column"))),
                _inline_diff(old_column_label or '', new_column_label or ''))
        return html

    old_items = dict((key(item), item) for item in old)
    new_keys = set(key(item) for item in new)
    # The new items in their order followed by the removed ones.
    pairs = [(old_items.get(key(item)), item) for item in new]
    pairs += [(item, None) for item in old if key(item) not in new_keys]
    # The same change of an inherited item in several views forms one row.
    changes = {}
    order = []
    for old_item, new_item in pairs:
        item = new_item or old_item
        old_values, new_values = values(old_item), values(new_item)
        if old_values != new_values:
            change = (item['kind'], item['id'], old_values, new_values)
            if change not in changes:
                changes[change] = []
                order.append(change)
            changes[change].append(item['source'])

    rows = []
    for change in order:
        kind, identifier, (old_text, old_title, old_column_label), \
            (new_text, new_title, new_column_label) = change
        sources = changes[change]
        old_html, new_html = _diff(old_text, new_text)
        cls = ('added' if new_text and not old_text else
               'removed' if old_text and not new_text else 'changed')
        rows.append('<tr class="%s">%s</tr>' % (cls, ''.join(
            '<td class="%s">%s</td>' % pair for pair in (
                ('source', '<div class="title">%s</div><div class="reference">%s</div>' % (
                    labels(kind, old_title, new_title, old_column_label, new_column_label),
                    source_list(kind, identifier, sources))),
                ('text old', old_html),
                ('text new', new_html),
            ))))
    headings = (_("Source"), _("Original text"), _("New text"))
    title = localize(_("Changes of the help texts"))
    return ''.join((
        '<!DOCTYPE html>\n<html lang="%s">\n<head>\n' % lang,
        '<meta charset="utf-8">\n<title>%s</title>\n' % escape(title),
        '<style>%s</style>\n</head>\n<body>\n' % _STYLE,
        '<h1>%s</h1>\n' % escape(title),
        '<p>%s</p>\n' % escape(localize(_("Changed texts: %d", len(rows)))),
        '<table>\n<colgroup>%s</colgroup>\n' % ''.join(
            '<col class="%s">' % cls
            for cls in ('source', 'text', 'text')),
        '<thead><tr>%s</tr></thead>\n' % ''.join(
            '<th>%s</th>' % escape(localize(h)) for h in headings),
        '<tbody>\n%s\n</tbody>\n</table>\n' % '\n'.join(rows),
        '</body>\n</html>\n',
    ))
