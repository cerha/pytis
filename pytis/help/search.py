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

"""Searching in the help of a Pytis application.

The help is searched using an index created in advance by the command
`python -m pytis.help index`, typically during the deployment of the
application.  Creating it requires the instances of all specifications, which
would take too much time and memory in the running application.  The help
browser only offers searching when there is an index created from the
current sources (see `HelpIndex.load()`).

"""

from __future__ import unicode_literals

import hashlib
import io
import json
import os
import re
import sys
import unicodedata

import lcg
import pytis
import pytis.util

from pytis.presentation.descriptions import Descriptions, HelpText, field_label, formatted_text
from pytis.presentation.references import displayed_query_fields
from pytis.util import log, OPERATIONAL, translations

_ = translations('pytis-data')

unistr = type('')  # Python 2/3 transition hack.

RESULT_KINDS = {
    'topic': _("Topic"),
    'guide': _("User guide"),
    'view': _("Form"),
    'field': _("Field"),
    'query-field': _("Query field"),
    'profile': _("Profile"),
    'action': _("Action"),
    'binding': _("Side form"),
}
"""User visible names of the kinds of the searched items (see `index_items()`)."""

RESULT_LIMIT = 50
"""Maximal number of the displayed search results."""


def result_texts(query, count):
    """Return the texts of the page with the search results as a dictionary.

    Arguments:
      query (str): The searched text.
      count (Union[int, str]): Number of the displayed results.

    The keys 'none', 'all' and 'limited' are the summaries displayed when
    nothing is found, when all results are displayed and when there may be more
    of them.  The key 'untitled' is the title of the items without a title and
    'more' follows the list of the views when it is not complete.

    """
    return dict(
        none=_("Nothing found for “%(query)s”.", query=query),
        all=_("Results for “%(query)s”: %(count)s", query=query, count=count),
        limited=_("First %(count)s results for “%(query)s”.  Enter more words to "
                  "narrow the search.", query=query, count=count),
        untitled=_("Untitled"),
        more=_("and others"),
    )


def fold(text):
    """Return the text without diacritics and in lower case.

    Whitespace is reduced to single spaces.  The search in the displayed page
    ('pytis-find.js') treats the texts the same way.

    """
    return ' '.join(''.join(_fold_char(char) for char in text).split())


def _fold_char(char):
    return ''.join(c for c in unicodedata.normalize('NFD', char)
                   if not unicodedata.combining(c)).lower()


def index_items(spec_names, topics, guide, lang=None, errors=None):
    """Return the searched items of the help as a list of dictionaries.

    Arguments:
      spec_names (Sequence[str]): Names of the specifications.
      topics (HelpTopics): The topics of the application help.
      guide (lcg.ContentNode): The root node of the Pytis user guide.
      lang (str): Language of the translatable texts, the current environment
        language by default.
      errors (Optional[Dict[str, Exception]]): Dictionary to be filled by the
        exceptions of the specifications which can not be loaded, by
        specification name.  Such specifications are always left out (and
        logged).

    The items have the keys 'kind' ('topic', 'guide', 'view', 'field',
    'query-field', 'profile', 'action' or 'binding'), 'title' and 'text' (plain
    text without formatting).  The items of the kinds 'topic' and 'guide' have the key
    'uri' (URI of the help page), the others the keys 'id' (identifier of the
    field, profile etc., None for a view) and 'specs' (names of the
    specifications containing the item).  An item inherited by several
    specifications without a change is only present once.

    """
    lang = lang or pytis.util.environment_language()
    localize = lcg.Localizer(lang, translation_path=pytis.util.translation_path()).localize
    descriptions = Descriptions()
    result = []
    inherited = {}

    def text(*contents):
        content = lcg.coerce([x for x in contents if x])
        return ' '.join(formatted_text(content, width=sys.maxsize, lang=lang)[0].split())

    def page(kind, uri, title, content):
        result.append(dict(kind=kind, uri=uri, title=localize(title), text=text(content)))

    def item(spec_name, kind, identifier, title, *contents):
        title, content = localize(title or ''), text(*contents)
        if title or content:
            key = (kind, identifier, title, content)
            if key not in inherited:
                inherited[key] = dict(kind=kind, id=identifier, title=title, text=content,
                                      specs=[])
                result.append(inherited[key])
            inherited[key]['specs'].append(spec_name)

    if topics.index_content():
        page('topic', 'help:application',
             _("%s application help", pytis.config.application_name), topics.index_content())
    for name in topics.names():
        page('topic', topics.uri(name), topics.title(name), topics.content(name))
    for node in guide.linear():
        page('guide', node.id(), node.title(), node.content())
    for name in spec_names:
        try:
            view_spec = pytis.config.resolver.get(name, 'view_spec')
        except Exception as e:
            # Any error of an application specification must not stop the indexing.
            log(OPERATIONAL, "Specification %s not available:" % name, e)
            if errors is not None:
                errors[name] = e
            continue
        item(name, 'view', None, view_spec.title(),
             HelpText(view_spec.help(), name) if view_spec.help() else None,
             *descriptions.record_checks(view_spec, name))
        for kind, fields in (('field', view_spec.fields()),
                             ('query-field', displayed_query_fields(view_spec))):
            for f in fields:
                # The label defaults to the identifier in fields not displayed to the user.
                if any(label and label != f.id() for label in (f.label(), f.column_label())):
                    item(name, kind, f.id(), field_label(f, localize), *descriptions.field(
                        f, name, properties=False, query=(kind == 'query-field')))
        for p in view_spec.profiles().unnest():
            item(name, 'profile', p.id(), p.title(), *descriptions.profile(p, name))
        for a in view_spec.actions(unnest=True):
            item(name, 'action', a.id(), a.title(), *descriptions.action(a, name))
        for b in view_spec.bindings():
            if b.name():
                item(name, 'binding', b.id(), b.title(), *descriptions.binding(b, name))
    return result


def _sources():
    # Generate the names of the files from which the help is created.  The user
    # interface and tests don't influence the help texts, so the index remains
    # valid when they change.
    user_interface = os.path.join(os.path.dirname(os.path.abspath(pytis.__file__)), 'form')
    tests = re.compile(r'(tests|(test|conftest|test_.*|.*_test)\.py)$')
    packages = ['pytis'] + [name.split('.')[0] for name in pytis.config.search_modules or ()]
    directories = [(os.path.dirname(os.path.abspath(__import__(name).__file__)), '.py')
                   for name in sorted(set(packages))]
    directories.append((pytis.util.user_guide_dir(), '.txt'))
    for directory, extension in directories:
        for path, subdirs, files in os.walk(directory):
            subdirs[:] = [name for name in sorted(subdirs) if not tests.match(name)
                          and os.path.join(path, name) != user_interface]
            for name in sorted(files):
                if (name.endswith(extension) and not name.startswith('.')
                        and not tests.match(name)):
                    yield os.path.join(path, name)


def _word_patterns(words, prefixes):
    # Return the regular expressions matching the searched words (returned by
    # 'fold()').  The words match also inside other words.  If 'prefixes' is
    # true, a word also matches whole words with the same beginning (two
    # thirds of its length, at least 4 characters), such as other forms of the
    # word and words derived from it.
    if not prefixes:
        return [re.escape(word) for word in words]
    return ['(?<![a-z0-9])%s[a-z0-9]*|%s' % (
        re.escape(word[:max((2 * len(word) + 2) // 3, 4)]), re.escape(word)) for word in words]


class HelpResult(object):
    """Help item found by `HelpIndex.search()`."""

    def __init__(self, item, words, specs=(), more=False, prefixes=False):
        """Arguments:

          item (dict): The found item, see `index_items()`.
          words (Sequence[str]): The searched words as returned by `fold()`.
          specs (Sequence[Tuple[str, str]]): Names and titles of the views
            containing the item (empty for the items which are not part of a
            view).
          more (bool): True when the item is contained in other views too.
          prefixes (bool): True when the item only contains words beginning
            the same way as the searched words, see `HelpIndex.search()`.

        """
        self.kind = item['kind']
        self.title = item['title']
        self.specs = specs
        self.more = more
        self._item = item
        self._words = words
        self._prefixes = prefixes

    def uri(self, spec_name=None):
        """Return the URI of the item within given view (the first one by default)."""
        if not self.specs:
            return self._item['uri']
        uri = 'help:spec/' + (spec_name or self.specs[0][0])
        if self._item['id'] is not None:
            uri += '#%s-%s' % (self.kind, self._item['id'])
        return uri

    def excerpt(self, length=200):
        """Return the part of the text around the first of the searched words.

        Returns a list of pairs (text, found), where 'found' is true for the
        parts of the text matching the searched words.

        """
        text = self._item['text']
        folded, positions = [], []
        for i, char in enumerate(text):
            for c in _fold_char(char):
                folded.append(c)
                positions.append(i)
        folded = ''.join(folded)
        pattern = '|'.join(_word_patterns(sorted(self._words, key=len, reverse=True),
                                          self._prefixes))
        matches = [(positions[m.start()], positions[m.end() - 1] + 1)
                   for m in re.finditer(pattern, folded)]
        start = max(matches[0][0] - length // 3, 0) if matches else 0
        if start:
            # Start by a whole word.
            start = text.rfind(' ', 0, start) + 1
        end = start + length
        end = len(text) if end >= len(text) else max(text.rfind(' ', 0, end), start + 1)
        result = [('\u2026 ', False)] if start else []
        position = start
        for match_start, match_end in matches:
            if match_end > end:
                break
            if match_start > position:
                result.append((text[position:match_start], False))
            result.append((text[match_start:match_end], True))
            position = match_end
        if position < end:
            result.append((text[position:end], False))
        if end < len(text):
            result.append((' \u2026', False))
        return result


class HelpIndex(object):
    """Index for searching in the help of the application."""

    _VERSION = 1

    def __init__(self, items):
        """Arguments:

          items (Sequence[dict]): The searched items, see `index_items()`.

        """
        self._items = items
        self._folded = None

    @staticmethod
    def _filename(directory, lang):
        return os.path.join(directory, 'search-index.%s.json' % lang)

    @classmethod
    def _signature(cls, directory):
        # Return a string changing with the sources of the help.
        digest = hashlib.sha1()
        filenames = list(_sources())
        if os.path.isdir(directory):
            filenames.extend(os.path.join(directory, name) for name in sorted(os.listdir(directory))
                             if name.endswith('.txt') and not name.startswith(('.', '_')))
        for filename in filenames:
            with io.open(filename, 'rb') as f:
                digest.update(f.read())
        return digest.hexdigest()

    @classmethod
    def load(cls, directory, lang=None):
        """Return the index saved by `save()` or None.

        Arguments:
          directory (Optional[str]): The application help directory.
          lang (str): Language of the index, the current environment language
            by default.

        None is returned when the index doesn't exist or when the sources of
        the help have changed since its creation.

        """
        if not directory:
            return None
        filename = cls._filename(directory, lang or pytis.util.environment_language())
        if not os.path.exists(filename):
            log(OPERATIONAL, "Help search not available, no index:", filename)
            return None
        try:
            with io.open(filename, encoding='utf-8') as f:
                data = json.load(f)
            if data['version'] == cls._VERSION and data['signature'] == cls._signature(directory):
                return cls(data['items'])
        except (EnvironmentError, ValueError, KeyError, TypeError) as e:
            log(OPERATIONAL, "Unable to read the help search index:", (filename, e))
            return None
        log(OPERATIONAL, "Help search not available, the index is obsolete:", filename)
        return None

    def save(self, directory, lang=None):
        """Save the index to the application help directory and return the file name."""
        if not os.path.isdir(directory):
            os.makedirs(directory)
        filename = self._filename(directory, lang or pytis.util.environment_language())
        data = dict(version=self._VERSION, signature=self._signature(directory),
                    items=self._items)
        # Running applications must not read a partially written file.
        with io.open(filename + '.tmp', 'w', encoding='utf-8') as f:
            f.write(unistr(json.dumps(data, ensure_ascii=False, separators=(',', ':'))))
        if os.name == 'nt' and os.path.exists(filename):
            os.remove(filename)
        os.rename(filename + '.tmp', filename)
        return filename

    def _match(self, item, title, text, patterns):
        # Return the pair (rank, names of the views) of an item matching all
        # patterns or (None, ()).  See 'search()' for the order of the ranks.
        specs = item.get('specs', ())
        others = [pattern for pattern in patterns if not pattern.search(title)]
        if not others:
            return 0, specs
        if len(others) < len(patterns) and item['kind'] != 'view':
            # Words such as "invoice date" may mean the field of a view.
            matching = [name for name in specs if all(
                pattern.search(self._views.get(name, ('', ''))[1]) for pattern in others)]
            if matching:
                return 1, matching
        if all(pattern.search(text) for pattern in others):
            return 2, specs
        return None, ()

    def search(self, query, has_access, preferred=(), limit=RESULT_LIMIT):
        """Return the items containing all words of the query.

        The case and diacritics are ignored and the words may be parts of
        longer words.  An item of a view is also found when some of the words
        are in its title and the others in the title of the view.  These items
        are followed by the items containing only words with the same
        beginning (two thirds of the searched word, at least 4 characters) in
        place of some of the words, which covers most of the inflected and
        derived words regardless of the language.

        Arguments:
          query (str): The searched words.
          has_access (Callable[[str], bool]): Function returning true if the
            user has access to the specification of given name.  It is only
            called for the returned items, as it may need to create the
            specification.
          preferred (Container[str]): Names of the specifications (such as
            those in the menu) whose items are returned before the others of
            the same relevance.
          limit (int): Maximal number of the returned items.

        Returns a list of `HelpResult` instances: first the items with all
        words in the title, then in the title and the title of the view and
        finally in the text.  The pages precede the parts of the views within
        each of these groups.  The items containing only words with the same
        beginning follow in the same order.

        """
        words = fold(query).split()
        if not words:
            return []
        if self._folded is None:
            self._folded = [(fold(item['title']), fold(item['text'])) for item in self._items]
            self._views = dict((name, (item['title'], title))
                               for item, (title, text) in zip(self._items, self._folded)
                               if item['kind'] == 'view' for name in item['specs'])
        phrase = ' '.join(words)
        patterns = [(prefixes, [re.compile(pattern) for pattern in _word_patterns(words, prefixes)])
                    for prefixes in (False, True)]
        found = []
        for item, (title, text) in zip(self._items, self._folded):
            for prefixes, words_ in patterns:
                rank, specs = self._match(item, title, text, words_)
                if rank is not None:
                    specs = sorted(specs, key=lambda name: name not in preferred)
                    found.append(((prefixes, rank, item['kind'] not in ('topic', 'guide', 'view'),
                                   title != phrase, bool(specs) and specs[0] not in preferred,
                                   title), item, specs))
                    break
        result = []
        for key, item, specs in sorted(found, key=lambda x: x[0]):
            if 'specs' in item:
                accessible = []
                for name in specs:
                    if has_access(name):
                        accessible.append((name, self._views.get(name, (name, ''))[0]))
                        if len(accessible) > 3:
                            break
                if not accessible:
                    continue
                result.append(HelpResult(item, words, accessible[:3], more=len(accessible) > 3,
                                         prefixes=key[0]))
            else:
                result.append(HelpResult(item, words, prefixes=key[0]))
            if len(result) == limit:
                break
        return result
