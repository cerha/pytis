# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2012-2017 OUI Technology Ltd.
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

"""Classes for management and generation of help for Pytis applications.

Help texts are stored in the database and edited by help administrator.

This module includes the following classes:

`HelpUpdater` -- Create/update initial help texts in the database according
to specifications.

`HelpGenerator` -- Generate a final help page contents according to the
texts defined in the database.

The last important part of the pytis help system is the user interface for
management of the help texts in the database by help administrators.  This
is defined in `pytis.defs.help.Help` (and can be used as `help.Help` when
`pytis.defs` is in resolver search path).

"""
from __future__ import print_function
from __future__ import unicode_literals

from future import standard_library

import io
import os
import re
import sys
import lcg
import pytis
import pytis.data as pd
import pytis.form
import pytis.util
import pytis.presentation
from pytis.api import app

from pytis.util import find, log, OPERATIONAL, translations, xtuple, ProgramError

from pytis.presentation.descriptions import (
    Descriptions, HelpText, field_label, field_properties, field_type_label, property_legend,
)
from pytis.presentation.references import Reference, References, displayed_query_fields
from pytis.presentation.spec import function_help

from .search import HelpIndex, RESULT_KINDS, RESULT_LIMIT, index_items, result_texts

standard_library.install_aliases()
import urllib.parse  # noqa: E402

_ = translations('pytis-data')

unistr = type(u'')  # Python 2/3 transition hack.


def application_help_dir():
    """Return the directory of the application help files (or None).

    It is given by the configuration option 'help_dir', the directory 'help'
    next to the configuration file by default.  It contains the topics (see
    `HelpTopics`), the screenshots of the application (the recipes in
    'screenshots.py' and the images in 'img') and the index for searching (see
    `HelpIndex`).

    """
    if pytis.config.help_dir:
        return pytis.config.help_dir
    config_file = pytis.config.config_file
    if not config_file:
        return None
    return os.path.join(os.path.dirname(os.path.abspath(config_file)), 'help')


class HelpTopics(object):
    """The topics of the application help or of the Pytis user guide.

    A topic is a general chapter of the application help, typically
    describing an agenda (the work with several views forming a whole), but
    also the background automation, the concepts etc.  It is a file of LCG
    structured text 'NAME.txt' in the application help directory (see
    `application_help_dir()`).  The title is taken from the first heading of
    the file (the file name when the file starts by no heading).  The topic
    refers to the views it describes by references to the views (such as
    `` `module.View` ``, references to their fields or actions don't count).

    The file 'index.txt' (if present) is the introduction of the application
    help (the title of the page is the title of the application help, so the
    index starts by no heading).  Its references to the topics by their
    names (such as `` `statements` ``) determine their order, the topics not
    referred from the index follow in alphabetical order (all of them when
    there is no index).  Topics may refer to each other the same way.

    A topic may be divided into subtopics.  It is then a subdirectory 'NAME'
    and its file 'index.txt' is the text of the topic, which determines the
    order of the subtopics.  Other subdirectories (without 'index.txt') and
    other files (such as images) are ignored.  The names must be unique in the
    whole help.

    The Pytis user guide is read the same way (see
    `pytis.util.user_guide_dir()`), its index starts by a heading.

    """
    # The heading may be preceded by comments.
    _HEADING = re.compile(r'\A(?:[ \t]*\n|#.*\n)*(=+) +(.+?) +\1[ \t]*(?:\n|\Z)')

    def __init__(self, directory, uri='help:topic/'):
        """Arguments:

          directory (Optional[str]): The application help directory.  There are
            no topics when it is None or doesn't exist.
          uri (str): Prefix of the help URIs of the topics.

        """
        self._uri = uri
        self._pages = {}
        self._filenames = {}
        self._children = {}
        self._index = None
        if directory and os.path.isdir(directory):
            if os.path.isfile(os.path.join(directory, 'index.txt')):
                self._index = self._read_page(directory, 'index.txt', None)
            self._read_directory(directory)
        self._titles = dict((name, title) for name, (title, text) in self._pages.items())
        self._unindexed = []
        for parent, names in self._children.items():
            page = self._pages[parent] if parent else self._index
            referred = [r.identifier for r in self._references(page[1])
                        if r.kind == Reference.TOPIC] if page else []
            indexed = [name for i, name in enumerate(referred)
                       if name in names and name not in referred[:i]]
            others = sorted(name for name in names if name not in indexed)
            self._children[parent] = indexed + others
            if page:
                self._unindexed.extend(others)
        self._names = self._linear()
        self._spec_names = dict(
            (name, [r.spec_name for r in self._references(self._pages[name][1])
                    if r.kind == Reference.VIEW])
            for name in self._names
        )

    def _read_directory(self, directory, parent=None):
        # Read the topics from given directory.  'parent' is the name of the
        # topic to which the directory belongs.
        path = parent and os.path.dirname(self._filenames[parent]) + '/' or ''
        names = self._children[parent] = []
        for item in sorted(os.listdir(os.path.join(directory, path))):
            name, ext = os.path.splitext(item)
            filename = path + item
            subdirectory = os.path.isfile(os.path.join(directory, filename, 'index.txt'))
            if subdirectory:
                name = item
                filename += '/index.txt'
            if item.startswith(('_', '.')) or not subdirectory and (
                    ext != '.txt' or name == 'index'):
                continue
            if name in self._pages:
                log(OPERATIONAL, "Duplicate name of a help topic:", filename)
                continue
            self._pages[name] = self._read_page(directory, filename, name)
            self._filenames[name] = filename
            names.append(name)
            if subdirectory:
                self._read_directory(directory, name)

    def _read_page(self, directory, filename, name):
        # Return the title (the name by default) and the text without the heading.
        with io.open(os.path.join(directory, filename), encoding='utf-8') as f:
            text = f.read()
        match = self._HEADING.match(text)
        if match:
            return match.group(2), text[match.end():]
        return name, text

    def _linear(self, parent=None):
        result = []
        for name in self.children(parent):
            result.append(name)
            result.extend(self._linear(name))
        return result

    def _references(self, text):
        return [x for x in References(self._titles, topic_uri=self._uri).split(text)
                if isinstance(x, Reference)]

    def names(self):
        """Return the names of the topics in their order, each followed by its subtopics."""
        return self._names

    def children(self, name=None):
        """Return the names of the subtopics of given topic (the main topics when None)."""
        return self._children.get(name, [])

    def uri(self, name):
        """Return the help URI of given topic."""
        return self._uri + name

    def filename(self, name):
        """Return the file name of given topic relative to the help directory."""
        return self._filenames[name]

    def title(self, name=None):
        """Return the title of given topic.

        Returns the title of the index when 'name' is None (None when there is
        no index or it has no heading).

        """
        if name is None:
            return self._index and self._index[0]
        return self._titles[name]

    def unindexed(self):
        """Return the names of the topics not referred from the index of their directory."""
        return [name for name in self._names if name in self._unindexed]

    def spec_names(self, name):
        """Return the names of the specifications of the views of given topic."""
        return self._spec_names[name]

    def topics(self, spec_name):
        """Return the names of the topics describing given view."""
        return [name for name in self._names if spec_name in self._spec_names[name]]

    def text(self, name=None):
        """Return the source text of given topic (without the heading).

        Returns the text of the index when 'name' is None (None when there is
        no index).

        """
        if name is None:
            return self._index and self._index[1]
        return self._pages[name][1]

    def _content(self, text):
        references = References(self._titles, topic_uri=self._uri)
        return lcg.Container(HelpText(text, references=references).content())

    def content(self, name):
        """Return the content of given topic as 'lcg.Content'."""
        return self._content(self._pages[name][1])

    def index_content(self):
        """Return the content of the index as 'lcg.Content' or None when there is no index."""
        return self._index and self._content(self._index[1])

    def references(self, names=None):
        """Return the references found in the topics and the index.

        Arguments:
          names (Optional[Sequence[str]]): Names of the topics to check.  All
            topics and the index are checked when None.

        Returns a list of pairs (filename, reference), where 'filename' is
        the name of the file containing the reference relative to the help
        directory (such as 'help/statements.txt').

        """
        pages = [(self._filenames[name], self._pages[name][1])
                 for name in (self._names if names is None else names)]
        if self._index and names is None:
            pages.insert(0, ('index.txt', self._index[1]))
        return [('help/' + filename, r) for filename, text in pages
                for r in self._references(text)]


def related_spec_names(spec_name):
    """Return the names of the views directly related to given view.

    The related views are the side forms, the codebooks and the views linked
    from the fields.

    """
    try:
        view_spec = pytis.config.resolver.get(spec_name, 'view_spec')
    except pytis.util.ResolverError:
        return []
    names = [b.name() for b in view_spec.bindings()]
    for f in list(view_spec.fields()) + displayed_query_fields(view_spec):
        names.append(f.codebook())
        names.extend(link.name() for link in f.links())
    return [name for name in names if name]


def create_index(lang=None):
    """Create the index for searching in the help of the application.

    Arguments:
      lang (Optional[str]): Language of the index, the environment language by
        default.

    The index is saved to the application help directory (see
    `application_help_dir()`).  Only the specifications and the help files are
    read.  No running application nor database access is needed, unless the
    specifications themselves need it.  Those which can not be loaded are left
    out.  The classes with a name starting with an underscore are considered
    private even when they don't set the attribute `public` (as in
    `pytis.specifications`).

    Returns a tuple (filename, number of items, errors), where errors is a
    dictionary of the exceptions of the specifications which could not be
    loaded, by specification name.

    """
    directory = application_help_dir()
    errors = {}
    items = index_items([spec._spec_name() for name, spec in pytis.config.resolver.walk()
                         if spec.public and not name.split('.')[-1].startswith('_')],
                        HelpTopics(directory), HelpGenerator().user_guide(), lang=lang,
                        errors=errors)
    return HelpIndex(items).save(directory, lang=lang), len(items), errors


class HelpUpdater(object):
    """Create/update initial help texts in the database according to specifications.

    The initial help contents is created automatically based on the information
    available in specifications.  It is supposed to be further edited and
    maintained by help administrator.  The contents of the database must be
    regularly synchronized with the specifications after changes in the
    application, so that new objects (views, fields, profiles etc.) get visible
    in the help database, old objects are removed and changed or renamed objects
    are updated.

    """

    def __init__(self):
        self._menu_help_data = pd.dbtable('e_pytis_help_menu', ('fullname', 'content',
                                                                'changed', 'removed'))
        self._spec_help_data = pd.dbtable('e_pytis_help_spec', ('spec_name', 'description',
                                                                'help', 'changed', 'removed'))
        self._spec_help_items_data = pd.dbtable('e_pytis_help_spec_items',
                                                ('item_id', 'spec_name', 'kind',
                                                 'identifier', 'content', 'changed', 'removed'))
        self._done = {}

    def _row(self, data, **kwargs):
        data.select(condition=pd.AND(*[pd.EQ(k, v) for k, v in self._values(data, **kwargs)]))
        row = data.fetchone()
        data.close()
        return row

    def _values(self, data, **kwargs):
        return [(k, pd.Value(data.find_column(k).type(), v)) for k, v in kwargs.items()]

    def _update(self, data, key, **kwargs):
        row = self._row(data, **key)
        rowdata = self._values(data, changed=False, removed=False, **kwargs)
        if row is None:
            data.insert(pd.Row(self._values(data, **key) + rowdata))
        elif not row['changed'].value() and any([row[k].value() != v.value() for k, v in rowdata]):
            data.update((row[0],), pd.Row(rowdata))

    def _update_spec_help(self, spec_name):
        if self._done.get(spec_name):
            return
        self._done[spec_name] = True
        resolver = pytis.config.resolver
        try:
            view_spec = resolver.get(spec_name, 'view_spec')
        except pytis.util.ResolverError as e:
            print(e)
            return
        help_text = (view_spec.help() or '').strip() or None
        # The description is a part of the help now (the column is only kept
        # for descriptions edited by hand in the database).
        self._update(self._spec_help_data, dict(spec_name=spec_name),
                     description=None, help=help_text)
        data = self._spec_help_items_data
        for kind, items in (('field', view_spec.fields()),
                            ('profile', view_spec.profiles().unnest()),
                            ('binding', view_spec.bindings()),
                            ('action', view_spec.actions(unnest=True))):
            for item in items:
                self._update(data, dict(spec_name=spec_name, kind=kind,
                                        identifier=item.id()),
                             content=item.descr())
            # Items which were modified (content changed by hand) are kept with
            # the 'removed' flag set, since the texts may be reused for other
            # items in case of identifier change or other rearrangements.  It
            # will also automatically resurrect texts for items which are
            # removed temporarily (eg. commented out) which is quite common
            # during development.  Items which were not ever modified or have
            # no content may be safely deleted (they contain no hand-edited
            # data).
            conds = [pd.EQ('spec_name', pd.sval(spec_name)),
                     pd.EQ('kind', pd.sval(kind)),
                     pd.NOT(pd.ANY_OF('identifier', *[pd.sval(item.id()) for item in items])),
                     ]
            data.delete_many(pd.AND(*(conds + [pd.OR(pd.EQ('changed', pd.bval(False)),
                                                     pd.EQ('content', pd.sval(None)))])))
            data.update_many(pd.AND(*(conds + [pd.EQ('removed', pd.bval(False))])),
                             pd.Row(self._values(data, removed=True)))

    def _update_menu_item_help(self, fullname, spec_name):
        # TODO: Don't decode fullname here, generate help from menu items and their commands.
        components = fullname.split('/')
        kind = components[0]
        if kind == 'menu':
            content = None
        elif kind == 'form' and spec_name:
            form_class = components[1]
            content = self._generate_form_help(form_class, spec_name)
        elif kind == 'proc':
            procname = components[1]
            content = self._generate_proc_help(procname, spec_name)
        elif kind == 'handle':
            action = components[1]
            arg = components[2] if len(components) >= 3 else None
            content = self._generate_action_help(action, arg)
        elif kind == 'NEW_RECORD':
            if not fullname.endswith('/'):
                # This is probably possible also for other fullname kinds...
                command_name = spec_name
                spec_name = None
            else:
                command_name = None
            content = self._generate_new_record_help(spec_name, command_name)
        elif kind == 'RELOAD_RIGHTS':
            content = self._generate_reload_rights_help()
        elif kind == 'RUN_FORM':
            content = self._generate_run_form_help(spec_name)
        elif kind == 'EXIT':
            content = self._generate_exit_help()
        else:
            log(OPERATIONAL, "Ignoring menu item of unknown type:", (fullname, spec_name))
            return
        self._update(self._menu_help_data, dict(fullname=fullname), content=content)
        if spec_name and kind != 'handle' and spec_name not in ('ui', 'export'):
            self._update_spec_help(spec_name)

    def _spec_link(self, spec_name):
        resolver = pytis.config.resolver
        try:
            view_spec = resolver.get(spec_name, 'view_spec')
        except pytis.util.ResolverError as e:
            print(e)
            title = spec_name
        else:
            title = view_spec.title()
        return '[help:spec/%s %s]' % (spec_name, title)

    def _generate_form_help(self, form_class, spec_name):
        if '::' in spec_name:
            resolver = pytis.config.resolver
            mainname, sidename = spec_name.split('::')
            try:
                bspec = resolver.get(mainname, 'binding_spec')
            except pytis.util.ResolverError as e:
                print(e)
                return None
            if not isinstance(bspec, dict):
                print("Can't create dual form '%s': %s.binding_spec() is not a dictionary" %
                      (spec_name, mainname))
                return None
            b = bspec[sidename]
            description = b.help() or b.description()
            if description is None:
                def clabel(cid, name):
                    try:
                        c = resolver.get(name, 'view_spec').field(cid)
                    except pytis.util.ResolverError as e:
                        print(e)
                        return cid
                    return c.label()
                description = _("Forms are connected through the equality of values "
                                "in column '%(main_form_column)s' of the main form and "
                                "column '%(side_form_column)s' of the side form.",
                                main_form_column=clabel(mainname, b.binding_column()),
                                side_form_column=clabel(sidename, b.side_binding_column()))
            return '%s\n\n:%s::%s\n:%s::%s\n\n%s' % (
                _("Opens a dual form:"),
                _("Main form"),
                self._spec_link(mainname),
                _("Side form"),
                self._spec_link(sidename),
                description)
        else:
            if form_class.startswith('pytis.form.'):
                form_name = form_class[11:]
                if form_name.startswith('dualform.'):
                    form_name = form_name[9:]
                form_type = getattr(pytis.form, form_name).DESCR
            else:
                form_type = form_class
            return _("Opens %(form_type)s for %(spec_name)s",
                     form_type=form_type, spec_name=self._spec_link(spec_name))

    def _generate_new_record_help(self, spec_name, command_name):
        if spec_name:
            return _("Opens a form for new record insertion into %s.",
                     self._spec_link(spec_name))
        else:
            # Maybe retrieve custom application command here?
            # command, args = pytis.form.custom_command(command_name)
            # if command and command.__doc__:
            #     return command.__doc__
            # else:
            return _("Invokes command %s.") % command_name

    def _generate_proc_help(self, procname, spec_name):
        if spec_name == 'configui' and procname == 'ui_settings':
            return _("Opens a dialog for customizing the application user interface.")
        elif spec_name == 'configui' and procname == 'export_settings':
            return _("Opens a dialog for customizing data export.")
        else:
            return _("Invokes procedure %s from %s.") % (procname, spec_name)

    def _generate_action_help(self, action, arg):
        return _("Invokes %s.") % action

    def _generate_reload_rights_help(self):
        return _("Reloads access rights.")

    def _generate_run_form_help(self, formname):
        return _("Invokes form %s.") % formname

    def _generate_exit_help(self):
        return _("Exits the application.")

    def update(self):
        """(Re)generate help for all menu items."""
        data = pd.dbtable('ev_pytis_help', ('help_id', 'fullname', 'spec_name', 'position'))
        for row in data.rows(sort=(('position', pd.ASCENDENT),)):
            if row['fullname'].value():
                self._update_menu_item_help(row['fullname'].value(), row['spec_name'].value())


_generators = {}


def help_generator(lang=None):
    """Return the `HelpGenerator` instance generating the help of the current application.

    Arguments:
      lang (Optional[str]): Language of the help, the current environment
        language by default, see `HelpGenerator`.

    """
    if lang not in _generators:
        # TODO: decide which one to use without trying...
        for cls in (DmpHelpGenerator, SpecHelpGenerator):
            try:
                _generators[lang] = cls(lang=lang)
                break
            except HelpGenerator.NotAvailable:
                continue
        else:
            raise ProgramError("No usable help generator available.")
    return _generators[lang]


def help_page(uri):
    """Return a help page for given URI as an `lcg.ContentNode` instance."""
    return help_generator().help_page(uri)


class HelpGenerator(object):
    """Generate help page content and menu structure for the help browser.

    Generate the help as `lcg.ContentNode` structure for the current application
    from the available source of help texts.

    This base class defines the common parts but is abstract regarding the
    source of help texts.  The derived classes must implement the methods for
    obtaining the texts from the relevant source (see the derived classes
    below).

    """
    class NotAvailable(Exception):
        pass

    class ContentNode(lcg.ContentNode):

        def append_child(self, node):
            self._children += (node,)
            node._set_parent(self)

        def attach(self, parent):
            """Set the parent node without adding this node to its children."""
            self._set_parent(parent)

        def update(self, content):
            self._default_variant = lcg.Variant('--', content=content)

    class EmptyContent(lcg.Content):
        pass

    def __init__(self, lang=None):
        """Arguments:

          lang (Optional[str]): The language in which the help will be
            displayed or exported, the current environment language by
            default.  The texts are translated by the exporters, here it
            only determines the order of the items sorted by their titles.

        """
        self._localizer = lcg.Localizer(lang or pytis.util.environment_language(),
                                        translation_path=pytis.util.translation_path())
        dirs = pytis.util.resource_dirs()
        help_dir = application_help_dir()
        if help_dir:
            # The screenshots of the application.
            dirs.append(os.path.join(help_dir, 'img'))
        self._resource_provider = lcg.ResourceProvider(dirs=dirs)
        self._root_node = None
        self._references = References()
        self._descriptions = Descriptions(self._references)
        self._cached_topics = None
        self._search_index = None

    def _application_help_nodes(self):
        pass

    def _application_help_page_content(self, node, uri):
        pass

    def _read_topics(self):
        # Return the topics of the application help, see 'HelpTopics'.
        return HelpTopics(None)

    def _topics(self):
        if self._cached_topics is None:
            self._cached_topics = self._read_topics()
        return self._cached_topics

    def _styles(self):
        # Return the shared styles of the application (see 'Application.styles()').
        return ()

    def _styles_node(self):
        # Return the help node describing the shared styles of the application or None.
        styles = self._descriptions.styles(tuple(self._styles()))
        if not styles:
            return None
        return self.ContentNode('help:styles', title=_("Highlighting"), content=lcg.Container((
            lcg.p(_("The records of the following meaning are highlighted consistently "
                    "in all forms of the application.")),
            styles,
        )), resource_provider=self._resource_provider)

    def _topic_nodes(self, topics, parent=None):
        # Return the help nodes of the subtopics of given topic (the main
        # topics by default).
        return [self.ContentNode(topics.uri(name), title=topics.title(name),
                                 content=topics.content(name),
                                 children=self._topic_nodes(topics, name),
                                 resource_provider=self._resource_provider,
                                 foldable=True)
                for name in topics.children(parent)]

    def user_guide(self):
        """Return the root help node of the Pytis user guide.

        Unlike the help of the application, it doesn't need a running
        application.

        """
        directory = pytis.util.user_guide_dir()
        topics = HelpTopics(directory, uri='help:pytis/')
        content = topics.index_content()
        if not content:
            log(OPERATIONAL, "Pytis help files not found:", directory)
            return self.ContentNode('help:pytis', title=_("Pytis User Guide"),
                                    content=lcg.p(_("Help files not found!")),
                                    hidden=True, resource_provider=self._resource_provider)
        root = self.ContentNode('help:pytis', title=topics.title(), content=content,
                                children=self._topic_nodes(topics), foldable=True,
                                resource_provider=self._resource_provider)
        # Generated to have the same look and texts as the labels themselves.
        root.find_node('help:pytis/using-help').append_child(
            self.ContentNode('help:pytis/field-labels', title=_("Field Labels"),
                             content=property_legend(),
                             resource_provider=self._resource_provider))
        return root

    def _spec_title(self, spec_name):
        resolver = pytis.config.resolver
        try:
            return resolver.get(spec_name, 'view_spec').title()
        except pytis.util.ResolverError:
            return spec_name

    def _spec_link(self, spec_name, title=None):
        return lcg.link('help:spec/%s' % spec_name, title or self._spec_title(spec_name))

    def _description(self, kind, spec_name, identifier, default):
        if kind in ('description', 'help'):
            return default
        else:
            return default or _("Description not available.")

    def _spec_help_resources(self, spec_name):
        return ()

    def _item(self, anchor, title, content, properties=(), spec_name=None):
        """Return an item of a help page chapter (a field, an action...) as a section.

        Arguments:
          anchor (str): Identifier of the section (to refer to the item).
          title (str): The title of the item.
          content: The description of the item (anything accepted by `lcg.coerce()`).
          properties (Sequence[PropertyLabel]): Labels of the properties of
            the item displayed after the title (see `field_properties()`).
          spec_name (Optional[str]): Name of the specification of a related view
            (such as of a side form) linked from the title.

        """
        if sys.version_info[0] < 3:
            # TODO NOPY2: LCG for Python 2 doesn't support section labels.  The
            # properties are described by sentences (see `_field_properties()`)
            # and the link to the related view is left out.
            return lcg.Section(title, lcg.coerce(content), id=anchor)
        labels = list(properties)
        if spec_name:
            labels.insert(0, lcg.link(
                'help:spec/%s' % spec_name,
                lcg.HtmlContent('<span class="icon open-link-icon"></span>'),
                descr=_("Help of the view %s", self._spec_title(spec_name)),
            ))
        return lcg.Section(title, lcg.coerce(content), id=anchor, labels=labels)

    def _field_properties(self, field, data_type):
        # Return the property labels of a field displayed next to its label.
        # The properties are described by sentences when there are none.
        if sys.version_info[0] < 3:
            # TODO NOPY2: Labels are not supported (see `_item()`).
            return ()
        return field_properties(field, data_type)

    def _column_types(self, spec_name):
        # Return the types of the data columns of given specification as a
        # dictionary by column id (empty when the data object is not available).
        try:
            data = pytis.util.data_object(spec_name, quiet=True)
        except (pytis.util.ResolverError, ProgramError, pd.DBException) as e:
            self._data_object_error(spec_name, e)
            return {}
        return {c.id(): c.type() for c in data.columns()}

    def _data_object_error(self, spec_name, error):
        # Handle the failure of the creation of the data object of a specification.
        log(OPERATIONAL, "Data types of %s not available:" % spec_name, error)

    def _details(self, content):
        # Return the details of a field description (initially collapsed).
        return lcg.CollapsiblePane(_("Details"), content)

    def _has_access(self, spec_name):
        return app.has_access(spec_name)

    def _spec_help_content(self, spec_name):
        if not self._has_access(spec_name):
            return (_("Access Denied"),
                    lcg.p(_("You don't have permissions for specification '%s'.", spec_name)))
        resolver = pytis.config.resolver
        try:
            view_spec = resolver.get(spec_name, 'view_spec')
        except pytis.util.ResolverError:
            return None, None
        column_types = self._column_types(spec_name)

        def field_description(f):
            properties = self._field_properties(f, column_types.get(f.id()))
            result = description('field', f.id(), *self._descriptions.field(
                f, spec_name, properties=not properties, data_type=column_types.get(f.id()),
            ))
            type_label = field_type_label(f, column_types.get(f.id()))
            if not properties and type_label:
                result = (lcg.p(_("Value type: %s.", type_label)), result)
            return result

        def query_field(f):
            # Return the item describing a query field.  It has no data column.
            properties = self._field_properties(f, None)
            content = description('query-field', f.id(), *self._descriptions.field(
                f, spec_name, properties=not properties, query=True,
            ))
            type_label = field_type_label(f, None)
            if not properties and type_label:
                content = (lcg.p(_("Value type: %s.", type_label)), content)
            return self._item('query-field-' + f.id(), field_label(f, self._localizer.localize),
                              content, properties)

        def description(kind, identifier, descr, details):
            # Return the description of an item given by its default
            # description and the generated details (see 'Descriptions').
            result = text(kind, identifier, descr)
            if details:
                result = (result, self._details(details))
            return result

        def text(kind, identifier, default):
            result = self._description(kind, spec_name, identifier, default)
            if result and not isinstance(result, lcg.Content):
                result = HelpText(result, spec_name, self._references)
            return result

        def items(items):
            # The items of the access rights below are displayed as separate blocks.
            return lcg.Container(lcg.dl(items), name='help-items')

        def topics():
            # The links to the topics describing the view.
            topics = self._topics()
            content = []
            for name in topics.topics(spec_name):
                content.extend((', ' if content else ' ',
                                lcg.link(topics.uri(name), topics.title(name))))
            return lcg.p(_("Related topics:"), *content) if content else None

        content = lcg.Container(
            # The topics and the table of contents give an overview at the
            # top, the chapters of the help text are followed by the generated
            # chapters at the same level.
            [x for x in (
                topics(),
                # TODO NOPY2: LCG for Python 2 doesn't support foldable contents.
                lcg.TableOfContents(title=_("Contents"),
                                    **({'foldable': 1} if sys.version_info[0] >= 3 else {})),
                text('description', None, None),
                text('help', None, view_spec.help()),
            ) if x] + [
                lcg.Section(title=title, content=func(content)) for title, func, content in (
                    (_("Row highlighting"), lambda x: x,
                     self._descriptions.styles(view_spec.row_styles() or view_spec.row_style(),
                                               spec_name)),
                    (_("Query fields"), lambda x: x,
                     [x for x in [self._descriptions.query_panel(view_spec)] if x] +
                     [query_field(f) for f in displayed_query_fields(view_spec)]),
                    (_("Form fields"), lambda x: x,
                     [self._item('field-' + f.id(), label, field_description(f),
                                 self._field_properties(f, column_types.get(f.id())))
                      for label, f in sorted([(field_label(f, self._localizer.localize), f)
                                              for f in view_spec.fields()],
                                             key=lambda x: self._localizer.localize(x[0]))]),
                    (_("Record checks"), lcg.ul,
                     self._descriptions.record_checks(view_spec, spec_name)),
                    (_("Profiles"), lambda x: x,
                     [self._item('profile-' + p.id(), p.title(), description(
                         'profile', p.id(), *self._descriptions.profile(p, spec_name)))
                      for p in view_spec.profiles().unnest()]),
                    (_("Context menu actions"), lambda x: x,
                     [self._item('action-' + a.id(), a.title(), (
                         description('action', a.id(),
                                     *self._descriptions.action(a, spec_name)),
                         lcg.p(_("Access Rights"), ': ',
                               ', '.join(sorted(xtuple(a.access_groups()))))
                         if a.access_groups() else None,
                     )) for a in view_spec.actions(unnest=True)]),
                    (_("Side forms"), lambda x: x,
                     [self._item('binding-' + b.id(), b.title(), description(
                         'binding', b.id(), *self._descriptions.binding(b, spec_name)),
                                 spec_name=b.name())
                      for b in view_spec.bindings() if b.name()]),
                    (_("Access Rights"), items,
                     self._access_rights(spec_name, view_spec)),
                ) if content
            ],
            resources=self._spec_help_resources(spec_name)
        )
        return view_spec.title(), content

    def _access_rights(self, spec_name, view_spec):
        return None

    def _root(self):
        if self._root_node:
            node = self._root_node
        else:
            node = self.ContentNode('help:', content=lcg.Content(), hidden=True, children=(
                self.ContentNode('help:application',
                                 title=_("%s application help", pytis.config.application_name),
                                 content=self._topics().index_content() or lcg.NodeIndex(),
                                 foldable=True,
                                 resource_provider=self._resource_provider,
                                 children=self._application_help_nodes()),
                self.user_guide(),
            ))
            self._root_node = node
        return node

    def _spec_menu_node(self, spec_name):
        # Return the menu item node opening given specification or None.
        return find(spec_name, self._root().linear(), key=lambda n: n.globals().get('spec_name'))

    def page_uri(self, uri):
        """Return the URI of the page displaying given help URI.

        The help page of a specification is displayed within the menu item
        which opens it (if any), so the URI of the menu item is returned for
        it.  Other URIs are returned without changes.  The fragment of 'uri'
        (if any) is left out.

        """
        uri = uri.split('#')[0]
        if uri.startswith('help:spec/'):
            node = self._spec_menu_node(uri[10:])
            if node:
                return node.id()
        return uri

    def search_available(self):
        """Return true if the help may be searched.

        The search requires an up to date index, see `HelpIndex.load()`.  It is
        only loaded once.

        """
        if self._search_index is None:
            self._search_index = HelpIndex.load(application_help_dir()) or False
        return bool(self._search_index)

    @staticmethod
    def search_uri(query):
        """Return the URI of the help page with the results of searching for given text."""
        # The character '#' would be confused with an anchor.
        return 'help:search?q=' + urllib.parse.quote(query.replace('#', ' ').encode('utf-8'))

    def _search_content(self, query):
        # Return the content of the page with the search results.
        if not self.search_available():
            return lcg.p(_("The search is not available."))
        menu = set(node.globals().get('spec_name') for node in self._root().linear())
        results = self._search_index.search(query, self._has_access, preferred=menu)
        texts = result_texts(query, len(results))
        if not results:
            return lcg.p(texts['none'])

        def location(result):
            # Return the kind of the item and the links to the views containing it.
            kind = RESULT_KINDS[result.kind]
            if result.kind in ('topic', 'guide', 'view'):
                return (kind,)
            links = []
            for name, title in result.specs:
                links.extend((', ' if links else ': ', lcg.link(result.uri(name), title)))
            return [kind] + links + ([', ', texts['more']] if result.more else [])

        def item(result):
            link = lcg.link(result.uri(), result.title or texts['untitled'])
            return lcg.Container((
                # LCG exports the headings of sections without links.
                lcg.HtmlContent(lambda context, element: context.generator().h(
                    link.export(context), 2)),
                lcg.p(*location(result)),
                lcg.p(*[lcg.strong(text) if found else text for text, found in result.excerpt()]),
            ), name='search-result')

        summary = texts['all' if len(results) < RESULT_LIMIT else 'limited']
        return lcg.Container([lcg.p(summary)] + [item(result) for result in results])

    def search_page(self, uri, content):
        """Return the help node displaying the search results given as 'content'.

        The page displays the menu, but it is not kept there.

        """
        node = self.ContentNode(uri, title=_("Search results"), hidden=True, content=content,
                                resource_provider=self._resource_provider)
        node.attach(self._root())
        return node

    def search_data(self, uris, lang=None):
        """Return the data for searching in given help pages.

        Arguments:
          uris (Sequence[str]): URIs of the searched pages.
          lang (str): Language of the texts, the current environment language
            by default.

        Returns a pair (items, menu), where 'items' are the items found on
        given pages (see `pytis.help.search.index_items()`) and 'menu' the names
        of the specifications contained in the menu.  The items of the views
        not accessible to the user are left out.

        """
        pages = set(uris)
        menu = []
        for node in self._root().linear():
            spec_name = node.globals().get('spec_name')
            if spec_name and node.id() in pages and spec_name not in menu:
                menu.append(spec_name)
        spec_names = menu + [uri[10:] for uri in uris
                             if uri.startswith('help:spec/') and uri[10:] not in menu]
        items = index_items([name for name in spec_names if self._has_access(name)],
                            self._topics(), self.help_page('help:pytis'), lang=lang)
        return [item for item in items if 'uri' not in item or item['uri'] in pages], menu

    def _search_node(self, uri):
        # Return the help node with the search results for given URI.
        query = urllib.parse.unquote(uri.split('?q=', 1)[1])
        return self.search_page(uri, self._search_content(query))

    def help_page(self, uri):
        """Return the complete help structure of LCG nodes with content for given uri.

        The returned value is an `lcg.ContentNode` instance, which is a part of
        the complete menu structure (it refers to other `lcg.ContentNode`
        instances through the parent/child relationships).  Only the returned
        node, however, actually has content (page to be displayed in the help
        browser).  Other nodes have empty content as they are only important as
        navigation menu items.

        """
        root = self._root()
        # Links to sections within the page carry a fragment which is not a part
        # of the page identification.  The browser gets it in 'base_uri', so it
        # can scroll to the target section itself.
        uri = uri.split('#')[0]
        if uri.startswith('help:search?q='):
            return self._search_node(uri)
        if uri.startswith('help:spec/'):
            # Display the specification description within the menu item which
            # opens it (if any), so that the item is highlighted in the menu.
            # Otherwise use the separate page if it was already displayed.
            node = self._spec_menu_node(uri[10:]) or root.find_node(uri)
        else:
            node = None
        if node:
            if isinstance(node.content(), self.EmptyContent):
                node.update(self._application_help_page_content(node, uri))
        elif uri.startswith('help:spec/'):
            # Separate specification descriptions are not part of the
            # static node structure generated by _root().
            # The URI may be entered by the user.  Importing a module of an
            # invalid name would raise an exception not related to the name.
            if re.match(r'[^\W\d]\w*(\.[^\W\d]\w*)*$', uri[10:]):
                title, content = self._spec_help_content(uri[10:])
            else:
                title, content = None, None
            if content:
                node = self.ContentNode(
                    uri,
                    title=title,
                    hidden=True,
                    content=content,
                    resource_provider=self._resource_provider,
                )
                root.append_child(node)
            else:
                node = None
        else:
            # Try to find the node in the statically
            node = root.find_node(uri)
            if node and isinstance(node.content(), self.EmptyContent):
                node.update(self._application_help_page_content(node, uri))
        if not node:
            node = root.find_node('NotFound')
            if not node:
                node = self.ContentNode('NotFound', title=_("Not Found"), hidden=True,
                                        content=(), resource_provider=self._resource_provider)
                root.append_child(node)
            node.update(lcg.p(_("The requested help page not found: %s", uri)))
        return node


class SpecHelpGenerator(HelpGenerator):
    """Generate help page contents directly from the application specifications."""

    def _command_spec_name(self, command):
        if command.name in ('Application.run_form', 'Application.api_run_form',
                            'Application.new_record', 'Application.api_new_record'):
            return command.args.get('specification', command.args.get('name'))
        return None

    def _command_help(self, command):
        # Return the help of the procedure run by given command or None.
        if command.name in ('Application.call', 'Application.api_call'):
            function = command.args['function']
        elif command.name in ('Application.run_procedure', 'Application.api_run_procedure'):
            try:
                function = pytis.config.resolver.get_object(command.args['spec_name'],
                                                            command.args['proc_name'])
            except pytis.util.ResolverError as e:
                log(OPERATIONAL, "Procedure not available:", e)
                return None
        elif command.name in ('Application.exit', 'Application.api_exit'):
            return _("Exits the application.")
        else:
            return None
        return function_help(function)

    def _menu(self):
        # The application menu described by the help.
        return pytis.form.app.menu

    def _styles(self):
        return pytis.form.app.styles

    def _read_topics(self):
        return HelpTopics(application_help_dir())

    def _application_help_nodes(self):
        # The URIs are used by links from other documents, so they must be the
        # same for all users, regardless of their menu, rights and language.
        # The views have the URI of the specification, also when contained in
        # the menu repeatedly (the page belongs to the first item then).  Other
        # items have the path of the original titles in the menu.
        localize = lcg.Localizer(None).localize
        uris = set()

        def menu_uri(parent, item):
            title = re.sub(r'\W+', ' ', localize(item.title).replace('&', ''), flags=re.UNICODE)
            base = uri = parent + '/' + (lcg.text_to_id(title.strip()) or 'item')
            counter = pytis.util.Counter(1)
            while uri in uris:
                uri = '%s-%d' % (base, counter.next())
            uris.add(uri)
            return uri

        def node(item, parent):
            if isinstance(item, pytis.presentation.Menu):
                uri = menu_uri(parent, item)
                content = lcg.NodeIndex()
                children = [node(i, uri) for i in item.items
                            if not isinstance(i, pytis.presentation.MenuSeparator)]
                globs = {}
            else:
                content = self.EmptyContent()
                children = ()
                spec_name = self._command_spec_name(item.command)
                globs = dict(command=item.command, help=item.help, spec_name=spec_name)
                uri = 'help:spec/' + spec_name if spec_name else menu_uri(parent, item)
            return self.ContentNode(
                uri, title=item.title.replace('&', ''),
                content=content, children=children, foldable=True, globals=globs,
                resource_provider=self._resource_provider,
            )
        # The topics and the styles (if any) precede the application menu.
        return self._topic_nodes(self._topics()) + [x for x in (self._styles_node(),) if x] + [
            self.ContentNode('help:menu', title=_("Application menu"),
                             content=lcg.NodeIndex(), foldable=True,
                             children=[node(item, 'help:menu') for item in self._menu()],
                             resource_provider=self._resource_provider),
        ]

    def _application_help_page_content(self, node, uri):
        command = node.globals()['command']
        spec_name = node.globals()['spec_name']
        if spec_name:
            content = self._spec_help_content(spec_name)[1]
            if not content:
                if command.name == 'Application.run_form':
                    text = _("Opens the %s on specification",
                             command.args['form_class'].descr())
                elif command.name == 'Application.api_run_form':
                    text = _("Opens the form")
                else:
                    text = _("Inserts a new record into")
                content = lcg.p(text, ' ', self._spec_link(spec_name), '.')
            return content
        return HelpText(node.globals()['help'] or self._command_help(command) or
                        _("Description not available."), references=self._references)

    def _access_rights(self, spec_name, view_spec):
        access_rights = pytis.config.resolver.get(spec_name, 'access_spec')
        if not access_rights:
            return None
        permissions = (
            (_("View"), pd.Permission.VIEW),
            (_("Insert"), pd.Permission.INSERT),
            (_("Update"), pd.Permission.UPDATE),
            (_("Delete"), pd.Permission.DELETE),
            (_("Call"), pd.Permission.CALL),
            (_("Export"), pd.Permission.EXPORT),
            (_("Print"), pd.Permission.PRINT),
        )

        def permitted_groups(permission, column):
            # Sorted, as the returned order is random and may differ between
            # the view and its fields.
            return tuple(sorted(access_rights.permitted_groups(permission, column)))

        result = []
        for label, permission in permissions:
            groups = permitted_groups(permission, None)
            if groups:
                content = [', '.join(groups)]
                field_access = {}
                for field in view_spec.fields():
                    if not field.virtual():
                        field_groups = permitted_groups(permission, field.id())
                        if field_groups != groups:
                            field_access.setdefault(field_groups, []).append(field)
                if field_access:
                    content.extend((
                        lcg.p(_("Column restrictions:")),
                        lcg.ul((
                            lcg.strong(lcg.concat([f.label() or f.id() for f in fields],
                                                  separator=', ')), lcg.br(),
                            ', '.join(groups) or lcg.em(_("no access"))
                        ) for groups, fields in field_access.items()),
                    ))
                result.append((label, content))
        return result


class CompleteHelpGenerator(SpecHelpGenerator):
    """Generate the complete help of the application regardless of the current user.

    The menu is the union of the menu of the current user and
    `pytis.presentation.Application.help_menu()` (covering all user roles in
    applications where the menus differ) and the help pages of all views are
    generated regardless of the access rights of the current user.  It is
    used by the exports of the help (see `pytis.help.__main__`).

    The views whose data object is not available are recorded (see
    `data_object_errors()`), as their help lacks the information given by
    the types of the data columns (mandatory fields, value types and
    constraints), so that the exports may report them.

    """

    def __init__(self, lang=None):
        super(CompleteHelpGenerator, self).__init__(lang=lang)
        self._data_object_errors = {}

    def _data_object_error(self, spec_name, error):
        super(CompleteHelpGenerator, self)._data_object_error(spec_name, error)
        self._data_object_errors[spec_name] = error

    def _menu(self):
        return pytis.form.app.help_menu

    def _has_access(self, spec_name):
        return True

    def data_object_errors(self):
        """Return the views whose data object was not available during generation.

        Returns a list of pairs (specification name, exception) sorted by
        the specification name.

        """
        return sorted(self._data_object_errors.items(), key=lambda x: x[0])


class DmpHelpGenerator(HelpGenerator):
    """Generate help page contents according to the texts in DMP database."""

    def __init__(self, lang=None):
        try:
            data = pytis.data.dbtable('ev_pytis_user_help',
                                      ('help_id', 'fullname', 'spec_name', 'page_id', 'position',
                                       'title', 'description', 'menu_help', 'content',))
        except pd.DBException:
            log(OPERATIONAL, "Not using DMP help: DMP help tables not found in database.")
            raise self.NotAvailable()
        count = data.select(condition=pd.NE('help_id', pd.sval('menu/')))
        data.close()
        if count == 0:
            log(OPERATIONAL, "Not using DMP help: DMP help tables are empty.")
            raise self.NotAvailable()
        self._data = data
        self._cached_descriptions = {}
        super(DmpHelpGenerator, self).__init__(lang=lang)

    def _load_descriptions(self, spec_name):
        data = pytis.data.dbtable('e_pytis_help_spec_items',
                                  ('spec_name', 'kind', 'identifier', 'content', 'changed'))
        descriptions = dict([(x, {}) for x in
                             ('help', 'description', 'field', 'action', 'binding', 'profile')])
        for row in data.rows(condition=pytis.data.EQ('spec_name', pytis.data.sval(spec_name))):
            content = row['content'].value()
            # The texts not edited by hand are copies of the specification
            # texts made by 'HelpUpdater', which may be out of date.
            if content and row['changed'].value():
                descriptions[row['kind'].value()][row['identifier'].value()] = content
        data = pytis.data.dbtable('e_pytis_help_spec', ('spec_name', 'description', 'help'))
        row = data.row((pytis.data.Value(data.find_column('spec_name').type(), spec_name),))
        # The flag 'changed' can't be used here, as the rule of 'ev_pytis_help'
        # resets it when the record is saved again without changing these texts.
        if row:
            for kind in ('help', 'description'):
                value = row[kind].value()
                if value:
                    descriptions[kind][None] = value
        return descriptions

    def _description(self, kind, spec_name, identifier, default):
        try:
            descriptions = self._cached_descriptions[spec_name]
        except KeyError:
            descriptions = self._cached_descriptions[spec_name] = self._load_descriptions(spec_name)
        try:
            return descriptions[kind][identifier]
        except KeyError:
            return super(DmpHelpGenerator, self)._description(kind, spec_name, identifier, default)

    def _spec_help_resources(self, spec_name):
        storage = pytis.presentation.DbAttachmentStorage('e_pytis_help_spec_attachments',
                                                         'spec_name', spec_name)
        return storage.resources()

    def _application_help_nodes(self):
        def node(row, children):
            if row['spec_name'].value() and not (row['page_id'].value() or
                                                 row['menu_help'].value()):
                # The item displays the specification help (see
                # '_application_help_page_content()').
                globs = dict(spec_name=row['spec_name'].value())
            else:
                globs = {}
            return self.ContentNode('help:' + row['help_id'].value(), title=row['title'].value(),
                                    descr=row['description'].value(), foldable=True,
                                    content=self.EmptyContent(), globals=globs,
                                    resource_provider=self._resource_provider,
                                    children=[node(r, children) for r in
                                              children.get(row['position'].value(), ())])
        children = {}
        for row in self._data.rows(sort=(('position', pytis.data.ASCENDENT),)):
            parent = '.'.join(row['position'].value().split('.')[:-1]) or None
            children.setdefault(parent, []).append(row)
        return [node(r, children) for r in children[None]]

    def _application_help_page_content(self, node, uri):
        self._data.select(condition=pd.EQ('help_id', pd.sval(uri[5:])))
        row = self._data.fetchone()
        self._data.close()
        if row:
            if row['page_id'].value():
                storage = pytis.presentation.DbAttachmentStorage(
                    'e_pytis_help_pages_attachments', 'page_id', row['page_id'].value(),
                )
                return lcg.Container(lcg.Parser().parse(row['content'].value() or ''),
                                     resources=storage.resources())
            if row['menu_help'].value():
                return lcg.Parser().parse(row['menu_help'].value())
            else:
                spec_name = row['spec_name'].value()
                # TODO: Use the default descriptions from HelpUpdater.
                if spec_name:
                    content = self._spec_help_content(spec_name)[1]
                    if content:
                        return content
        return lcg.Content()


class HelpExporter(pytis.form.Browser.Exporter):

    _STYLESHEETS = ('default.css', 'pytis-help.css')
    _PAGE_STRUCTURE = (
        pytis.form.Browser.Exporter.Part('menu'),
        pytis.form.Browser.Exporter.Part('heading'),
        pytis.form.Browser.Exporter.Part('content'),
    )
    _PAGES_WITHOUT_ADDRESS = ('NotFound',)
    """Ids of the pages which can't be referred to by their address."""

    def __init__(self, *args, **kwargs):
        if sys.version_info[0] > 2:
            # TODO NOPY2: LCG for Python 2 doesn't support links to sections.
            kwargs.setdefault('section_links', True)
        super(HelpExporter, self).__init__(*args, **kwargs)

    def _heading(self, context):
        if context.node().id() in self._PAGES_WITHOUT_ADDRESS:
            # Leave out the button copying the address.
            return self._generator.h1(context.node().title())
        return super(HelpExporter, self)._heading(context)

    def _menu(self, context):
        g = self._generator
        tree = lcg.FoldableTree(tooltip=_("Expand/collapse complete menu hierarchy"))
        return g.div((g.div(_("Navigation"), cls='menu-heading'),
                      tree.export(context),
                      # Scroll the menu (scrolled separately from the page,
                      # see pytis-help.css) to the item of the current page.
                      g.script("(function () {"
                               " var item = document.querySelector('#menu a.current');"
                               " if (item) { item.scrollIntoView({block: 'center'}); }"
                               "})();")),
                     cls='menu-panel')
