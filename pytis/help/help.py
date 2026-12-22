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

from pytis.util import find, log, OPERATIONAL, translations, ProgramError

from pytis.presentation.references import (
    Reference, References, action_help, binding_help, field_help, field_properties,
    field_type_label, profile_help, record_check_help, style_help,
    style_look,
)

_ = translations('pytis-data')

unistr = type(u'')  # Python 2/3 transition hack.


def application_help_dir():
    """Return the directory of the application help files (or None).

    It is the directory 'help' next to the configuration file.  It contains the
    topics (see `HelpTopics`) and the screenshots of the application (the
    recipes in 'screenshots.py' and the images in 'img').

    """
    config_file = pytis.config.config_file
    if not config_file:
        return None
    return os.path.join(os.path.dirname(os.path.abspath(config_file)), 'help')


def _export_style_sample(context, element, style, text):
    # Export the text displayed in given 'pytis.presentation.Style' (see 'lcg.HtmlContent').
    def color(value):
        return '#%02x%02x%02x' % tuple(value) if isinstance(value, (tuple, list)) else value
    decoration = ' '.join(name for name, value in (('line-through', style.overstrike()),
                                                   ('underline', style.underline())) if value)
    return context.generator().span(
        context.localize(text), cls='style-sample',
        # The exact colors are only available in the tooltip.
        title=context.localize(style_look(style, color_codes=True)),
        style='; '.join(name + ': ' + value for name, value in (
            ('color', color(style.foreground())),
            ('background-color', color(style.background())),
            ('font-weight', 'bold' if style.bold() else None),
            ('font-style', 'italic' if style.slanted() else None),
            ('text-decoration', decoration),
        ) if value),
    )


class HelpParser(lcg.Parser):
    """Structured text parser displaying the samples of styles.

    The samples are given by substitutions of the names returned by
    `HelpGenerator._style_sample()`.

    """

    def __init__(self, style_samples):
        """Arguments:

        style_samples (Sequence[Tuple[pytis.presentation.Style, str]]): The
          styles and the texts of the samples.

        """
        super(HelpParser, self).__init__()
        self._style_samples = style_samples

    def _substitution_markup_handler(self, markup, subst):
        match = re.match(r'^\{style-sample-(\d+)\}$', subst)
        if match and int(match.group(1)) < len(self._style_samples):
            return lcg.HtmlContent(_export_style_sample,
                                   *self._style_samples[int(match.group(1))])
        return super(HelpParser, self)._substitution_markup_handler(markup, subst)


class HelpTopics(object):
    """The topics of the application help.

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

    """
    _HEADING = re.compile(r'\A\s*(=+) +(.+?) +\1[ \t]*(?:\n|\Z)')

    def __init__(self, directory):
        """Arguments:

          directory (Optional[str]): The application help directory.  There are
            no topics when it is None or doesn't exist.

        """
        pages = {}
        if directory and os.path.isdir(directory):
            for filename in os.listdir(directory):
                name, ext = os.path.splitext(filename)
                if ext == '.txt' and not name.startswith(('_', '.')):
                    with io.open(os.path.join(directory, filename), encoding='utf-8') as f:
                        pages[name] = self._split_title(f.read(), name)
        self._index = pages.pop('index', None)
        self._pages = pages
        self._titles = dict((name, title) for name, (title, text) in pages.items())
        if self._index:
            indexed = [r.identifier for r in self._references(self._index[1])
                       if r.kind == Reference.TOPIC]
            indexed = [name for i, name in enumerate(indexed) if name not in indexed[:i]]
        else:
            indexed = []
        self._indexed = indexed
        self._names = indexed + sorted(name for name in pages if name not in indexed)
        self._spec_names = dict(
            (name, [r.spec_name for r in self._references(pages[name][1])
                    if r.kind == Reference.VIEW])
            for name in self._names
        )

    def _split_title(self, text, name):
        # Return the title and the text without the heading.
        match = self._HEADING.match(text)
        if match:
            return match.group(2), text[match.end():]
        return name, text

    def _references(self, text):
        return [x for x in References(self._titles).split(text) if isinstance(x, Reference)]

    def names(self):
        """Return the names of the topics in their order."""
        return self._names

    def title(self, name):
        """Return the title of given topic."""
        return self._titles[name]

    def unindexed(self):
        """Return the names of the topics not referred from the index (if any)."""
        if self._index:
            return [name for name in self._names if name not in self._indexed]
        return []

    def spec_names(self, name):
        """Return the names of the specifications of the views of given topic."""
        return self._spec_names[name]

    def topics(self, spec_name):
        """Return the names of the topics describing given view."""
        return [name for name in self._names if spec_name in self._spec_names[name]]

    def _content(self, text):
        return lcg.Container(lcg.Parser().parse(References(self._titles).lcg_text(text)))

    def text(self, name=None):
        """Return the source text of given topic (without the heading).

        Returns the text of the index when 'name' is None (None when there is
        no index).

        """
        if name is None:
            return self._index and self._index[1]
        return self._pages[name][1]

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
        pages = [(name, self._pages[name][1])
                 for name in (self._names if names is None else names)]
        if self._index and names is None:
            pages.insert(0, ('index', self._index[1]))
        return [('help/%s.txt' % name, r) for name, text in pages for r in self._references(text)]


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
    for f in view_spec.fields():
        names.append(f.codebook())
        names.extend(link.name() for link in f.links())
    return [name for name in names if name]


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


generator = None


def help_generator():
    """Return the `HelpGenerator` instance generating the help of the current application."""
    global generator
    if not generator:
        # TODO: decide which one to use without trying...
        for cls in (DmpHelpGenerator, SpecHelpGenerator):
            try:
                generator = cls()
                break
            except HelpGenerator.NotAvailable:
                continue
        else:
            raise ProgramError("No usable help generator available.")
    return generator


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

        def update(self, content):
            self._default_variant = lcg.Variant('--', content=content)

    class EmptyContent(lcg.Content):
        pass

    def __init__(self):
        dirs = pytis.util.resource_dirs()
        help_dir = application_help_dir()
        if help_dir:
            # The screenshots of the application.
            dirs.append(os.path.join(help_dir, 'img'))
        self._resource_provider = lcg.ResourceProvider(dirs=dirs)
        self._root_node = None
        self._references = References()
        self._style_samples = []
        self._cached_topics = None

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
        text = style_help(tuple(self._styles()), **self._style_help_kwargs())
        if not text:
            return None
        return self.ContentNode('help:styles', title=_("Highlighting"), content=lcg.Container((
            lcg.p(_("The records of the following meaning are highlighted consistently "
                    "in all forms of the application.")),
            self._text(text, None),
        )), resource_provider=self._resource_provider)

    def _topic_nodes(self):
        # Return the help nodes of the topics.
        topics = self._topics()
        return [self.ContentNode('help:topic/' + name, title=topics.title(name),
                                 content=topics.content(name),
                                 resource_provider=self._resource_provider)
                for name in topics.names()]

    def _pytis_help_nodes(self):
        def clone(node, id):
            return self.ContentNode(
                id=id,
                title=node.title(),
                descr=node.descr(),
                content=node.content(),
                hidden=node.hidden(),
                children=[clone(n, 'help:pytis/' + n.id()) for n in node.children()],
                resource_provider=self._resource_provider,
                foldable=True,
            )
        directory = os.path.join(pytis.config.help_dir, 'src')
        reader = lcg.reader(directory, 'pytis', ext='txt',
                            resource_provider=self._resource_provider)
        try:
            node = reader.build()
        except IOError as e:
            log(OPERATIONAL, "Unable to read Pytis help files from '%s':" % directory, e)
            node = self.ContentNode('help:pytis', title=_("Pytis User Guide"),
                                    content=lcg.p(_("Help files not found!")),
                                    hidden=True, resource_provider=self._resource_provider)
        else:
            node = clone(node, 'help:pytis')
        return node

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

    def _text(self, text, spec_name):
        # Return help text as LCG content with references resolved.
        if not text:
            return text
        return lcg.Container(HelpParser(self._style_samples).parse(
            self._references.lcg_text(text, spec_name)))

    def _style_help_kwargs(self):
        # Return the arguments of 'style_help()' defining the presentation of the look.
        return dict(style_sample=self._style_sample)

    def _style_sample(self, style, text):
        # Return the structured text displaying 'text' in given style (see 'style_help()').
        self._style_samples.append((style, text))
        return '${style-sample-%d}' % (len(self._style_samples) - 1)

    def _item(self, anchor, title, content, properties=(), spec_name=None):
        """Return an item of a help page chapter (a field, an action...) as a section.

        Arguments:
          anchor (str): Identifier of the section (to refer to the item).
          title (str): The title of the item.
          content: The description of the item (anything accepted by `lcg.coerce()`).
          properties (Sequence[str]): Labels of the properties of the item
            displayed after the title (see `field_properties()`).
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
                descr=_("Help of the view %s") % self._spec_title(spec_name),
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
                    lcg.p(_("You don't have permissions for specification '%s'.") % spec_name))
        resolver = pytis.config.resolver
        try:
            view_spec = resolver.get(spec_name, 'view_spec')
        except pytis.util.ResolverError:
            return None, None
        column_types = self._column_types(spec_name)

        def field_label(f):
            label = f.column_label()
            if not label:
                label = f.label() or f.id()
            elif f.label() and f.label() != label:
                label += ' (' + f.label() + ')'
            return label

        def field_description(f):
            properties = self._field_properties(f, column_types.get(f.id()))
            descr, details = field_help(f, spec_name, properties=not properties,
                                        data_type=column_types.get(f.id()),
                                        **self._style_help_kwargs())
            result = self._text(self._description('field', spec_name, f.id(), descr), spec_name)
            type_label = field_type_label(f, column_types.get(f.id()))
            if not properties and type_label:
                result = (lcg.p(_("Value type: %s.", type_label)), result)
            if details:
                result = (result, self._details(self._text(details, spec_name)))
            return result

        def action_description(a):
            descr, details = action_help(a)
            result = text('action', a.id(), descr)
            if details:
                result = (result, self._details(self._text(details, spec_name)))
            return result

        def profile_description(p):
            descr, details = profile_help(p, spec_name)
            result = text('profile', p.id(), descr)
            if details:
                result = (result, self._details(self._text(details, spec_name)))
            return result

        def binding_description(b):
            descr, details = binding_help(b, spec_name)
            result = text('binding', b.id(), descr)
            if details:
                result = (result, self._details(self._text(details, spec_name)))
            return result

        def text(kind, identifier, default):
            return self._text(self._description(kind, spec_name, identifier, default), spec_name)

        def items(items):
            # The items of the access rights below are displayed as separate blocks.
            return lcg.Container(lcg.dl(items), name='help-items')

        def topics():
            # The links to the topics describing the view.
            topics = self._topics()
            content = []
            for name in topics.topics(spec_name):
                content.extend((', ' if content else ' ',
                                lcg.link('help:topic/' + name, topics.title(name))))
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
                     self._text(style_help(view_spec.row_styles() or view_spec.row_style(),
                                           spec_name, **self._style_help_kwargs()), spec_name)),
                    (_("Form fields"), lambda x: x,
                     [self._item('field-' + f.id(), label, field_description(f),
                                 self._field_properties(f, column_types.get(f.id())))
                      for label, f in sorted([(field_label(f), f) for f in view_spec.fields()],
                                             key=lambda x: x[0])]),
                    (_("Record checks"), lcg.ul,
                     [self._text(x, spec_name) for x in record_check_help(view_spec)]),
                    (_("Profiles"), lambda x: x,
                     [self._item('profile-' + p.id(), p.title(), profile_description(p))
                      for p in view_spec.profiles().unnest()]),
                    (_("Context menu actions"), lambda x: x,
                     [self._item('action-' + a.id(), a.title(), (
                         action_description(a),
                         lcg.p(_("Access Rights"), ': ', ', '.join(a.access_groups()))
                         if a.access_groups() else None,
                     )) for a in view_spec.actions(unnest=True)]),
                    (_("Side forms"), lambda x: x,
                     [self._item('binding-' + b.id(), b.title(), binding_description(b),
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
                                 title=_("%s application help") % pytis.config.application_name,
                                 content=self._topics().index_content() or lcg.NodeIndex(),
                                 foldable=True,
                                 resource_provider=self._resource_provider,
                                 children=self._application_help_nodes()),
                self._pytis_help_nodes(),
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
        if uri.startswith('help:spec/'):
            # Display the specification description within the menu item which
            # opens it (if any), so that the item is highlighted in the menu.
            node = self._spec_menu_node(uri[10:])
        else:
            node = None
        if node:
            if isinstance(node.content(), self.EmptyContent):
                node.update(self._application_help_page_content(node, uri))
        elif uri.startswith('help:spec/'):
            # Separate specification descriptions are not part of the
            # static node structure generated by _root().
            title, content = self._spec_help_content(uri[10:])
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

    def _menu(self):
        # The application menu described by the help.
        return pytis.form.app.menu

    def _styles(self):
        return pytis.form.app.styles

    def _read_topics(self):
        return HelpTopics(application_help_dir())

    def _application_help_nodes(self):
        counter = pytis.util.Counter()

        def node(item):
            if isinstance(item, pytis.presentation.Menu):
                content = lcg.NodeIndex()
                children = [node(i) for i in item.items
                            if not isinstance(i, pytis.presentation.MenuSeparator)]
                globs = {}
            else:
                content = self.EmptyContent()
                children = ()
                globs = dict(command=item.command, spec_name=self._command_spec_name(item.command))
            return self.ContentNode(
                'help:application/%d' % counter.next(), title=item.title.replace('&', ''),
                content=content, children=children, foldable=True, globals=globs,
                resource_provider=self._resource_provider,
            )
        # The topics and the styles (if any) precede the application menu.
        return self._topic_nodes() + [x for x in (self._styles_node(),) if x] + [
            self.ContentNode('help:application/menu', title=_("Application menu"),
                             content=lcg.NodeIndex(), foldable=True,
                             children=[node(item) for item in self._menu()],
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
        return lcg.Container((
            lcg.p(_("Runs the command: %s", command)),
        ))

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
        result = []
        for label, permission in permissions:
            groups = tuple(access_rights.permitted_groups(permission, None))
            if groups:
                content = [', '.join(groups)]
                field_access = {}
                for field in view_spec.fields():
                    if not field.virtual():
                        field_groups = tuple(access_rights.permitted_groups(permission, field.id()))
                        if field_groups != groups:
                            field_access.setdefault(field_groups, []).append(field)
                if field_access:
                    content.extend((
                        lcg.p(_("Column restrictions:")),
                        lcg.ul((
                            lcg.strong(', '.join(f.label() or f.id() for f in fields)), lcg.br(),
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

    def __init__(self):
        super(CompleteHelpGenerator, self).__init__()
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

    def __init__(self):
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
        super(DmpHelpGenerator, self).__init__()

    def _load_descriptions(self, spec_name):
        data = pytis.data.dbtable('e_pytis_help_spec_items',
                                  ('spec_name', 'kind', 'identifier', 'content'))
        descriptions = dict([(x, {}) for x in
                             ('help', 'description', 'field', 'action', 'binding', 'profile')])
        for row in data.rows(condition=pytis.data.EQ('spec_name', pytis.data.sval(spec_name))):
            content = row['content'].value()
            if content:
                descriptions[row['kind'].value()][row['identifier'].value()] = content
        data = pytis.data.dbtable('e_pytis_help_spec', ('spec_name', 'description', 'help'))
        row = data.row((pytis.data.Value(data.find_column('spec_name').type(), spec_name),))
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
