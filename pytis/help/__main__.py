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

"""Generate the help of a Pytis application from its specifications.

Usage: python -m pytis.help --config CONFIG COMMAND ...

Only the command 'index' may be used without a configuration file.

"""

from __future__ import print_function
from __future__ import unicode_literals

import contextlib
import io
import json
import sys

import pytis
import pytis.data as pd
import pytis.form
import pytis.util

from .help import CompleteHelpGenerator, create_index
from .review import coverage_report, described_items, diff_html, help_texts
from .static import export_html

if sys.version_info[0] > 2:
    from .markdown import MarkdownHelpGenerator
else:
    # TODO NOPY2: Import unconditionally.  LCG for Python 2 has no Markdown
    # export, the commands using it are not available there.
    MarkdownHelpGenerator = None

cli = pytis.util.CLI(__doc__.splitlines()[0])


@contextlib.contextmanager
def application():
    """Run the code in a headless application (needed to access the menu and the database).

    Exits with an error message when the database is not available.

    """
    try:
        pd.transaction(read_only=True).rollback()
    except pd.DBLoginException:
        # The application asks for the password.
        pass
    except pd.DBException as e:
        # The application would wait for an answer in a dialog.
        sys.exit("Database not available: %s" % (e.exception() or e))
    pytis.form.Application(headless=True)
    try:
        yield
    finally:
        # Release the application instance from pytis.api.app.
        pytis.form.app.ExitMainLoop()


@cli.command("Export the help to a directory of Markdown files.", (
    cli.arg('directory', help="Output directory"),
    cli.arg('--spec', action='append', dest='spec_names', metavar='NAME',
            help="Export only the help page of given specification (may be repeated)"),
    cli.arg('--topic', action='append', dest='topic_names', metavar='NAME',
            help="Export only given topic of the application help and the help pages "
            "of its views (may be repeated)"),
    cli.arg('--lang', help="Output language (the environment language by default)"),
), config=True)
def markdown(args):
    if MarkdownHelpGenerator is None:  # TODO NOPY2
        sys.exit("The Markdown export requires Python 3.")
    with application():
        generator = MarkdownHelpGenerator(lang=args.lang)
        check_topics(generator, args.topic_names)
        generator.export(args.directory, spec_names=args.spec_names,
                         topic_names=args.topic_names, lang=args.lang)
        return max(report_data_object_errors(generator),
                   report_errors(generator.references(spec_names=args.spec_names,
                                                      topic_names=args.topic_names)))


def check_topics(generator, topic_names):
    """Exit with an error message when some of 'topic_names' is not a topic."""
    unknown = [name for name in topic_names or () if name not in generator.topic_names()]
    if unknown:
        sys.exit("Unknown topic: %s" % ', '.join(unknown))


def report_errors(references):
    errors = [(spec_name, r) for spec_name, r in references if r.error]
    for spec_name, reference in errors:
        print("%s: %s: `%s`" % (spec_name or '-', reference.error, reference.source),
              file=sys.stderr)
    return 1 if errors else 0


def report_data_object_errors(generator):
    errors = generator.data_object_errors()
    for spec_name, error in errors:
        print("%s: Data object not available: %s" % (spec_name, error), file=sys.stderr)
    return 1 if errors else 0


@cli.command("Check the references in the help texts.", (
    cli.arg('--spec', action='append', dest='spec_names', metavar='NAME',
            help="Check only the help texts of given specification (may be repeated)"),
    cli.arg('--topic', action='append', dest='topic_names', metavar='NAME',
            help="Check only given topic and the help texts of its views (may be repeated)"),
    cli.arg('--all', action='store_true',
            help="List all references, not only those with a custom text"),
), config=True)
def references(args):
    """Print the invalid references to stderr and the references with custom texts to stdout.

    The custom texts are printed together with the current titles, so that
    it can be checked whether they still correspond.  Returns nonzero exit
    status when invalid references are found.  When the whole help is
    checked (neither '--spec' nor '--topic' given), the views of the menu
    described by no topic and the topics missing in the index are reported
    to stderr too (without affecting the exit status).

    """
    if MarkdownHelpGenerator is None:  # TODO NOPY2
        sys.exit("The check of references requires Python 3.")
    with application():
        generator = MarkdownHelpGenerator()
        check_topics(generator, args.topic_names)
        result = generator.references(spec_names=args.spec_names,
                                      topic_names=args.topic_names)
        if args.spec_names or args.topic_names:
            unassigned = unindexed = ()
        else:
            unassigned = generator.unassigned()
            unindexed = generator.unindexed()
    for spec_name, reference in result:
        if not reference.error and (reference.text or args.all):
            print("%s: `%s` -> %s" % (spec_name or '-', reference.source, reference.title))
    for spec_name in unassigned:
        print("%s: Not described by any topic" % spec_name, file=sys.stderr)
    for name in unindexed:
        print("help/%s.txt: Not in the index" % name, file=sys.stderr)
    return report_errors(result)


@cli.command("Export the help to a directory of static HTML files.", (
    cli.arg('directory', help="Output directory"),
    cli.arg('--lang', help="Output language (the environment language by default)"),
    cli.arg('--all', action='store_true',
            help="Export all pages as the command 'markdown' (regardless of "
            "the current user)"),
), config=True)
def html(args):
    """Export the whole help as it is displayed by the help browser of the application.

    The file 'index.html' in the output directory is the help of the
    application.  The export covers the menu and the pages available to the
    current user (as in the help browser), with '--all' the same pages
    as the command 'markdown' (the union of the menus of all users and all
    views regardless of the access rights, see `CompleteHelpGenerator`).
    The links to missing pages and, with '--all', the views whose data
    object is not available are reported to stderr and nonzero exit status
    is returned when there are any.

    """
    with application():
        generator = CompleteHelpGenerator(lang=args.lang) if args.all else None
        missing = export_html(args.directory, lang=args.lang, generator=generator)
    for source, uri in missing:
        print("%s: Page not found: %s" % (source, uri), file=sys.stderr)
    return max(1 if missing else 0,
               report_data_object_errors(generator) if generator else 0)


def report_missing_specifications(errors, allowed):
    """Report the specifications missing in the index to stderr.

    Arguments:
      errors (Dict[str, Exception]): The errors returned by `create_index()`.
      allowed (Sequence[str]): Names of the specifications expected to be
        missing.  Those which are not missing are reported too, so that the
        list doesn't become obsolete.

    Returns the exit status.

    """
    missing = sorted(set(errors) - set(allowed))
    unused = sorted(set(allowed) - set(errors))
    for name in missing:
        print("%s: Specification not available: %s: %s" %
              (name, errors[name].__class__.__name__, errors[name]), file=sys.stderr)
    for name in unused:
        print("%s: Unused --allow-missing, the specification is available or doesn't exist" % name,
              file=sys.stderr)
    return 1 if missing or unused else 0


@cli.command("Create the index for searching in the help.", (
    cli.arg('--module', action='append', dest='modules', metavar='NAME',
            help="Python module containing the specifications (may be repeated), "
            "only without --config"),
    cli.arg('--help-dir', metavar='DIRECTORY',
            help="Application help directory, only without --config"),
    cli.arg('--title', help="Application name, only without --config"),
    cli.arg('--lang', help="Language of the index (the environment language by default)"),
    cli.arg('--allow-missing', action='append', default=[], metavar='NAME',
            help="Don't fail when given specification can not be loaded (may be repeated)"),
))
def index(args):
    """Create the index used by the help browser for searching in the help.

    The index is saved to the application help directory (the configuration
    option 'help_dir', the directory 'help' next to the configuration file by
    default).  It must be created again after each change of the application
    or Pytis (typically during the deployment), as the searching is not offered
    without an up to date index.

    With the configuration file, the application is run and must be able to
    connect to its database, as some specifications may read it when they are
    loaded.

    The specifications which can not be loaded are missing in the index.
    They are reported to stderr and nonzero exit status is returned, but the
    index is saved anyway.  Known errors are allowed by '--allow-missing'.
    When such a specification is not missing anymore, it is an error too, so
    that the option gets removed.

    Applications whose specifications don't read the database may create the
    index without the configuration file and the database, such as when
    building a package.  The specifications are then given by '--module' (see
    the configuration option 'search_modules') and the application help
    directory by '--help-dir'.

    """
    if args.config:
        if args.modules or args.help_dir or args.title:
            sys.exit("--module, --help-dir and --title can not be used with --config.")
        pytis.config.add_command_line_options(('pytis', '--config', args.config))
        with application():
            filename, count, errors = create_index(args.lang)
    else:
        if not args.modules or not args.help_dir:
            sys.exit("Either --config or both --module and --help-dir are required.")
        pytis.config.search_modules = tuple(args.modules)
        # The default resolver was created before the modules were set.
        pytis.config.resolver = pytis.util.Resolver(search=pytis.config.search_modules)
        pytis.config.help_dir = args.help_dir
        if args.title:
            pytis.config.application_name = args.title
        filename, count, errors = create_index(args.lang)
    print("%s: %d items" % (filename, count))
    return report_missing_specifications(errors, args.allow_missing)


@cli.command("Dump the help texts to a JSON file.", (
    cli.arg('file', help="Output file"),
    cli.arg('--spec', action='append', dest='spec_names', metavar='NAME',
            help="Dump only the help texts of given specification (may be repeated)"),
    cli.arg('--topic', action='append', dest='topic_names', metavar='NAME',
            help="Dump only given topic and the help texts of its views (may be repeated)"),
    cli.arg('--lang', help="Language of the translatable texts "
            "(the environment language by default)"),
), config=True)
def dump(args):
    """Dump the help texts written in the specifications and topics.

    The dumps of two versions of the application (such as two commits of
    its repository) are compared by the command 'diff'.  No database
    access is needed.  See `pytis.help.review.help_texts()` for the
    contents.

    """
    texts = help_texts(spec_names=args.spec_names, topic_names=args.topic_names,
                       lang=args.lang)
    with io.open(args.file, 'w', encoding='utf-8') as f:
        f.write(type('')(json.dumps(texts, ensure_ascii=False, indent=1)))
    return 0


@cli.command("Report the parts of the application without a description.", (
    cli.arg('--spec', action='append', dest='spec_names', metavar='NAME',
            help="Check only given specification (may be repeated)"),
    cli.arg('--topic', action='append', dest='topic_names', metavar='NAME',
            help="Check only the views of given topic (may be repeated)"),
    cli.arg('--list', action='store_true', dest='details',
            help="List the particular fields, actions etc. without a description"),
), config=True)
def coverage(args):
    """Print the numbers of the views, fields, actions etc. without a description.

    Only the descriptions written by the author count, not the details
    generated from the specification.  No database access is needed.  See
    `pytis.help.review.described_items()` for the considered parts.

    """
    for line in coverage_report(described_items(spec_names=args.spec_names,
                                                topic_names=args.topic_names),
                                details=args.details):
        print(line)
    return 0


@cli.command("Compare two dumps of the help texts to an HTML file.", (
    cli.arg('old', help="The dump of the original texts (see the command 'dump')"),
    cli.arg('new', help="The dump of the new texts"),
    cli.arg('output', help="Output HTML file"),
    cli.arg('--lang', help="Language of the page (the environment language by default)"),
), config=True)
def diff(args):
    """Write a table of the changed help texts with the changes marked by color."""
    def load(filename):
        with io.open(filename, encoding='utf-8') as f:
            return json.load(f)
    html = diff_html(load(args.old), load(args.new), lang=args.lang)
    with io.open(args.output, 'w', encoding='utf-8') as f:
        f.write(html)
    return 0


if __name__ == '__main__':
    sys.exit(cli.main())
