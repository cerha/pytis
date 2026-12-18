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

"""

from __future__ import print_function
from __future__ import unicode_literals

import contextlib
import sys

import pytis
import pytis.form
import pytis.util

from .help import HelpExporter, help_page

if sys.version_info[0] > 2:
    from .markdown import MarkdownHelpGenerator
else:
    # TODO NOPY2: Import unconditionally.  LCG for Python 2 has no Markdown
    # export, the commands using it are not available there.
    MarkdownHelpGenerator = None

cli = pytis.util.CLI(__doc__.splitlines()[0], config=True)


@contextlib.contextmanager
def application():
    """Run the code in a headless application (needed to access the menu and the database)."""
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
    cli.arg('--agenda', action='append', dest='agenda_names', metavar='NAME',
            help="Export only the page of given agenda and the help pages of its views "
            "(may be repeated)"),
    cli.arg('--lang', help="Output language (the environment language by default)"),
))
def markdown(args):
    if MarkdownHelpGenerator is None:  # TODO NOPY2
        sys.exit("The Markdown export requires Python 3.")
    with application():
        generator = MarkdownHelpGenerator()
        check_agendas(generator, args.agenda_names)
        generator.export(args.directory, spec_names=args.spec_names,
                         agenda_names=args.agenda_names, lang=args.lang)
        return report_errors(generator.references(spec_names=args.spec_names,
                                                  agenda_names=args.agenda_names))


def check_agendas(generator, agenda_names):
    """Exit with an error message when some of 'agenda_names' is not an agenda."""
    unknown = [name for name in agenda_names or () if name not in generator.agenda_names()]
    if unknown:
        sys.exit("Unknown agenda: %s" % ', '.join(unknown))


def report_errors(references):
    errors = [(spec_name, r) for spec_name, r in references if r.error]
    for spec_name, reference in errors:
        print("%s: %s: `%s`" % (spec_name or '-', reference.error, reference.source),
              file=sys.stderr)
    return 1 if errors else 0


@cli.command("Check the references in the help texts.", (
    cli.arg('--spec', action='append', dest='spec_names', metavar='NAME',
            help="Check only the help texts of given specification (may be repeated)"),
    cli.arg('--agenda', action='append', dest='agenda_names', metavar='NAME',
            help="Check only given agenda and the help texts of its views (may be repeated)"),
    cli.arg('--all', action='store_true',
            help="List all references, not only those with a custom text"),
))
def references(args):
    """Print the invalid references to stderr and the references with custom texts to stdout.

    The custom texts are printed together with the current titles, so that
    it can be checked whether they still correspond.  Returns nonzero exit
    status when invalid references are found.  When the whole help is
    checked (neither '--spec' nor '--agenda' given), the views of the menu
    which belong to no agenda and the agendas missing in the index of
    agendas are reported to stderr too (without affecting the exit status).

    """
    if MarkdownHelpGenerator is None:  # TODO NOPY2
        sys.exit("The check of references requires Python 3.")
    with application():
        generator = MarkdownHelpGenerator()
        check_agendas(generator, args.agenda_names)
        result = generator.references(spec_names=args.spec_names,
                                      agenda_names=args.agenda_names)
        if args.spec_names or args.agenda_names:
            unassigned = unindexed = ()
        else:
            unassigned = generator.unassigned()
            unindexed = generator.unindexed()
    for spec_name, reference in result:
        if not reference.error and (reference.text or args.all):
            print("%s: `%s` -> %s" % (spec_name or '-', reference.source, reference.title))
    for spec_name in unassigned:
        print("%s: Not in any agenda" % spec_name, file=sys.stderr)
    for name in unindexed:
        print("help/%s.txt: Not in the index of agendas" % name, file=sys.stderr)
    return report_errors(result)


@cli.command("Print the HTML help page of given specification.", (
    cli.arg('spec_name', help="Specification name"),
))
def html(args):
    with application():
        node = help_page('help:spec/' + args.spec_name)
        exporter = HelpExporter(resource_base_uri='', translations=pytis.util.translation_path())
        context = exporter.context(node, pytis.util.environment_language())
        print(exporter.export(context))


if __name__ == '__main__':
    sys.exit(cli.main())
