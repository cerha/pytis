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

"""Check and dump the specifications of a Pytis application.

Usage: python -m pytis.specifications --config CONFIG COMMAND ...

The command `check` builds all public specifications of the application and
reports those which fail.  The errors in specifications are otherwise found
only when the user opens the form.

The command `dump` prints the properties of the specifications.  The dumps
of two versions of the application (or of Pytis) can be compared to see
the effects of a change, such as a mass modification of the specifications.
The help texts are not included, they are compared by `python -m pytis.help
dump` and `diff`.

The user interface is not started and wx is not needed (unless the application
itself imports it in its specifications).

"""

from __future__ import print_function
from __future__ import unicode_literals

import inspect
import json
import re
import sys
import traceback

from past.builtins import basestring

import pytis
import pytis.data
import pytis.output
import pytis.presentation
import pytis.util

cli = pytis.util.CLI(__doc__.splitlines()[0], config=True)

SELECTION_ARGUMENTS = (
    cli.arg('names', nargs='*', metavar='NAME',
            help="Process only given specifications.  The name may be a specification "
            "(Invoices.Issued), a module (Invoices) or a package (myapp.defs)"),
    cli.arg('--exclude', action='append', default=[], metavar='NAME',
            help="Skip given specifications (in the same form as NAME, may be repeated)"),
    cli.arg('--wiking', action='store_true',
            help="Process a Wiking application (wx application is the default)"),
    cli.arg('--no-database', action='store_true',
            help="Don't access the database (the data objects are not created)"),
)


class Specifications(object):
    """The public specifications of an application."""

    def __init__(self, names=(), exclude=(), wiking=False):
        """Arguments:

          names (Sequence[str]): Names of the specifications, modules or
            packages to include, all when empty.
          exclude (Sequence[str]): Names to exclude (in the same form).
          wiking (bool): True for a Wiking application.

        """
        self._names = names
        self._exclude = exclude
        self._wiking = wiking

    @staticmethod
    def _matches(full_name, names):
        # The name matches any sequence of whole components of the full name.
        return any('.%s.' % name in '.%s.' % full_name for name in names)

    def _classes(self):
        # Return the pairs of the full name and the specification class.
        if self._wiking:
            resolver = pytis.config.resolver
            return [(resolver.name(cls), cls.Spec) for cls in resolver.modules()
                    if hasattr(cls, 'Spec')]
        return pytis.config.resolver.walk()

    def names(self):
        """Return the sorted full names of the specifications.

        The classes with a name starting with an underscore are considered
        private even when they don't set the attribute `public`.

        """
        return sorted(
            name for name, cls in self._classes()
            # Wiking has no private specifications.
            if ((self._wiking or cls.public) and not name.split('.')[-1].startswith('_') and
                (not self._names or self._matches(name, self._names)) and
                not self._matches(name, self._exclude))
        )

    def specification(self, name):
        """Return the `pytis.presentation.Specification` instance of given name."""
        return pytis.config.resolver.specification(name)


def create_data(spec):
    """Return a new data object of given `Specification` instance."""
    return spec.data_spec().create(dbconnection_spec=pytis.config.dbconnection)


def _condition_fields(condition):
    # Return the names of the fields used by the condition of a style rule.
    if isinstance(condition, pytis.presentation.Computer):
        return condition.depends()
    elif isinstance(condition, pytis.data.Operator):
        result = []
        for arg in condition.args():
            if isinstance(arg, pytis.data.Operator):
                result.extend(_condition_fields(arg))
            elif isinstance(arg, basestring):
                result.append(arg)
        return result
    else:
        return ()


def _check_print(output_resolver, name):
    # Load the class (or the module when there is no dot in the name) of a
    # print specification the same way as 'pytis.output.Resolver.get()'.
    if '.' in name:
        module_name, class_name = name.rsplit('.', 1)
        output_resolver.get_object(module_name.replace('.', '/'), class_name)
    else:
        output_resolver.get_module(name)


def check_specification(spec, database=True, select=False, output_resolver=None):
    """Return the list of errors of a specification as strings.

    Most errors are detected by the constructors of the specification
    classes, which raise an exception.  The exception is propagated.  The
    returned errors are those which the constructors don't detect.

    Arguments:
      spec (pytis.presentation.Specification): The specification instance.
      database (bool): Create the data object and check the consistency of the
        specification with it.
      select (bool): Read the first record from the database.  Only has
        effect when 'database' is true.
      output_resolver (Optional[pytis.output.OutputResolver]): The resolver
        used to check that the print specifications can be loaded.  They are
        not checked when None.

    """
    view_spec = spec.view_spec()
    errors = []
    rules = [("the row style", r) for r in view_spec.row_styles() or ()]
    for field in view_spec.fields():
        rules.extend(("the style of '%s'" % field.id(), r) for r in field.style_rules() or ())
    for label, rule in rules:
        for name in _condition_fields(rule.condition()):
            if view_spec.field(name) is None:
                error = "Unknown field '%s' in the condition of %s" % (name, label)
                if error not in errors:
                    errors.append(error)
    if output_resolver:
        # More actions may use the same print specification.  Pytis doesn't use
        # the name when the action has its own handler.
        for name in sorted(set(a.name() for a in spec.print_spec() if not a.handler())):
            try:
                _check_print(output_resolver, name)
            except Exception as e:
                errors.append("Can't load the print specification '%s': %s: %s" %
                              (name, e.__class__.__name__, e))
    if database:
        data = create_data(spec)
        try:
            row = None
            # The table functions can't be read without arguments.
            if select and not view_spec.arguments():
                data.select(limit=1)
                row = data.fetchone()
            pytis.presentation.PresentedRow(view_spec.fields(), data, row)
        finally:
            data.close()
    return errors


# The help texts are dumped by 'python -m pytis.help dump'.
_TEXT_PROPERTIES = ('descr', 'help')

_ADDRESS = re.compile(r'( object)? at 0x[0-9a-fA-F]+')


def _format(value):
    # Return the string representation of a property value.  It must not
    # depend on the running process (such as the addresses of objects).
    if value is None or isinstance(value, (bool, int, float)):
        return repr(value)
    elif isinstance(value, basestring):
        # Quote the string and escape newlines the same way in both Python versions.
        return json.dumps('%s' % value, ensure_ascii=False)
    elif isinstance(value, (tuple, list)):
        return '[%s]' % ', '.join(_format(v) for v in value)
    elif isinstance(value, dict):
        return '{%s}' % ', '.join(sorted('%s: %s' % (_format(k), _format(v))
                                         for k, v in value.items()))
    elif isinstance(value, pytis.data.Operator):
        return '%s(%s)' % (value.name(), ', '.join(
            [_format(v) for v in value.args()] +
            ['%s=%s' % (k, _format(v)) for k, v in sorted(value.kwargs().items()) if v]))
    elif isinstance(value, pytis.data.Value):
        return _format(value.value())
    elif isinstance(value, pytis.presentation.Computer):
        return '%s(%s)' % (value.__class__.__name__, ', '.join(
            [_format(value.function())] +
            ['%s=%s' % (k, _format(v)) for k, v in (('depends', sorted(value.depends())),
                                                    ('validate', sorted(value.validate())))
             if v]))
    elif inspect.isclass(value) or inspect.isroutine(value):
        return value.__name__
    elif value.__class__.__module__.startswith('pytis.presentation'):
        properties = _properties(value)
        if properties:
            return '%s(%s)' % (value.__class__.__name__,
                               ', '.join('%s=%s' % item for item in properties))
        return value.__class__.__name__
    else:
        return _ADDRESS.sub('', '%s' % (value,))


def _constructor_defaults(cls):
    # Return the default values of the constructor arguments as a dictionary.
    if sys.version_info[0] == 2:  # TODO NOPY2
        spec = inspect.getargspec(cls.__init__)
    else:
        spec = inspect.getfullargspec(cls.__init__)
    defaults = spec.defaults or ()
    return dict(zip(spec.args[len(spec.args) - len(defaults):], defaults))


def _properties(obj, default=None):
    # Return the names and formatted values of the properties of a specification
    # object with other than the default value.  The properties are not listed
    # explicitly, so that those added in future are not forgotten.  They are
    # given by the constructor arguments with an accessor method of the same
    # name.  The constructors of 'Field' and 'ViewSpec' don't have the arguments
    # in their signature.  An instance with the default values must be passed as
    # 'default' for them and the properties are given by all its methods
    # callable without arguments.
    result = []
    if default is None:
        names = pytis.util.argument_names(obj.__class__.__init__)
        defaults = _constructor_defaults(obj.__class__)
    else:
        names = [name for name in dir(obj.__class__) if not name.startswith('_')]
    for name in names:
        method = getattr(obj, name, None)
        if name in _TEXT_PROPERTIES or not inspect.ismethod(method):
            continue
        try:
            value = method()
        except TypeError:
            # The method has mandatory arguments.
            continue
        if default is not None:
            if _format(value) == _format(getattr(default, name)()):
                continue
        elif value is None or name in defaults and (
                _format(value) == _format(defaults[name]) or
                # The accessor may return for example False when the default is None.
                not value and not defaults[name]):
            continue
        result.append((name, _format(value)))
    return result


def _layout(group, indent=''):
    # Return the lines describing a form layout.
    result = ['%s%s%s' % (indent, group.__class__.__name__,
                          ' ' + _format(group.label()) if group.label() else '')]
    for item in group.items():
        if isinstance(item, pytis.presentation.GroupSpec):
            result.extend(_layout(item, indent + '  '))
        else:
            result.append('%s  %s' % (indent, _format(item)))
    return result


def dump_specification(name, spec, data=None):
    """Return the properties of a specification as a list of lines.

    Each line has the form 'SPECIFICATION PROPERTY: VALUE', the properties of
    fields, actions, side forms and profiles are 'KIND ID PROPERTY'.  Thus the
    lines make sense also in the output of `diff` or `grep`.  Only the
    properties with other than the default value are included.

    Arguments:
      name (str): The name of the specification to be used in the output.
      spec (pytis.presentation.Specification): The specification instance.
      data (Optional[pytis.data.Data]): The data object of the specification.
        The types of the fields are only complete when given, as they are
        partly determined by the database.

    """
    result = []

    def add(value, *path):
        result.append('%s %s: %s' % (name, ' '.join(path), value))
    view_spec = spec.view_spec()
    fields = view_spec.fields()

    class Default(pytis.presentation.Specification):
        fields = (pytis.presentation.Field('id'),)
    for prop, value in _properties(view_spec, Default().view_spec()):
        # The other properties are dumped below or don't describe the view.
        if prop not in ('fields', 'field', 'layout', 'actions', 'bindings', 'profiles',
                        'row_style' if view_spec.row_styles() else None,
                        'spec_name', 'arguments'):
            add(value, prop)
    for prop, value in (('condition', spec.condition), ('codebook', spec.cb_spec())):
        if value is not None:
            add(_format(value), prop)
    for line in _layout(view_spec.layout()):
        add(line, 'layout')
    for argument in view_spec.arguments() or ():
        add(_format(argument.type()), 'argument', argument.id())
    if data is not None:
        row = pytis.presentation.PresentedRow(fields, data, None)
    default_field = pytis.presentation.Field('id')
    for field in sorted(fields, key=lambda f: f.id()):
        field_type = row.type(field.id()) if data is not None else field.type()
        if field_type is not None:
            add(_format(field_type), 'field', field.id(), 'type')
        # Omit the values derived from other properties.
        derived = {'dbcolumn': _format(field.id()), 'column_label': _format(field.label()),
                   'column_width': _format(field.width())}
        for prop, value in _properties(field, default_field):
            # 'type_kwargs' are contained in the type.
            if (prop not in ('id', 'type', 'type_kwargs',
                             'style' if field.style_rules() else None) and
                    value != derived.get(prop)):
                add(value, 'field', field.id(), prop)
    for kind, items in (('action', view_spec.actions(unnest=True)),
                        ('binding', view_spec.bindings()),
                        ('profile', view_spec.profiles().unnest())):
        for item in items:
            for prop, value in _properties(item):
                if prop != 'id':
                    add(value, kind, item.id(), prop)
    return result


def _process(args, function):
    # Call 'function' for each selected specification and report the errors.
    if args.wiking:
        import wiking
        # The same initialization as in 'wiking.Handler'.
        cfg = wiking.cfg
        cfg.user_config_file = pytis.config.config_file
        if cfg.resolver is None:
            cfg.resolver = wiking.WikingResolver(cfg.search_modules)
        pytis.config.resolver = cfg.resolver
        for option in ('dbname', 'dbhost', 'dbport', 'dbuser', 'dbpass', 'dbsslm', 'dbschemas'):
            setattr(pytis.config, option, getattr(cfg, option))
        pytis.config.dbconnections = cfg.dbconnections
        pytis.config.dbconnection = pytis.config.option('dbconnection').default()
    pytis.config.dblisten = False
    # Only the errors are interesting, the logs would hide them.
    pytis.config.log_exclude = [pytis.util.ACTION, pytis.util.EVENT,
                                pytis.util.DEBUG, pytis.util.OPERATIONAL]
    specifications = Specifications(args.names, args.exclude, wiking=args.wiking)
    names = specifications.names()
    if not names:
        sys.exit("No specification matches.")
    failed = 0
    for name in names:
        try:
            errors = function(name, specifications.specification(name))
        except pytis.data.DBLoginException:
            # All the other specifications would fail the same way.
            sys.exit("Database connection failed.")
        except Exception as e:
            errors = ['%s: %s' % (e.__class__.__name__, e)]
            if args.traceback:
                traceback.print_exc()
        for error in errors or ():
            print('%s: %s' % (name, error), file=sys.stderr)
        if errors:
            failed += 1
    print("%d specifications processed, %d with errors." % (len(names), failed),
          file=sys.stderr)
    return 1 if failed else 0


@cli.command("Check that the specifications can be used.", SELECTION_ARGUMENTS + (
    cli.arg('--select', action='store_true',
            help="Also read the first record of each view from the database"),
    cli.arg('--traceback', action='store_true', help="Print also the tracebacks of the errors"),
))
def check(args):
    """Print the errors to stderr and return nonzero exit status when there are any."""
    if args.select and args.no_database:
        sys.exit("The options --select and --no-database can't be combined.")
    if args.wiking or not pytis.config.print_spec_dir:
        output_resolver = None
    else:
        output_resolver = pytis.output.OutputResolver(pytis.config.print_spec_dir,
                                                      pytis.config.resolver)
    return _process(args, lambda name, spec: check_specification(
        spec, database=not args.no_database, select=args.select,
        output_resolver=output_resolver))


@cli.command("Print the properties of the specifications.", SELECTION_ARGUMENTS + (
    cli.arg('--traceback', action='store_true', help="Print also the tracebacks of the errors"),
))
def dump(args):
    """Print the properties to stdout and the specifications which failed to stderr."""
    def dump_lines(name, spec):
        data = None if args.no_database else create_data(spec)
        try:
            lines = dump_specification(name, spec, data)
        finally:
            if data is not None:
                data.close()
        for line in lines:
            print(line)
    return _process(args, dump_lines)


if __name__ == '__main__':
    sys.exit(cli.main())
