# -*- coding: utf-8 -*-

# Copyright (C) 2018-2026 Tomáš Cerha <t.cerha@gmail.com>
# Copyright (C) 2001-2017 OUI Technology Ltd.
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

"""Různé užitečné pomůcky usnadňující psaní pythonových programů.

Modul obsahuje víceméně triviální funkce, které svým charakterem nepatří
jinam a které slouží primárně pro zjednodušení zápisu často užívaných
konstrukcí. Pokud se nějaký tématický okruh pomůcek rozmnoží, může být
přesunut do samostatného modulu.

Tento modul je výjimečný ve dvou směrech:

1. Vzhledem k triviálnímu charakteru zde obsažených funkcí a vzhledem k
tomu, že jejich primárním účelem je zkrátit a zčitelnit kód, je povoleno jej
importovat následujícím způsobem:

from util import *

"""
from __future__ import print_function

from past.builtins import basestring
from builtins import range
from future.utils import python_2_unicode_compatible

import argparse
import base64
import cgitb
import copy
import functools
import gc
import getopt
import inspect
import mimetypes
import operator
import os
import io
import re
import sys
import time
import tempfile
import _thread
import platform
import xml.sax.saxutils

unistr = type(u'')  # Python 2/3 transition hack.
try:
    from types import ClassType
except ImportError:
    ClassType = type  # ClassType is gone in Python 3.  Remove when dropping Python 2 support.

try:
    from typing import Callable, Iterable, List, Optional, Union
except ImportError:
    pass


# Classes


class ProgramError(Exception):
    """Výjimka signalizující programovou chybu.

    Programová chyba je chyba, která by teoreticky neměla nikdy nastat. Vznikla
    chybou programu, ať už přímo v místě, kde je detekována, nebo chybným
    voláním kódu zvně (například nedodržení typů argumentů metody).

    Programovou chybou naopak není systémová chyba, jejíž vznik lze za určitých
    okolností očekávat, ani chyba způsobená akcemi uživatele (například chybně
    zadaná data na vstupu).

    Tato výjimka by neměla být odchytávána, s výjimkou funkcí pro ošetření
    havárie programu.  Její výskyt znamená, že program se dostal do
    nedefinovaného stavu a měl by být ukončen.  (V určitých, v dokumentačních
    řetězcích jasně definovaných, případech tento požadavek nemusí být striktní
    a může znamenat pouze lokální zhroucení týkající se určitého modulu,
    případně i s možností uzdravení reinicializací.)

    Výjimka pouze dědí obecnou výjimkovou třídu a nedefinuje nic nového.

    """
    pass


class InvalidAccessError(Exception):
    """Signalizace neautorizovaného přístupu.

    Tato výjimka je typicky vyvolávána na straně vzdáleného serveru, pokud se
    klient pokouší volat vzdálenou metodu bez potřebné dodatečné autorizace nebo
    s argumenty chybných typů.

    """

    def __init__(self, *args):
        import pytis.util
        pytis.util.log(pytis.util.OPERATIONAL, 'Invalid access:', args)
        super(InvalidAccessError, self).__init__(*args)


class FileError(Exception):
    """Výjimka vyvolávaná po chybě při práci se soubory.

    Nejedná se o duplikát 'os.OSError', používá se například pokud nelze z
    nějakého zvláštního důvodu vytvořit dočasný soubor.

    """
    pass


class NotImplementedException(Exception):
    """Exception raised on calling unimplemented methods."""
    pass


class Counter(object):
    """Jednoduchý čítač.

    Po svém vytvoření je inicializován na hodnotu 0 nebo hodnotu zadanou v
    konstruktoru a při každém čtení metodou `next` je tato hodnota zvýšena.

    Třída není thread-safe.

    """

    def __init__(self, value=0):
        """Inicializuj instanci."""
        self._value = value

    def next(self):
        """Zvyš hodnotu čítače o 1 a vrať ji."""
        self._value = self._value + 1
        return self._value

    def current(self):
        """Vrať aktuální hodnotu čítače bez jejího zvýšení."""
        return self._value

    def reset(self):
        """Nastav hodnotu čítače na 0."""
        self._value = 0


class Popen(object):
    """Třída umožňující spouštění programů a komunikaci s nimi.

    Při vytváření instance třídy je vytvořen nový proces, se kterým je možno
    komunikovat pomocí zadaných nebo nově vytvořených streamů, blíže viz metoda
    '__init__()'.

    Streamy pro komunikaci s procesem jsou dostupné prostřednictvím metod
    'from_child()' a 'to_child()'.  Process id spuštěného programu je dostupné
    přes metodu 'pid()'.

    """

    def __init__(self, command, to_child=None, from_child=None,
                 directory=None):
        """Spusť command v samostatném procesu.

        Arguments:
          command: String nebo sekvence stringů definující spouštěný příkaz a
            jeho argumenty.
          to_child: File descriptor nebo file object obsahující file descriptor
            otevřené pro zápis, prostřednictvím kterého bude zapisováno na
            standardní vstup spuštěného procesu; může být též None, v kterémžto
            případě bude pro tyto účely vytvořena nová roura.
          from_child: File descriptor nebo file object obsahující file
            descriptor otevřené pro čtení, prostřednictvím kterého bude dostupný
            standardní výstup spuštěného procesu; může být též None, v kterémžto
            případě bude pro tyto účely vytvořena nová roura.
          directory: Existující adresář (coby string), ve kterém má být proces
            spuštěn, nebo None, v kterémžto případě je proces spuštěn v
            aktuálním adresáři.

        """
        # Temporary hack for Python 2/3 compatibility.
        try:
            file_types = (file, io.IOBase)
        except NameError:  # 'file' not defined in Python 3.
            file_types = (io.IOBase,)
        if to_child is None:
            r_to_child, w_to_child = os.pipe()
        else:
            if isinstance(to_child, file_types):
                to_child = to_child.fileno()
            r_to_child, w_to_child = to_child, None
        if from_child is None:
            r_from_child, w_from_child = os.pipe()
        else:
            if isinstance(from_child, file_types):
                from_child = from_child.fileno()
            r_from_child, w_from_child = None, from_child
        pid = os.fork()
        if pid == 0:
            if directory is not None:
                os.chdir(directory)
            try:
                if w_to_child is not None:
                    os.close(w_to_child)
                if r_from_child is not None:
                    os.close(r_from_child)
                os.dup2(r_to_child, 0)
                os.dup2(w_from_child, 1)
                if isinstance(command, basestring):
                    command = ['/bin/sh', '-c', command]
                for i in range(3, 256):
                    try:
                        os.close(i)
                    except Exception:
                        pass
                os.execvp(command[0], command)
            finally:
                os._exit(1)
        if r_to_child is not None:
            try:
                os.close(r_to_child)
            except OSError:
                pass
        if w_to_child is None:
            self._to_child = None
        else:
            self._to_child = os.fdopen(w_to_child, 'w')
        if w_from_child is not None and isinstance(w_from_child, int):
            try:
                os.close(w_from_child)
            except OSError:
                pass
        if r_from_child is None:
            self._from_child = None
        else:
            self._from_child = os.fdopen(r_from_child, 'r')
        self._pid = pid

    def from_child(self):
        """Vrať file object pro čtení ze standardního výstupu procesu."""
        return self._from_child

    def to_child(self):
        """Vrať file object pro zápis na standardní vstup procesu."""
        return self._to_child

    def pid(self):
        """Vrať process id spuštěného programu."""
        return self._pid

    def wait(self):
        """Čekej na dokončení podprocesu."""
        os.waitpid(self.pid(), 0)


class Attribute(object):
    """Definition of a `Structure` attribute."""

    def __init__(self, name, type=object, default=None, mutable=False):
        """Initialize the instance.

        Arguments:
          name (str): Name of the attribute.
          type: Python type or a sequence of Python types of the attribute.
          default: Default value of the attribute.
          mutable (bool): Whether the given attribute is mutable; if so, a
            setter function is defined for it.

        """
        self._name = name
        self._type = type
        self._default = default
        self._mutable = mutable

    def name(self):
        return self._name

    def type(self):
        return self._type

    def default(self):
        return self._default

    def mutable(self):
        return self._mutable


@python_2_unicode_compatible
class Structure (object):
    """Simple data structures.

    Attribute names of the instance are listed in the sequence `_attributes`.
    Each element of `_attributes` is an `Attribute` instance.

    """
    _attributes = ()

    def __init__(self, _template=None, **kwargs):
        self._init(kwargs, template=_template)

    def __str__(self):
        result = '<%s:' % (self.__class__.__name__,)
        for member in self._attributes:
            name = member.name()
            result = result + (' %s=%s;' % (name, getattr(self, name)()))
        result = result + '>'
        return result

    def _init(self, kwargs, nodefault=False, template=None):
        for member in self._attributes:
            name = member.name()
            value = UNDEFINED
            if name in kwargs:
                value = kwargs[name]
                assert isinstance(value, member.type()) or value == member.default(), \
                    ("Invalid attribute type", name, value, member.type())
                if __debug__:
                    del kwargs[name]
            else:
                if template is not None:
                    assert isinstance(self, template.__class__)
                    try:
                        value = getattr(template, name)()
                    except AttributeError:
                        pass
                if value is UNDEFINED and not nodefault:
                    value = member.default()
            if value is not UNDEFINED:
                setattr(self, name, lambda value=value: value)
            if member.mutable():
                setattr(self, 'set_' + name,
                        lambda value, name=name: self._replace_value(name, value))
        assert not kwargs, ("Extra initialization arguments", tuple(kwargs.keys()))

    def _replace_value(self, name, value):
        setattr(self, name, lambda value=value: value)

    def copy(self, **kwargs):
        result = copy.copy(self)
        result._init(kwargs, nodefault=True)
        return result

    def __eq__(self, other):
        if self.__class__ != other.__class__:
            return False
        for attribute in self._attributes:
            name = attribute.name()
            if getattr(self, name) != getattr(other, name):
                return False
        return True

    def __ne__(self, other):
        # Implied automatically in Python 3 so can be removed when dropping Python 2 support.
        return not self.__eq__(other)

    __hash__ = None


class SizedIterator:
    """Simple wrapper for an iterable of a known length."""

    def __init__(self, iterable, length):
        self._iter = iter(iterable)
        self._len = length

    def __iter__(self):
        return self

    def __next__(self):
        return next(self._iter)

    next = __next__ # TODO NOPY2: remove

    def __len__(self):
        return self._len


class DBParams(object):
    """Provides access to shared parameters.

    Shared parameters provide a way to share global and user specific values
    between the database and application code.  They are defined by
    `Application.params` and accessed through `pytis.api.app`. `app.param.foo`
    is a `DBParams` instance for the `pytis.presentation.SharedParams`
    specification named 'foo'.

    The `DBParams` instance provides access to the parameter values through its
    public attributes.  Their names correspond to the names of the columns
    present in the data object represented by the instance.  When read, the
    attributes return the internal Python value of the column, when assigned,
    they update the value in the database.

    It is not possible to use a parameter named `add_callback`, `cbvalue` and
    `reload` due to the presence of the public methods of the same name.

    """
    _lock = _thread.allocate_lock()

    def __init__(self, name, condition=None):
        self._name = name
        self._condition = condition
        self._callbacks = {}

    def __getattr__(self, name):
        if name in ('_row', '_data'):
            self._data = data_object(self._name)
            self._data.add_callback_on_change(self._on_change)
            self._select()
            return self.__dict__[name]
        elif name in self._row:
            return self._row[name].value()
        else:
            raise AttributeError("'%s' object for '%s' has no attribute '%s'" %
                                 (self.__class__.__name__, self._name, name))

    def __setattr__(self, name, value):
        if name.startswith('_'):
            super(DBParams, self).__setattr__(name, value)
        elif name in self._row:
            import pytis.data
            row = pytis.data.Row(((name, pytis.data.Value(self._row[name].type(), value)),))
            key = [self._row[c.id()] for c in self._data.key()]
            with Locked(self._lock):
                updated_row, success = self._data.update(key, row)
                if not success:
                    raise ProgramError(
                        "Failed updating DBParams {} row {} column {} to {!r}: {}".format(
                            self._name, [v.value() for v in key], name, value,
                            updated_row or 'no cause given'))
                if updated_row:
                    self._row = updated_row
            if not updated_row:
                # The update succeeded, but the data object was unable to determine
                # the resulting row, so the cached row must be refreshed explicitly.
                # Not within the 'Locked' block above as _select() acquires the same
                # non-reentrant lock.
                self._select()
        else:
            raise AttributeError("'%s' object for '%s' has no attribute '%s'" %
                                 (self.__class__.__name__, self._name, name))

    def __contains__(self, key):
        return key in self._row

    def _select(self):
        data = self._data
        with Locked(self._lock):
            data.select(condition=self._condition)
            row = data.fetchone()
            if row:
                self._row = row
            else:
                raise ProgramError("Failed getting DBParams {} row for {}.".format(
                    self._name, self._condition))
            data.close()

    def _on_change(self):
        orig_row = self._row
        self._select()
        for name, callbacks in self._callbacks.items():
            if self._row[name].value() != orig_row[name].value():
                for callback in callbacks:
                    callback()

    def add_callback(self, name, callback):
        """Register a callback called on given parameter change.

        The callback function is called without arguments whenever the value of
        given parameter changes.

        """
        assert name is None or name in self._row
        self._callbacks.setdefault(name, []).append(callback)

    def cbvalue(self, name, cbcolumn):
        """Return the value of given codebook column for given parameter.

        Arguments:
          name (str): Name of the parameter with a codebook (enumerator).
          cbcolumn (str): Codebook column name.

        Returns:
          The codebook column value, or None if the codebook doesn't include the
          record for the current value of parameter name.

        Raises:
          `ValueError`: If given column has no enumerator in the underlying data
            object.

        """
        value = self._row[name]
        enumerator = value.type().enumerator()
        if not enumerator:
            raise ValueError("Column '%s' has no enumerator!" % name)
        row = enumerator.row(value.value())
        if not row:
            return None
        return row[cbcolumn].value()

    def reload(self):
        """Explicitly reload parameter values.

        Values normally reload automatically thanks to DB notifications. However
        it may be practical in certain situations to make sure you are working
        with up-to-date values.

        """
        self._on_change()


class CLI(object):
    """Declarative command-line interface with subcommands.

    Wraps :mod:`argparse` to define a multi-command CLI in a declarative style.
    Each command is a plain function decorated with :meth:`command`, with its
    argument definitions given as a tuple of :meth:`arg` calls.

    Example::

        cli = pytis.util.CLI(__doc__.splitlines()[0], (
            CLI.arg('--verbose', '-v', action='store_true', help="Verbose output"),
        ))

        @cli.command("Frobnicate the widget.", (
            cli.arg('name', help="Widget name"),
        ))
        def frobnicate(args):
            ...

        if __name__ == '__main__':
            cli.main()

    For backwards compatibility, ``arguments`` may also be a callable receiving
    ``parser.add_argument`` as its sole argument (the original lambda style).

    """

    @staticmethod
    @functools.wraps(argparse.ArgumentParser.add_argument)
    def arg(*args, **kwargs):
        # Full type annotations are in util.pyi — keyword-only parameters after
        # *args require Python 3 syntax incompatible with this module.
        # TODO NOPY2: Define type annotations directly in method signatures.
        """Create an argument specification for use with :class:`CLI`.

        Arguments and keyword arguments are identical to those of
        :meth:`argparse.ArgumentParser.add_argument`.  Returns an opaque
        specification object to be collected in a tuple and passed as the
        ``arguments`` parameter of :meth:`__init__` or :meth:`command`.

        """
        return (args, kwargs)

    @staticmethod
    def _apply_arguments(arguments, add_argument):
        if callable(arguments):
            arguments(add_argument)
        else:
            for args, kwargs in arguments:
                add_argument(*args, **kwargs)

    def __init__(self, description, arguments=(), config=False):
        """Initialize the CLI.

        Arguments:

          description -- Program description shown in the top-level --help output.

          arguments -- Tuple of :meth:`arg` calls defining options common to
            all subcommands (global options).  For backwards compatibility, a
            callable receiving ``parser.add_argument`` is also accepted.
            Defaults to no global options.

          config -- If true, a required global ``--config`` option is added
            automatically and the named pytis configuration file is loaded
            before the selected subcommand is invoked.

        """
        self._description = description
        self._global_arguments = arguments
        self._config = config
        self._commands = []

    def command(self, help='', arguments=(), name=None, config=False):
        """Decorator to register a function as a CLI subcommand.

        Arguments:
          help -- Short description shown in the top-level command listing.
          arguments -- Tuple of :meth:`arg` calls defining the command's
            arguments and options.  For backwards compatibility, a callable
            receiving ``parser.add_argument`` is also accepted.
          name -- Subcommand name as used on the command line.  Defaults to
            the decorated function's ``__name__`` with underscores replaced
            by hyphens.
          config -- If true, ``--config`` is required for this command (an
            error is raised if not provided) and the named pytis configuration
            file is loaded before the command is invoked.  The ``--config``
            option is placed in the global (pre-subcommand) position, same as
            when ``config=True`` is passed to :meth:`__init__`.

        The decorated function receives the parsed :class:`argparse.Namespace`
        as its sole argument.

        """
        def decorator(func):
            self._commands.append((func, name or func.__name__.replace('_', '-'), help, arguments,
                                   config))
            return func
        return decorator

    def main(self, argv=None):
        """Parse command-line arguments and invoke the selected subcommand.

        Arguments:
          argv -- List of argument strings to parse.  Defaults to
            ``sys.argv[1:]`` when ``None``.  Useful for testing.

        Returns the value returned by the subcommand, so that commands may
        signal failure by an exit code::

            if __name__ == '__main__':
                sys.exit(cli.main())

        """
        parser = argparse.ArgumentParser(description=self._description, add_help=False)
        parser.add_argument('--help', action='help', help='Show help and exit')
        if self._config or any(cmd[4] for cmd in self._commands):
            parser.add_argument('--config', metavar='FILE', required=self._config,
                                help='Pytis configuration file path')
        self._apply_arguments(self._global_arguments, parser.add_argument)
        subparsers = parser.add_subparsers(dest='command_name')
        subparsers.required = True
        for func, name, help_text, arguments, command_config in self._commands:
            p = subparsers.add_parser(name, help=help_text, add_help=False)
            p.add_argument('--help', action='help', help='Show help and exit')
            self._apply_arguments(arguments, p.add_argument)
            p.set_defaults(command=func, command_config=command_config)
        args = parser.parse_args(argv)
        if args.command_config and not args.config:
            parser.error('--config is required for the {} command'.format(args.command_name))
        if self._config or args.command_config:
            import pytis
            pytis.config.add_command_line_options(('pytis', '--config', args.config))
        return args.command(args)


class object_2_5(object):
    """Base class emulating Python 2.5 object class.

    Unlike object class in Python 2.6 it consumes any keyword arguments. This
    makes handling some multiple inheritance situations easier.

    """

    def __init__(self, **kwargs):
        object.__init__(self)


# Functions

def identity(x):
    """Vrať x."""
    return x


def is_(x, y):
    """Vrať pravdu, právě když je 'x' identické s 'y' ve smyslu operátoru 'is'.

    'x' a 'y' mohou být libovolné objekty.

    """
    return x is y


def xor(x, y):
    """Vrať pravdivostní hodnotu exkluzivního OR výrazů x a y."""
    return (x and not y) or (not x and y)


def xtuple(x):
    """Vrať 'x' jako tuple.

    Je-li 'x' sekvence, vrať tuple, jehož prvky se shodují s prvky 'x'.  Jinak
    vrať tuple, jehož jediným prvkem je 'x'.

    """
    if is_sequence(x):
        return tuple(x)
    else:
        return (x,)


def xlist(x):
    """Vrať 'x' jako list.

    Je-li 'x' sekvence, vrať list, jehož prvky se shodují s prvky 'x'.  Jinak
    vrať list, jehož jediným prvkem je 'x'.

    """
    if is_sequence(x):
        return list(x)
    else:
        return [x]


def position(element, sequence, key=identity):
    """Vrať pozici element v sequence.

    Pokud se element v sequence nenachází, vrať `None`.

    Porovnání prvků je prováděno operátorem ==.  Hodnoty prvků sequence jsou
    získávány funkcí key, která musí jako svůj jediný argument přijímat prvky
    sequence.

    """
    for i in range(len(sequence)):
        if key(sequence[i]) == element:
            return i
    else:
        return None


def find(element, sequence, key=identity, test=operator.eq):
    """Vrať nejlevější prvek sequence rovnající se element.

    Pokud se element v sequence nenachází, vrať `None`.

    Arguments:
      key: Funkce jednoho argumentu, kterým je prvek sequence, vracející hodnotu
        pro porovnání s element.
      test: Funkce dvou argumentů, z nichž první je element a druhý prvek
        sequence po aplikaci key.  Je-li zadáno, provádí se porovnání touto
        funkcí, jinak se porovnání provádí operátorem ==.

    """
    for elt in sequence:
        if test(element, key(elt)):
            return elt
    else:
        return None


def assoc(item, alist):
    """Vrať nejlevější prvek z alist, jehož první prvek se rovná item.

    Pokud takový prvek neexistuje, vrať `None`.  Porovnání se provádí operátorem
    ==.

    alist musí být sekvence neprázdných sekvencí.

    """
    return find(item, alist, key=(lambda x: x[0]))


def rassoc(item, alist):
    """Vrať nejlevější prvek z alist, jehož druhý prvek se rovná item.

    Pokud takový prvek neexistuje, vrať `None`.  Porovnání se provádí operátorem
    ==.

    alist musí být sekvence dvouprvkových sekvencí.

    """
    return find(item, alist, key=(lambda x: x[1]))


def remove_duplicates(items):
    # type: (Iterable) -> list
    """Return a list containing each item of 'items' just once."""
    return list(set(items))


def flatten(list):
    """Vrať list bez vnořených sekvencí.

    Arguments:
      list: Libovolná sekvence.

    Returns:
      Sekvenci tvořenou prvky sekvence list, přičemž každý prvek, který je sám
      sekvencí, je ve vrácené sekvenci rekurzivně nahrazen svými prvky.

    """
    result = []
    if is_sequence(list):
        result += functools.reduce(operator.add, [flatten(x) for x in list], [])
    else:
        result.append(list)
    return result


def nreverse(list):
    """Vrať prvky list v opačném pořadí.

    Funkce je destruktivní, tj. hodnota list je v ní změněna.

    Arguments:
      list: Libovolný list.

    """
    list.reverse()
    return list


def strxfrm(string):
    # type: (str) -> str
    """Return a string transformation for locale aware sorting.

    Like, locale.strxfrm, but addresses some compatibility issues.

    """
    if sys.platform == 'darwin':
        # locale.strxfrm sorts incorrectly on macOS and for some strings it even
        # fails with "OSError: [Errno 22] Invalid argument".
        # Normalize is not a 100% replacement for strxfrm, but at least improves the
        # result sufficiently for the non-primary platform...
        import unicodedata
        return unicodedata.normalize('NFKD', string)
    else:
        import locale
        return locale.strxfrm(string)



def sameclass(o1, o2, strict=False):
    # type: (object, object, bool) -> bool
    """Vrať pravdu, právě když 'o1' a 'o2' jsou instance téže třídy.

    Je-li argument 'strict' pravdivý, musí se rovnat třídy obou objektů 'o1' a
    'o2' ve smyslu operátoru '=='.  V opačném případě postačí rovnost jmen tříd
    a jejich modulů.

    """
    try:
        c1 = o1.__class__
        c2 = o2.__class__
    except Exception:
        return False
    if c1 == c2:
        return True
    else:
        if strict:
            return False
        else:
            return c1.__name__ == c2.__name__ and c1.__module__ == c2.__module__


def _mro(class_):
    def dfs(dfs, queue, found):
        if queue:
            head = queue[0]
            if head in found:
                result = dfs(dfs, queue[1:], found)
            else:
                found.append(head)
                result = dfs(dfs, list(head.__bases__) + queue[1:], found)
        else:
            result = found
        return result
    return dfs(dfs, [class_], [])


_public_attributes = {}


def public_attributes(class_, prefix=None):
    """Vrať tuple všech jmen veřejných atributů třídy 'class_'.

    Vrácená jména jsou strings a obsahují i poděděné atributy.  Nejsou mezi nimi
    však žádná jména začínající podtržítkem.  Jména atributů jsou ve vrácené
    sekvenci v pořadí dědičnosti počínaje od 'class_'.  Mohou se v nich
    vyskytovat duplicity.

    Dojde-li od posledního volání této funkce v 'class_' ke změně atributů, tato
    změna nemusí být zohledněna.

    """
    global _public_attributes
    try:
        return _public_attributes[(class_, prefix)]
    except KeyError:
        pass
    att = functools.reduce(operator.add, [[attr for attr in dir(c)
                                           if prefix is None or attr.startswith(prefix)]
                                          for c in _mro(class_)])
    result = tuple(remove_duplicates([s for s in att if not s or s[0] != '_']))
    _public_attributes[(class_, prefix)] = result
    return result


def public_attr_values(class_, prefix=None):
    """Return a tuple of values of all public attributes of class `class_`.

    Just a shorthand to get the values of attributes returned by
    `public_attributes`.

    """
    # Note: This function should actually be used in most assertions for use of
    # specification class constants.  They mostly use just public_attributes()
    # as they rely on the typical 1:1 mapping of attribute names and their
    # values.  But when this is not the case, public_attr_values() must be
    # used.
    return tuple(getattr(class_, attr) for attr in public_attributes(class_, prefix=prefix))


def argument_names(callable, var_positional=False, var_keyword=False):
    """Return names of all function/method arguments as a tuple of strings.

    The method argument 'self' is ignored.  The names are returned in the order
    in which the arguments are defined, including all keyword arguments.

    Only named arguments are taken into account by default.  Set
    'var_positional' to True to also return variable positional arguments such
    as '*args' and set 'var_keyword' to True to return also variable keyword
    arguments such as '**kwargs'.

    >>> def x(a, count, *names, **keys):
    ...     return count
    >>> argument_names(x)
    ('a', 'count')
    >>> argument_names(x, var_keyword=True)
    ('a', 'count', '**keys')
    >>> argument_names(x, var_positional=True)
    ('a', 'count', '*names')
    >>> argument_names(x, var_positional=True, var_keyword=True)
    ('a', 'count', '*names', '**keys')

    """
    if sys.version_info[0] == 2:
        # Follow the wrapped function as inspect.signature() does in Python 3.
        while getattr(callable, '__wrapped__', None):
            callable = callable.__wrapped__
        spec = inspect.getargspec(callable)
        args = spec.args
        if var_positional and spec.varargs:
            args.append('*' + spec.varargs)
        if var_keyword and spec.keywords:
            args.append('**' + spec.keywords)
    else:
        args = [{a.VAR_POSITIONAL: '*', a.VAR_KEYWORD: '**'}.get(a.kind, '') + a.name
                for a in inspect.signature(callable).parameters.values()
                if (a.kind == a.VAR_POSITIONAL and var_positional or
                    a.kind == a.VAR_KEYWORD and var_keyword or
                    a.kind not in (a.VAR_POSITIONAL, a.VAR_KEYWORD))]
    if args and args[0] == 'self':
        args = args[1:]
    return tuple(args)


def direct_public_members(obj):
    """Vrať tuple všech přímých veřejných atributů a metod třídy objektu obj.

    Přímými členy třídy jsou myšleny ty, které nejsou shodné se stejnojmenným
    členem některého předka třídy.  Veřejnými členy třídy jsou myšleny ty,
    jejichž název nezačíná podtržítkem.

    """
    if isinstance(obj, (ClassType, type)):
        cls = obj
    else:
        cls = obj.__class__

    def public_members(cls):
        return [(name, value) for name, value in inspect.getmembers(cls)
                if name and not name.startswith('_')]
    super_members = functools.reduce(operator.add,
                                     [public_members(b) for b in cls.__bases__],
                                     [])
    result = [name for name, value in public_members(cls)
              if find(value, [x[1] for x in super_members]) is None]
    return tuple(result)


def less(o1, o2):
    """Similar to < operator but handles `None` values.

    Arguments:
      o1: First object to compare.
      o2: Second object to compare.

    Returns:
      False if o2 is None.  True if o1 is None.  Otherwise the result of o1 <
      o2.

    """
    if o2 is None:
        return False
    if o1 is None:
        return True
    return o1 < o2


def less_equal(o1, o2):
    """Similar to <= operator but handles `None` values.

    Arguments:
      o1: First object to compare.
      o2: Second object to compare.

    Returns:
      True if both o1 and o2 are None.  False if o2 is None.  True if o1 is
      None.  Otherwise the result of o1 <= o2.

    """
    if o2 is None:
        return o1 is None
    if o1 is None:
        return True
    return o1 <= o2


def hash_attr(self, attributes):
    """Vrať hash-kód instance self.

    Kód je vytvářen dle hodnot attributes instance, v souladu s pythonovými
    pravidly pro hash kód.

    Arguments:
      self: Instance třídy, pro níž má být hash kód vytvořen.
      attributes: Sekvence jmen atributů (strings), jejichž hodnoty mají být při
        vytváření kódu uvažovány.

    """
    dict = self.__dict__

    def h(obj):
        if isinstance(obj, list):
            obj = tuple(obj)
        return hash(obj)
    return functools.reduce(operator.xor, [h(dict[a]) for a in attributes])


def is_sequence(x):
    """Vrať pravdu, právě když x je list nebo tuple."""
    return isinstance(x, (tuple, list))


def ecase(value, *settings):
    """Vrať hodnotu ze settings odpovídající value.

    Pokud value není v settings obsaženo, vyvolej výjimku `ProgramError`. Je-li
    v settings value obsaženo vícekrát, je uvažován první výskyt.

    Arguments:
      value: Libovolný objekt; je porovnáván s prvními prvky prvků settings
        operátorem ==.
      settings: Sekvence dvojic (KEY, VALUE), kde KEY odpovídá některé z možných
        hodnot value a VALUE je hodnota, kterou má funkce vrátit v případě shody
        KEY a value.

    Returns:
      VALUE z dvojice ze settings, jejíž KEY odpovídá value.

    """
    s = assoc(value, settings)
    if s is None:
        raise ProgramError('Invalid ecase value', value)
    return s[1]


class Locked(object):
    """Context manager for code protected by locking.

    Typical usage: `with Locked(my_lock):`.

    It is recommended to use this context manager instead of direct locking for
    the following reasons:

    - The calling locking code is somewhat shorter and safer.

    - locking is wrapped with some additional code for debugging and deadlock
      prevention.

    Arguments:
      lock: thread.lock instance to be used for locking.

    """

    _debug_lock = _thread.allocate_lock() if __debug__ else None
    _active_locks = {} if __debug__ else None

    def __init__(self, lock):
        self._lock = lock

    def __enter__(self):
        lock = self._lock
        if __debug__:
            self.__class__._debug_lock.acquire()
            try:
                self._thread_id = thread_id = _thread.get_ident()
                locks = self.__class__._active_locks.setdefault(thread_id, [])
                if lock in locks:
                    raise Exception('Deadlock detected')
                locks.append(lock)
            finally:
                self.__class__._debug_lock.release()
        lock.acquire()

    def __exit__(self, type, value, tb):
        lock = self._lock
        lock.release()
        if __debug__:
            self.__class__._debug_lock.acquire()
            try:
                self.__class__._active_locks[self._thread_id].remove(lock)
            finally:
                self.__class__._debug_lock.release()


def dev_null_stream(mode):
    """Vrať bezdatový stream.

    Vrácený stream je plnohodnotné file object a funguje jako zařízení /dev/null
    -- neposkytuje žádná data a všechna přijatá data zahazuje.

    Arguments:
      mode (str): Jeden ze stringů 'r' (nechť je vrácený stream otevřen pro
        čtení) nebo 'w' (nechť je vrácený stream otevřen pro zápis).

    """
    assert mode in ('r', 'w')
    return open('/dev/null', mode)


_mktempdir_counter = None


def mktempdir(prefix='pytis'):
    """Vytvoř podadresář v adresáři pro dočasné soubory.

    Adresář pro dočasné soubory je dán konfigurací.  Jméno podadresáře se skládá
    ze zadaného 'prefix', kterým musí být string, a generované přípony.

    Podadresář je vytvořen s přístupovými právy 0o700.  Není-li možné adresář z
    nějakého důvodu vytvořit, je vyvolána výjimka `FileError`.

    Vrací: Jméno vytvořeného adresáře včetně kompletní cesty.  Žádná dvě volání
    této funkce nevrátí stejné jméno; to však neplatí v případě použití threads,
    protože funkce není thread-safe.

    """
    import pytis
    global _mktempdir_counter
    if _mktempdir_counter is None:
        _mktempdir_counter = Counter()
    pattern = os.path.join(pytis.config.tmp_dir, '%s%d.%%d' % (prefix, os.getpid()))
    oldumask = os.umask(0o077)
    try:
        for i in range(1000):
            n = _mktempdir_counter.next()
            try:
                the_dir = pattern % n
                os.mkdir(the_dir, 0o700)
                break
            except OSError:
                pass
        else:
            raise FileError(pattern)
    finally:
        os.umask(oldumask)
    return the_dir


def format_byte_size(size):
    # type: (Union[int, float]) -> str
    """Return a human readable string representing given int bytesize."""
    size = float(size)
    units = ('B', 'kB', 'MB', 'GB')
    i = 0
    while size >= 1024 and i < len(units) - 1:
        size /= 1024
        i += 1
    return '%.4g ' % size + units[i]


_CAMEL_CASE_WORD = re.compile(r'[A-Z][a-z\d]*')


def split_camel_case(string):
    """Return a lowercase string using 'separator' to concatenate words."""
    return _CAMEL_CASE_WORD.findall(string)


def camel_case_to_lower(string, separator='-'):
    """Return a lowercase string using 'separator' to concatenate words."""
    return separator.join([w.lower() for w in split_camel_case(string)])


def nextval(seq, connection_name=None):
    # type: (str, Optional[str]) -> Callable[..., int]
    """Return a function generating next value from given DB sequence.

    The argument seq is the string name of a database sequence object.  The
    returned function accepts one optional argument transaction and returns the
    next value from given sequence when called.

    Designed for convenient specification of the default argument in the `Field`
    constructor, such as default=nextval('my_table_id_seq').

    """
    import pytis
    import pytis.data

    def conn_spec():
        return pytis.config.dbconnection
    counter = pytis.data.DBCounterDefault(seq, conn_spec, connection_name=connection_name)
    return lambda transaction=None: counter.next(transaction=transaction)


def rsa_encrypt(key, text):
    # type: (Optional[str], str) -> str
    """Return text encrypted using RSA key and base64 encoded as an ASCII string.

    If key is `None`, return `text` unchanged.

    Arguments:
      key (str): Public key to use for encryption, or `None`.
      text (str): Text to encrypt.

    """
    if key:
        try:
            from Cryptodome.PublicKey import RSA
            from Cryptodome.Cipher import PKCS1_OAEP
        except ImportError:
            from Crypto.PublicKey import RSA
            from Crypto.Cipher import PKCS1_OAEP
        rsa_key = RSA.importKey(key)
        cipher = PKCS1_OAEP.new(rsa_key)
        encrypted = cipher.encrypt(text.encode('utf-8'))
        return base64.b64encode(encrypted).decode('ascii')
    else:
        return text


def load_module(module_name):
    """Load and return module named `module_name`.

    The module is loaded including its parent modules.

    Arguments:
      module_name (str): The module name, it may contain dots.

    """
    module = __import__(module_name)
    components = module_name.split('.')[1:]
    while components:
        try:
            module = getattr(module, components.pop(0))
        except AttributeError:
            raise ImportError(module_name)
    return module

# TODO: kwargs -> **kwargs

def data_object(spec, kwargs=None, quiet=False):
    # type: (...) -> pytis.data.Data
    """Create a data object for given specification.

    Arguments:
      spec: Specification name as a string, `pytis.data.DataFactory` instance,
        or gensqlalchemy database object specification
        (`pytis.data.gensqlalchemy.SQLTable` or
        `pytis.data.gensqlalchemy.SQLView` instance).
      kwargs (dict): Keyword arguments passed to the data object constructor.
        The argument connection_data is added automatically if the data class is
        derived from `pytis.data.DBData`.
      quiet (bool): If true, database errors are not reported to the user (the
        wx application otherwise asks whether to try again), just
        `ProgramError` is raised.

    Raises:
      `ResolverError`: If data object creation fails due to name resolution.
      `ProgramError`: If data object creation fails for other reasons.

    """
    import pytis
    import pytis.data
    import pytis.data.gensqlalchemy
    if kwargs is None:
        kwargs = {}
    if isinstance(spec, type) and issubclass(spec, (pytis.data.gensqlalchemy.SQLTable,
                                                    pytis.data.gensqlalchemy.SQLView)):
        # Building the data object from a db specification lives in pytis.data.
        operation, args = pytis.data.create, (spec,)
    else:
        if isinstance(spec, basestring):
            factory = pytis.config.resolver.get(spec, 'data_spec')
        else:
            factory = spec
        assert isinstance(factory, pytis.data.DataFactory), factory
        if issubclass(factory.class_(), pytis.data.DBData):
            kwargs = dict(kwargs, connection_data=pytis.config.dbconnection)
        operation, args = factory.create, ()

    try:
        import pytis.form
    except Exception:
        return operation(*args, **kwargs)
    else:
        success, data = pytis.form.db_operation(operation, *args, quiet=quiet, **kwargs)
        if success:
            return data
        else:
            raise ProgramError("Unable to create data object:", spec)


def form_view_data(resolver, name, dbconnection_spec=None):
    """Return pair of specification objects (VIEW, DATA) for specification name.

    VIEW is instance of view specification and DATA is instance of the
    specification data object related to specification named name.

    Arguments:
      resolver (pytis.util.Resolver): Resolver to use to find the given
        specification.
      name (str): Name of the specification.

    """
    import pytis
    import pytis.util
    assert isinstance(resolver, pytis.util.Resolver), resolver
    assert isinstance(name, basestring), name
    if dbconnection_spec is None:
        dbconnection_spec = pytis.config.dbconnection
    view = resolver.get(name, 'view_spec')
    data_spec = resolver.get(name, 'data_spec')
    data = data_spec.create(dbconnection_spec=dbconnection_spec)
    return view, data


class Attachment:
    """Representation of an e-mail attachment for `send_mail` attachments.

    Arguments:

      filename (str): File name of the attachment (mandatory).
      data: Attachment data as bytes instance or an open file to read the
        attachment data from it; may be also None in which case the data is read
        from the file given by filename (which must be a full path which exists
        and is readable).
      mime_type (str): MIME type of the attachment; if None, the MIME type is
        automatically guessed from the filename extension.

    """

    def __init__(self, filename, data=None, mime_type=None):
        assert filename is None or isinstance(filename, basestring), filename
        assert data is None or isinstance(data, bytes) or hasattr(data, 'read'), data
        assert mime_type is None or isinstance(mime_type, basestring), mime_type
        self._filename = filename
        self._data = data
        self._mime_type = mime_type

    @property
    def filename(self):
        return os.path.basename(self._filename)

    @property
    def data(self):
        if self._data is None:
            with open(self._filename, 'rb') as f:
                data = f.read()
        elif isinstance(self._data, bytes):
            data = self._data
        else:
            try:
                data = self._data.read()
            finally:
                self._data.close()
        return data

    @property
    def mime_type(self):
        mime_type = self._mime_type
        if mime_type is None:
            mime_type, encoding = mimetypes.guess_type(self._filename)
            if mime_type is None or encoding is not None:
                # No guess could be made, or the file is encoded (compressed).
                mime_type = 'application/octet-stream'
        return mime_type


def send_mail(subject, text, to, sender, sender_name=None, cc=(), bcc=(),
              html=False, attachments=(), encryption_key=None,
              message_id=None, headers=(), smtp_server=None, smtp_port=25):
    """Send a MIME e-mail message.

    Arguments:
      subject (str): Message subject.
      text (str): Message text.
      to (str or list): Recipient address(es).
      sender (str): Sender address.
      sender_name (str): Optional human readable sender name; if not None, the
        name is added to the From header in the standard form: "sender name"
        <sender@email>.
      cc (str or list): "Carbon copy" recipient address(es).
      bcc (str or list): "Blind carbon copy" recipient address(es).
      html (bool): If True, the message text is considered HTML.
      attachments (tuple): Sequence of `Attachment` instances defining the files
        to attach to the message.  Items may also be strings which will be
        automatically converted to `Attachment` instances passing the string as
        their filename.
      encryption_key (str): Public PGP key used to encrypt the message in
        OpenPGP message format (don't encrypt when None).
      message_id (str): Message id to be used for the Message-Id header. The
        format must follow the RFC 2822 specification.
      headers (tuple): Additional headers to insert into the mail; a tuple of
        pairs (HEADER, VALUE) where HEADER is an ASCII string containing the
        header name (without the final colon) and VALUE is a string containing
        the header value.
      smtp_server (str): Specific SMTP server to use instead of the default
        given by configuration option smtp_server.
      smtp_port (int): Specific SMTP port to use instead of default 25.

    Raises:
      `EncryptionKeyError`: Invalid encryption key.  The key can not be imported.
        The data may be corrupted or in an unsupported format.
      `EncryptionError`: Encryption failed by given key.  Typically trying to use
        an expired key.
      `socket.gaierror`: Invalid SMTP server host name or address. socket.timeout:
      SMTP server refused connection.  Possibly invalid port or the server
        requires authentication or TLS.
      `smtplib.SMTPException`: Error during SMTP communication.  The server may
        refuse the sender address or have some other problem.

    """
    import smtplib
    import pytis
    msg = _compose_mail(subject, text, to, sender, sender_name=sender_name,
                        cc=cc, bcc=bcc, html=html, attachments=attachments,
                        encryption_key=encryption_key, message_id=message_id,
                        headers=headers)
    # Send the message.
    server = smtplib.SMTP(smtp_server or pytis.config.smtp_server, smtp_port)
    try:
        # TODO: May be just server.send_message(msg) on Python 2 support end.
        server.sendmail(sender, xtuple(to) + xtuple(cc) + xtuple(bcc), msg.as_string())
    finally:
        server.quit()


def send_bug_report(einfo, message=None, sender=None):
    """Send bug report for given exception info.

    The message is sent to `pytis.config.sender_address`.  Success is logged. In
    case of any problem during sending the message, the problem is logged as
    well as the unsent bug report message.

    Arguments:
      einfo: Exception details as obtained from sys.exc_info().
      message (str): Additional information added to the error message composed
        automatically based on einfo.
      sender (str): Sender email address, or None (pytis.config.sender_address
        is used by default).

    """
    import email.utils
    import pytis
    from pytis.util import log, OPERATIONAL


    import pytis.form
    pytis.form.app.wx_yield(full=True)
    time.sleep(0.1)

    def footprint(einfo):
        tb = einfo[2]
        while tb.tb_next is not None:
            tb = tb.tb_next
        return '{} at {} line {}'.format(
            einfo[0].__name__,
            os.path.split(tb.tb_frame.f_code.co_filename)[-1],
            tb.tb_lineno,
        )

    subject = '{}: {}'.format(
        pytis.config.bug_report_subject or "Error",
        footprint(einfo),
    )
    if message:
        message += "\n\n"
    else:
        message = ''
    message += exception_info(einfo)
    try:
        if not sender and not pytis.config.sender_address:
            raise ProgramError("Configuration option 'sender_address' not set.")
        if not pytis.config.bug_report_address:
            raise ProgramError("Configuration option 'bug_report_address' not set.")
        to = pytis.config.bug_report_address
        send_mail(subject, message, to, sender or pytis.config.sender_address,
                  message_id=email.utils.make_msgid('pytis_bugs'))
        log(OPERATIONAL, "Bug report sent to {}:".format(to), subject)
        return True
    except Exception as e:
        log(OPERATIONAL, "Failed sending bug report: {}:".format(footprint(sys.exc_info())), e)
        log(OPERATIONAL, subject)
        log(OPERATIONAL, message)
        return False


class SendMailError(Exception):
    """Base class for exceptions raised by `send_mail`."""
    def __init__(self, message, **kwargs):
        super(SendMailError, self).__init__(message)
        self.__dict__.update(kwargs)


class EncryptionKeyError(SendMailError):
    """Invalid encryption key.

    The key can not be imported.  The data may be corrupted or in an unsupported
    format.

    """
    pass


class EncryptionError(SendMailError):
    """Encryption failed by given key.

    Typically trying to use an expired key.

    """
    pass


def _compose_mail(subject, text, to, sender, sender_name=None, cc=(), bcc=(),
                  html=False, attachments=(), encryption_key=None,
                  message_id=None, headers=()):
    import email.message
    from email.header import Header
    from email.mime.multipart import MIMEMultipart
    from email.mime.audio import MIMEAudio
    from email.mime.base import MIMEBase
    from email.mime.image import MIMEImage
    from email.mime.text import MIMEText
    from email import encoders

    assert isinstance(subject, basestring), subject
    assert isinstance(text, basestring), text
    assert isinstance(to, (basestring, tuple, list)), to
    assert isinstance(sender, basestring), sender
    assert sender_name is None or isinstance(sender_name, basestring), sender_name
    assert isinstance(cc, (basestring, tuple, list)), cc
    assert isinstance(bcc, (basestring, tuple, list)), bcc
    assert isinstance(html, bool), html
    assert isinstance(attachments, (tuple, list)), attachments
    assert message_id is None or isinstance(message_id, basestring), message_id
    assert encryption_key is None or isinstance(encryption_key, basestring), encryption_key

    # Set up message headers.
    if encryption_key:
        multipart_type = 'encrypted'
    elif attachments:
        multipart_type = 'mixed'
    else:
        multipart_type = 'alternative'
    msg = MIMEMultipart(multipart_type)
    msg['Subject'] = subject
    if sender_name:
        # Encode the sender name (potentially containing non-ascii characters)
        # separately bacause if we let the message encode the whole string,
        # it will not match the desired "name" <email> format anymore and some
        # clients will not display it correctly and it will also often be
        # classified as spam.
        msg['From'] = '"{}" <{}>'.format(Header(sender_name, 'utf-8').encode(), sender)
    else:
        # Angle brackets seem to help some mail readers to display sender name from
        # their address book.
        msg['From'] = '<{}>'.format(sender)
    msg['To'] = ', '.join(xtuple(to))
    msg['Date'] = email.utils.formatdate(localtime=1)
    if cc:
        msg['Cc'] = ', '.join(xtuple(cc))
    if bcc:
        msg['Bcc'] = ', '.join(xtuple(bcc))
    if message_id:
        msg['Message-ID'] = message_id
    for header, value in headers:
        msg[header] = value

    if encryption_key:
        # Compose OpenPGP encrypted message.
        import gnupg
        try:
            # Work around gnupg > 2.1.19/Python gnupg module version incompatibility.
            gnupg._parsers.Verify.TRUST_LEVELS["ENCRYPTION_COMPLIANCE_MODE"] = 23
        except:
            pass
        message_to_encrypt = _compose_mail(subject, text, to, sender, sender_name=sender_name,
                                           cc=cc, bcc=bcc, html=html, attachments=attachments)
        msg['Content-transfer-encoding'] = '8bit'
        msg.preamble = 'This is an OpenPGP/MIME encrypted message (RFC 2440 and 3156)'
        submsg = email.message.Message()
        submsg['Content-Type'] = 'application/pgp-encrypted'
        submsg['Content-Description'] = 'PGP/MIME version identification'
        submsg.set_payload('Version: 1\n')
        msg.attach(submsg)
        content = email.message.Message()
        content.add_header('Content-Type', 'application/octet-stream', name='encrypted.asc')
        content.add_header('Content-Description', 'OpenPGP encrypted message')
        content.add_header('Content-Disposition', 'attachment', filename='encrypted.asc')
        with tempfile.NamedTemporaryFile() as tmp:
            gpg = gnupg.GPG(keyring=tmp.name, options=('--no-secmem-warning', '--always-trust',
                                                       '--no-default-keyring'))
            imported = gpg.import_keys(encryption_key)
            if not imported or not imported.fingerprints:
                raise EncryptionKeyError('No valid PGP key found in given encryption key')
            result = gpg.encrypt(message_to_encrypt.as_string(), imported.fingerprints[0])
            if not result.ok:
                raise EncryptionError('Encryption failed',
                                      status=result.status, detail=result.stderr)
        content.set_payload(str(result))
        msg.attach(content)
    else:
        # Compose message body.
        msg.attach(MIMEText(text, 'html' if html else 'plain', 'utf-8'))
        # Process the attachments.
        for attachment in attachments:
            if isinstance(attachment, basestring):
                attachment = Attachment(attachment)
            maintype, subtype = attachment.mime_type.split('/', 1)
            if maintype == 'text':
                submsg = MIMEText(attachment.data, subtype, 'utf-8')
            elif maintype == 'image':
                submsg = MIMEImage(attachment.data, subtype)
            elif maintype == 'audio':
                submsg = MIMEAudio(attachment.data, subtype)
            else:
                submsg = MIMEBase(maintype, subtype)
                submsg.set_payload(attachment.data)
                encoders.encode_base64(submsg)
            submsg.add_header('Content-Disposition', 'attachment', filename=attachment.filename)
            msg.attach(submsg)
    return msg

# Miscellaneous


UNDEFINED = object()
"""Object representing an undefined value.

    Typically used as a default value of optional arguments to avoid the need to
    define and check using **kwargs.

"""


# Debugging functions


def debugger():
    """Vyvolej interaktivní debugger.

    Užitečné pouze pro ladění.

    """
    import pdb
    pdb.set_trace()


_mem_info = None


def mem_info():
    """Vypiš na standardní chybový výstup informaci o paměti.

    Užitečné pouze pro ladění.

    """
    global _mem_info
    if _mem_info is None:
        class MemInfo(object):

            def __init__(self):
                self._length = 0
                self._report_length = 1
                self._count = Counter()

            def update(self):
                glen = len(gc.garbage)
                if glen != self._length:
                    nlen = gc.collect()
                    sys.stderr.write(
                        'Pending data length: %s; uncollectable: %s\n' %
                        (glen, nlen))
                    self._length = glen
                    if glen > self._report_length:
                        sys.stderr.write('Pending data: %s\n' % gc.garbage)
                        self._report_length = 2 * glen
        _mem_info = MemInfo()
    _mem_info.update()


def ipython():
    """Vyvolej embedded IPython."""
    try:
        from IPython.Shell import IPShellEmbed
    except ImportError:
        sys.stderr.write('IPython not available\n')
        return
    args = ['-pi1', 'In2<\\#>: ', '-pi2', '   .\\D.: ',
            '-po', 'Out<\\#>: ', '-nosep']
    ipshell = IPShellEmbed(
        args,
        banner='---\nEntering IPython, hit Ctrl-d to continue the program.',
        exit_msg='Leaving IPython.\n---')
    locals = inspect.currentframe().f_back.f_locals
    ipshell(locals)


def deepstr(obj):
    """Return a string form of 'obj'.

    If 'obj' is a sequence, apply the function on it recursively.  The function
    is intended to be primarily used in logging, for various purposes.

    """
    if is_sequence(obj):
        template = u'(%s,)' if isinstance(obj, tuple) else u'[%s]'
        transformed = template % (', '.join(deepstr(x) for x in obj),)
    elif isinstance(obj, unistr):
        transformed = u'"%s"' % (obj.replace('"', '\\"'),)
    elif isinstance(obj, str):
        transformed = '"%s"' % (obj.replace('"', '\\"'),)
    else:
        transformed = obj
    if sys.version_info[0] == 2:
        try:
            result = unistr(transformed)
        except UnicodeEncodeError:
            result = transformed.encode('unicode_escape')
        except Exception:
            try:
                result = unistr(repr(transformed))
            except Exception:
                result = '<<unicode conversion error>>'
    else:
        result = str(transformed)
    return result


def format_traceback():
    # type: () -> str
    """Vrať zformátovaný traceback aktuální výjimky, jako string."""
    import traceback
    einfo = __, einstance, tb = sys.exc_info()
    tblist = traceback.format_exception(*einfo)
    tbstring = ''.join(tblist)
    return tbstring


def exception_info(einfo=None):
    """Vrať podrobný výpis informací o aktuální výjimce, jako string.

    Tento výpis je založen na funkcích modulu cgitb, avšak místo HTML vrací
    obyčejný textový string.

    Arguments:
      einfo: Informace o výjimce ve tvaru vraceném funkcí sys.exc_info(), nebo
        None (v kterémžto případě je tato informace získána automaticky).

    """
    # Inicializace
    etype, evalue, etb = einfo or sys.exc_info()
    context = 5
    import os
    import time
    import traceback
    import linecache
    import inspect
    # Sestavení hlavičky
    if inspect.isclass(etype):
        etype = etype.__name__
    date = time.ctime(time.time())
    head = '%s, %s\n' % (str(etype), date)
    indent = ' ' * 5
    # Frames
    frames = []
    records = inspect.getinnerframes(etb, context)
    for frame, file, lnum, func, lines, index in records:
        file = file and os.path.abspath(file) or '?'
        args, varargs, varkw, locals = inspect.getargvalues(frame)
        call = ''
        if func != '?':
            call = ('in ' + func +
                    inspect.formatargvalues(args, varargs, varkw, locals,
                                            formatvalue=lambda value: '=' + deepstr(value)))
            highlight = {}

        def reader(lnum=[lnum]):
            highlight[lnum[0]] = 1
            try:
                return linecache.getline(file, lnum[0])
            finally:
                lnum[0] = lnum[0] + 1
        vars = cgitb.scanvars(reader, frame, locals)
        rows = ['%s %s\n' % (file, call)]
        if index is not None:
            i = lnum - index
            for line in lines:
                num = ' ' * (5 - len(str(i))) + str(i) + ' '
                line = '%s%s' % (num, line)
                if i in highlight:
                    rows.append('=> ' + line)
                else:
                    rows.append('   ' + line)
                i = i + 1
        done, dump = {}, []
        for name, where, value in vars:
            if name in done:
                continue
            done[name] = True
            if value is not cgitb.__UNDEF__:
                if where == 'global':
                    name = 'global ' + name
                elif where == 'local':
                    pass
                else:
                    name = where + name.split('.')[-1]
                dump.append('%s = %s' % (name, deepstr(value)))
            else:
                dump.append(name + ' undefined')
        rows.append(', '.join(dump))
        frames.append(' '.join(rows) + '\n')
    exception = ['%s: %s' % (str(etype), str(evalue))]
    if not inspect.isclass(evalue):
        for name in dir(evalue):
            value = deepstr(getattr(evalue, name))
            exception.append('\n%s%s =\n%s' % (indent, name, value))
    return (head + '\n' + ' '.join(traceback.format_exception(etype, evalue, etb)) +
            '\n' + ' '.join(frames) +
            '\n' + ' '.join(exception))


def stack_info(depth=None, relative_paths=False):
    """Vrať obsah zásobníku volání jako string.

    String je zformátovaný podobně jako Pythonový traceback, poslední volání je
    na konci.

    Argumenty:
      depth: Pokud není None, omezí výstup na zadaný počet frames počítaných od
        místa volání (tj. zachová kontext bezprostředně vedoucí k volání
        stack_info(), zbytek zásobníku ořeže).
      relative_paths: Pokud True, ořeže absolutní cestu na relativní vůči
        kořenovému adresáři balíku (adresář v sys.path, ze kterého byl modul
        načten).  Výstup je tak výrazně kratší a přehlednější.

    Funkce je typicky určena k ladění.

    """
    stack = inspect.stack()[1:]
    if depth is not None:
        stack = stack[:depth]
    if relative_paths:
        base_paths = [base + '/' for base in sorted(sys.path, key=len, reverse=True) if base]
    else:
        base_paths = []

    def fmt_path(path):
        for prefix in base_paths:
            if path.startswith(prefix):
                return path[len(prefix):]
        return path

    return "\n".join(['  File "%s", line %d, in %s' % (fmt_path(frame[1]), frame[2], frame[3]) +
                      (frame[5] and ':\n    %s' % frame[5] or '')
                      for frame in reversed(stack)])


def _application_specification():
    """Return the application specification instance or None if not defined."""
    import pytis
    from .resolver import ResolverError
    try:
        return pytis.config.resolver.specification('Application')
    except ResolverError:
        return None


def resource_dirs():
    """Return the list of directories where browser resources are searched.

    The list contains the application specific directories from the
    configuration option 'resource_path' and from the method 'resource_path()'
    of the application specification ('pytis.presentation.Application')
    followed by Pytis built-in resource directories.  The LCG built-in resource
    directory is not included as it is added automatically by
    'lcg.ResourceProvider'.

    """
    import pytis
    dirs = list(pytis.config.resource_path)
    application = _application_specification()
    if application:
        dirs.extend(application.resource_path())
    dirs.append(os.path.join(os.path.dirname(pytis.__file__), 'assets', 'resources'))
    dirs.append(os.path.join(user_guide_dir(), 'img'))
    return dirs


def user_guide_dir():
    """Return the name of the directory of the Pytis user guide.

    It contains the texts read by 'pytis.help.help.HelpTopics' and the images
    in the subdirectory 'img'.

    """
    import pytis
    return os.path.join(os.path.dirname(os.path.abspath(pytis.__file__)),
                        'assets', 'help', 'pytis')


def default_stylesheets():
    """Return the list of style sheet file names used for contents displayed in the browser.

    The list contains the style sheets from the configuration option
    'stylesheets' followed by those returned by the method 'stylesheets()' of
    the application specification ('pytis.presentation.Application').

    """
    import pytis
    stylesheets = list(pytis.config.stylesheets)
    application = _application_specification()
    if application:
        stylesheets.extend(application.stylesheets())
    return stylesheets


def lcg_node(content, title=None, resource_path=(), resources=()):
    """Return lcg.ContentNode for given content with given resources.

    Arguments:
      content: lcg.Content instance or a sequence of such instances.
      resource_path (tuple): Sequence of additional filesystem directory names
        where resource files referred from the document (images, style sheets,
        scripts) are searched.  The directories returned by `resource_dirs()`
        are appended automatically.  The arrangement of files in resource
        directories must follow the standard expected by lcg.ResourceProvider.
      resources (list): List of lcg.Resource instances or string resource file
        names.  The lcg.Resource instances will be passed to the resource
        provider as statically defined resources.  The string names will be
        allocated through the resource provider (searched within resource_path).

    Returns:
      The content as an lcg.ContentNode instance.

    """
    import lcg
    resource_provider = lcg.ResourceProvider(
        dirs=list(resource_path) + resource_dirs(),
        resources=[r for r in resources if isinstance(r, lcg.Resource)],
    )
    for r in resources:
        if not isinstance(r, lcg.Resource):
            assert isinstance(r, basestring)
            resource_provider.resource(r)
    return lcg.ContentNode('', title=title, content=content, resource_provider=resource_provider)


def parse_lcg_text(text, resource_path=(), resources=()):
    """Return lcg.ContentNode created by parsing given LCG Structured Text.

    Arguments:
      text (str): The source text in LCG structured text format.
      resource_path: As in `lcg_node`.
      resources: As in `lcg_node`.

    Returns:
      The content as an lcg.ContentNode instance.

    """
    import lcg
    content = lcg.Parser().parse(text)
    return lcg_node(content=content, resource_path=resource_path, resources=resources)

def content(content, format=None, resources=()):
    """Return lcg.ContentNode created from given content.

    Arguments:
      content: Content as a string, lcg.Content instance or a sequence of
        lcg.Content instances.  lcg.Content instance is returned as is, sequence
        of lcg.Content instances is wrapped in a newly created lcg.Container
        instance (passing it given resources) and a string is converted to
        lcg.Content according to the format argument value.
      format: Input format of the text content as one of TextFormat constants.
        TextFormat.PLAIN for preformatted plain text, TextFormat.HTML for HTML
        source fragment (excluding <html>, <head> and <body> tags) or
        TextFormat.LCG for LCG structured text source to be processed by LCG
        Parser.  This argument is irrelevant if content is not given as a
        string.  If None, the default format is TextFormat.LCG.
      resources (list): List of lcg.Resource instances or string resource file
        names assigned to the content.  File names are converted to
        lcg.Resource instances of the matching type (such as
        lcg.Stylesheet('xy.css') for 'xy.css').  Resources not bound to any
        data are located in resource directories when the content is displayed
        in the browser (see 'resource_dirs()').

    The content is returned as an 'lcg.Content' instance.

    """
    import lcg
    # TODO: Consider supporting resource file names directly in 'lcg.Content'
    # to get rid of the inconsistency between 'lcg.Content' and this function.
    resources = [lcg.Resource.subclass(r)(r) if isinstance(r, basestring) else r
                 for r in resources]
    if isinstance(content, basestring):
        from pytis.presentation import TextFormat
        if format is None or format == TextFormat.LCG:
            content = lcg.Container(lcg.Parser().parse(content), resources=resources)
        elif format == TextFormat.PLAIN:
            assert not resources, resources
            content = lcg.PreformattedText(content)
        elif format == TextFormat.HTML:
            assert not resources, resources
            content = lcg.HtmlContent(content)
        else:
            raise ProgramError('Invalid content format:', format)
    else:
        assert format is None, format
        if isinstance(content, (tuple, list)) or resources:
            content = lcg.Container(content, resources=resources)
        else:
            assert isinstance(content, lcg.Content), content
    return content


def lcg_to_html(text, styles=None, resource_path=()):
    # type: (str, Optional[tuple], tuple) -> str
    """Return given LCG structured text converted to HTML.

    Arguments:
      text (str): The source text in LCG structured text format.
      styles (tuple): Sequence of style sheet file names to be embedded as
        inline styles in the final document.  These files are searched in
        resource directories as described below.  If None, the styles returned
        by `default_stylesheets()` are used.
      resource_path (tuple): Sequence of additional filesystem directory names
        where resource files (style sheets) are searched.  The directories
        returned by `resource_dirs()` are appended automatically.  The
        arrangement of files in resource directories must follow the standard
        expected by lcg.ResourceProvider.

    Returns:
      The exported HTML as UTF-8 encoded string.

    """
    import lcg

    class Exporter(lcg.StyledHtmlExporter, lcg.HtmlExporter):
        def _head(self, context):
            g = self._generator
            return super(Exporter, self)._head(context) + \
                [g.meta(http_equiv='Content-Type', content='text/html; charset=utf-8')]

    if styles is None:
        styles = default_stylesheets()
    node = parse_lcg_text(text, resource_path=resource_path, resources=styles)
    exporter = Exporter(inlinestyles=True)
    context = exporter.context(node, None)
    html = exporter.export(context)
    if sys.version_info[0] == 2:
        html = html.encode('utf-8')
    return html


def xml_to_html(text, style='pastie'):
    # type: (Union[str, bytes], str) -> str
    """Return given XML document converted to HTML with syntax highlighting.

    Arguments:
      text: The XML document as a string or 'bytes'.  'bytes' are decoded using
        the encoding declared in the document (UTF-8 when not declared).
      style (str): Name of the 'pygments' style used for syntax highlighting.
        Irrelevant when 'pygments' is not installed.

    Returns:
      A string containing a complete HTML document.  The syntax highlighting
      requires the 'pygments' library.  When it is not installed, the document
      is only returned as a preformatted text.

    """
    if isinstance(text, bytes):
        match = re.match(br'\s*<\?xml[^>]*\sencoding=["\']([^"\']+)["\']', text)
        text = text.decode(match.group(1).decode('ascii') if match else 'utf-8')
    try:
        import pygments
        import pygments.lexers
        import pygments.formatters
    except ImportError:
        from pytis.util import log, OPERATIONAL
        log(OPERATIONAL, "Pygments not installed: Displaying XML without highlighting.")
        return '<pre>' + xml.sax.saxutils.escape(text) + '</pre>'
    return pygments.highlight(text, pygments.lexers.get_lexer_by_name('xml', stripall=True),
                              pygments.formatters.HtmlFormatter(full=True, style=style))


def html_diff(text1, text2, name1, name2, wrapcolumn=80, context=True, numlines=3):
    """Return a human readable overview of differences between given two texts.

    Arguments:
      text1 (str): First text.
      text2 (str): Second text.
      name1 (str): Name of the first text.
      name2 (str): Name of the second text.
      wrapcolumn (int): Column to wrap longer lines in both texts, or None.
      context (bool): A context diff is returned if true, full diff otherwise.
      numlines (int): Number of lines before and after change to show in context
        diff.

    Returns:
      A string containing a complete HTML document.

    """
    import difflib
    diff = difflib.HtmlDiff(wrapcolumn=wrapcolumn)
    result = diff.make_file(text1.splitlines(), text2.splitlines(), name1, name2,
                            context=context, numlines=numlines)

    _ = translations('pytis-wx')
    for src, dst, context in (
        # Localize some strings and hack the style sheet.
        ('Colors', _("Colors"), '<th> %s </th>'),
        ('Legends', _("Legends"), '> %s </th>'),
        ('&nbsp;Added&nbsp;', _("Added"), '<td class="diff_add">%s</td>'),
        ('Changed', _("Changed"), '<td class="diff_chg">%s</td>'),
        ('Deleted', _("Deleted"), '<td class="diff_sub">%s</td>'),
        ('font-family:Courier', 'font-size:0.9em;cell-padding:2px',
         'table.diff {%s; border:medium;}'),
        ('background-color:#c0c0c0', 'display:none', '.diff_next {%s}'),
    ):
        result = result.replace(context % src, context % dst)
    return re.sub('<td> <table border="" summary="Links">(.|[\r\n])*</table></td>', '', result)


_current_language = None


def current_language():
    # type: () -> str
    """Return current language code as string.

    If current language is not set, set it to the current environment language.
    When the environment doesn't define any language, the language of the
    original (untranslated) texts is used.

    """
    if _current_language is None:
        set_current_language(environment_language(default='en'))
    return _current_language


def set_current_language(language):
    """Set current language to language.

    Arguments:
      language (str): Language code (without any variant).

    """
    global _current_language
    _current_language = language


def environment_language(default=None):
    """Return code of the language of the current locale environment.

    Just the basic code, without any variant, is returned.

    Arguments:
      default (str): Default language code, or None.

    """
    for env in ('LANGUAGE', 'LC_ALL', 'LC_MESSAGES', 'LANG'):
        locale = os.getenv(env)
        if locale:
            if locale != 'C':
                lang = locale.split('_')[0]
            else:
                lang = default
            break
    else:
        lang = default
    return lang


def translation_status():
    """Return the current status of translations in all available translation files.

    Returns a list of dictionaries, where each dictionary contains the following
    information:

    - filename: translation file name as a string (such as 'pytis-wx.en.po') -
    percent_translated: percent of translated entries as integer -
    count_untranslated: number of untranslated entries as integer - count_fuzzy:
    number of fuzzy entries as integer

    The list contains an entry for every PO file found within the current
    translation path (see `translation_path`).  Note, that the actual
    translations visible within the application may not exactly correspond to
    returned information, because they are retrieved from MO files (compiled PO
    files) but the returned information is read from the PO files directly.

    """
    import glob
    import os
    import polib
    info = []
    for directory in translation_path():
        for path in glob.glob(os.path.join(directory, '*.*.po')):
            po = polib.pofile(path)
            info.append(dict(filename=os.path.split(path)[1],
                             percent_translated=po.percent_translated(),
                             count_untranslated=len(po.untranslated_entries()),
                             count_fuzzy=len(po.fuzzy_entries()),
                             ))
    return info


_translation_path = None

def translation_path():
    # type: () -> List[str]
    """Return the current translation path as a list of strings.

    The list consists of the names of directories containing translations.  The
    list is based on the environment variable PYTIS_TRANSLATION_PATH (which
    contains the directory names separated by colons).  Pytis and LCG
    translation directories are added automatically.

    """
    # Note: We can't make this a configuration option, because we need the value
    # sooner than the configuration options are initialized as translations() are
    # typically called at the top of each source file.
    global _translation_path
    if _translation_path is None:
        _translation_path = []
        env_var = os.getenv('PYTIS_TRANSLATION_PATH')
        if env_var:
            _translation_path.extend(d for d in env_var.split(':'))
        for modname in ('pytis', 'lcg'):
            try:
                module = __import__(modname)
            except ImportError as e:
                print(e, file=sys.stderr)
            else:
                directory = os.path.dirname(module.__file__)
                _translation_path.append(os.path.join(directory, 'assets', 'translations'))
    return _translation_path


def translations(domain, origin='en'):
    """Create 'lcg.TranslatedTextFactory' for the current locale.

    Used to define the '_' symbol in modules which define translatable user
    interface strings.

    The class 'lcg.TranslatedTextFactory' produces instances of strings, which
    are translated to the current locale, but may be also translated later into
    any of the other supported locales when used properly.  This is necessary
    for those parts of pytis, which define translatable strings which may be
    used both in web and desktop applications (desktop applications expect
    strings translated to the current locale, web applications need to translate
    the strings later when a particular client is served).

    """
    try:
        import lcg
    except ImportError:
        import gettext

        class Translator(object):
            """Implement 'lcg.TranslatedTextFactory' interface using pure gettext."""

            def __init__(self, domain, path):
                self._gettext = gettext.translation(domain, path[0], fallback=True)
                if sys.version_info[0] == 2:
                    self._gettext.gettext = self._gettext.ugettext
                    self._gettext.ngettext = self._gettext.ungettext

            def _interpolate(self, text, *args, **kwargs):
                values = args or kwargs
                if values:
                    text %= values
                return text

            def __call__(self, text, *args, **kwargs):
                return self._interpolate(self._gettext.gettext(text), *args, **kwargs)

            def ngettext(self, singular, plural, *args, **kwargs):
                if args:
                    n = args[0]
                else:
                    n = kwargs['n']
                return self._interpolate(self._gettext.ngettext(singular, plural, n),
                                         *args, **kwargs)

            def pgettext(self, context, text, *args, **kwargs):
                return self.__call__(context + '\x04' + text, *args, **kwargs).split('\x04', 1)[-1]

        return Translator(domain, translation_path())
    else:
        path = translation_path()
        lang = environment_language(default=origin)
        return lcg.TranslatedTextFactory(domain, origin=origin, lang=lang, translation_path=path)


def translate(text):
    # type: (str) -> str
    """Return translation object for given text.

    This function is suitable for use as _ to mark translatable texts.  It is
    now used in applications to quickly define the _ function explicitly after
    it was removed from builtins in Pytis.  To really translate the texts, use
    the `translations` function defined above and set up creation of message
    catalogs.

    The function just returns text.

    Arguments:
      text (str): Text to translate.

    """
    return text


def on_windows():
    """Return True iff we are currently running on Windows."""
    return platform.system() == 'Windows'


def run_as_script(function):
    """Run given function as a script in Pytis application context.

    Process command line options, initialize configuration, connect to the
    database and run given function with positional arguments matching the
    command line options which remain after processing all known pytis options.

    Returns the value returned by the function.

    The first line of function's docstring is used in the usage information page
    when --help is passed or if invalid command line options are found.

    """
    def usage(msg=None):
        descr = function.__doc__.splitlines()[0]
        sys.stderr.write("%s\nUsage: %s [options] %s\n%s\n" % (
            descr,
            os.path.split(sys.argv[0])[-1],
            ' '.join(argument_names(function)),
            "Options are Pytis command line options, such as --config or --dbhost and --dbname."
        ))
        if msg:
            sys.stderr.write(msg)
            sys.stderr.write('\n')
        sys.exit(1)

    import pytis
    import pytis.data
    if '--help' in sys.argv:
        usage()
    try:
        pytis.config.add_command_line_options(sys.argv)
    except getopt.GetoptError as e:
        usage(e.msg)
    args = sys.argv[1:]
    if len(args) != len(argument_names(function)):
        usage()

    # Disable pytis logging and notification thread (may cause troubles when creating data objects).
    pytis.config.dblisten = False
    # Disable pytis logging of data operations etc.
    pytis.config.log_exclude = [pytis.util.ACTION, pytis.util.EVENT,
                                pytis.util.DEBUG, pytis.util.OPERATIONAL]
    while True:
        try:
            return function(*args)
        except pytis.data.DBLoginException as e:
            if pytis.config.dbconnection.password() is None:
                import getpass
                login = pytis.config.dbuser
                password = getpass.getpass("Enter database password for %s: " % login)
                if sys.version_info[0] == 2:  # getpass returns bytes in Python 2
                    password = password.decode(sys.stdin.encoding or 'utf-8')
                pytis.config.dbconnection.update_login_data(user=login, password=password)
            else:
                sys.stderr.write(e.message())
                sys.exit(1)
