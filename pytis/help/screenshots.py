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

"""Screenshots of the user interface for the help.

The help texts refer to the screenshots by their file names (such as
`[filter-dialog.png]` in LCG structured text).  The screenshots are not
created by hand, but by recipes describing how to bring the application to
the state to be captured.  Running the application with the option
`--screenshots` (`python -m pytis.run --config=config.py --screenshots=all`)
performs the recipes, saves the screenshots and exits, so that all of them
can be regenerated when the user interface changes.

The screenshots are taken on Linux (GTK 3) in a virtual X server (Xvfb),
so that they don't depend on the desktop environment of the person taking
them.  The windows have no title bar there (there is no window manager).

The recipes are functions decorated by `screenshot` in the file
`screenshots.py` in the application help directory (see
`pytis.help.help.application_help_dir()`).  The images are saved to its
subdirectory `img`.  The recipes of the Pytis user guide (`help/pytis`) use
the Pytis Demo application run with `--help-dir=help/pytis`.  Each function
receives a `Camera` instance, opens the forms and dialogs through the
application API (`pytis.api.app`) and the camera and finally calls
`Camera.capture()` or `Camera.dialog()`:

```python
from pytis.api import app
from pytis.help.screenshots import screenshot

@screenshot('countries.png')
def countries(camera):
    app.run_form('cb.Countries')
    camera.capture(camera.form())
```

"""

from __future__ import print_function
from __future__ import unicode_literals

import os
import runpy
import sys
import time
import traceback

import wx

import pytis
import pytis.form
from pytis.api import app
from pytis.util import log, OPERATIONAL

from .help import application_help_dir

_RECIPES = []

WIDTH = 920
"""Width of the help text in the help browser of the default size in pixels.

The images up to this width are displayed in their full size.  Wider images
are shrunk to the width of the text, so the recipes should make the captured
windows narrower where possible.

"""


class Recipe(object):
    """Screenshot recipe: the name of the image and the function creating it."""

    def __init__(self, name, function, size):
        self.name = name
        self.function = function
        self.size = size
        self.descr = (function.__doc__ or '').strip()


def screenshot(name, size=(WIDTH, 600)):
    """Return a decorator registering the decorated function as a screenshot recipe.

    Arguments:
      name (str): File name of the resulting image (such as
        'filter-dialog.png').  The help texts refer to the image by this name.
      size (tuple): Size of the main application window (width, height) in
        pixels set before the recipe is performed.  The width should not
        exceed `WIDTH`.

    The decorated function is called with a `Camera` instance as the only
    argument.  It must capture exactly one image by `Camera.capture()` or
    `Camera.dialog()`.  Its docstring describes the screenshot.

    """
    def decorator(function):
        _RECIPES.append(Recipe(name, function, size))
        return function
    return decorator


def load_recipes(filename):
    """Return the list of `Recipe` instances defined in given Python file."""
    del _RECIPES[:]
    runpy.run_path(filename)
    recipes = list(_RECIPES)
    del _RECIPES[:]
    return recipes


class Camera(object):
    """Means of the recipes to wait for the user interface and capture it."""

    def __init__(self, directory):
        self._directory = directory
        self._recipe = None
        self._captured = None

    def _main_window(self):
        return wx.GetApp().GetTopWindow()

    def _modal_window(self):
        windows = [w for w in wx.GetTopLevelWindows()
                   if isinstance(w, wx.Dialog) and w.IsShown() and w.IsModal()]
        return windows[-1] if windows else None

    def wait(self, seconds=0.5):
        """Process the pending user interface events for given number of seconds.

        Forms load their data and draw themselves asynchronously, so the
        recipes wait after each operation before the user interface is
        captured.

        """
        end = time.time() + seconds
        while time.time() < end:
            wx.GetApp().Yield(True)
            time.sleep(0.02)

    def window(self):
        """Return the main application window (`wx.Window`)."""
        return self._main_window()

    def form(self, inner=False):
        """Return the current form as `wx.Window` (the form within the dual form if `inner`)."""
        return pytis.form.app.current_form(inner=inner)

    def command(self, command, wait=0.5):
        """Invoke given `pytis.presentation.Command` and wait for the user interface."""
        command.invoke()
        self.wait(wait)

    def capture(self, window=None, margin=0, region=None):
        """Capture the image of given window and save it as the recipe's image.

        Arguments:
          window (wx.Window): The window to capture, the main application
            window by default.  Top level windows are captured including the
            menu bar, the tool bar and the status bar (there is no frame
            drawn by the window manager in a virtual X server).
          margin (int): Extra space around the window.
          region (tuple): Rectangle (x, y, width, height) relative to the
            upper left corner of `window` to capture instead of the whole
            window.

        """
        assert self._captured is None, "The recipe captured more than one image."
        if window is None:
            window = self._main_window()
        x, y = window.GetScreenPosition()
        width, height = window.GetSize()
        if region:
            x, y, width, height = x + region[0], y + region[1], region[2], region[3]
        x, y, width, height = x - margin, y - margin, width + 2 * margin, height + 2 * margin
        # wx.ScreenDC returns the screen as it was at its first use under
        # GTK 3, so the screen is read through GDK directly.
        import gi
        gi.require_version('Gdk', '3.0')
        from gi.repository import Gdk
        pixbuf = Gdk.pixbuf_get_from_window(Gdk.get_default_root_window(), x, y, width, height)
        filename = os.path.join(self._directory, self._recipe.name)
        pixbuf.savev(filename, 'png', [], [])
        if width > WIDTH:
            log(OPERATIONAL, "Screenshot wider than the help text ({} > {} pixels):".format(
                width, WIDTH), self._recipe.name)
        self._captured = filename

    def dialog(self, open, window=None, setup=None, timeout=10):
        """Capture a modal dialog or form opened by given function and close it.

        Arguments:
          open (callable): Function opening the modal window.  It doesn't
            return until the window is closed.
          window (callable): Function returning the window to capture when
            called with the modal `wx.Dialog`.  The whole dialog is captured
            if None.
          setup (callable): Function called with the modal `wx.Dialog` before
            it is captured (to fill in its controls etc.).
          timeout (int): Maximal number of seconds to wait for the modal
            window to appear.

        """
        deadline = time.time() + timeout

        def grab():
            dialog = self._modal_window()
            if dialog is None:
                if time.time() < deadline:
                    wx.CallLater(100, grab)
                else:
                    log(OPERATIONAL, "Modal window not found:", self._recipe.name)
                return
            try:
                self.wait()
                if setup:
                    setup(dialog)
                    self.wait()
                self.capture(window(dialog) if window else dialog)
            finally:
                dialog.Close(force=True)
                self.wait(0.2)
                if dialog and dialog.IsModal():
                    dialog.EndModal(wx.ID_CANCEL)
        wx.CallLater(100, grab)
        open()
        self.wait()

    def _close_all(self):
        dialog = self._modal_window()
        while dialog:
            dialog.EndModal(wx.ID_CANCEL)
            self.wait(0.2)
            dialog = self._modal_window()
        for form in reversed(app.forms):
            form.close(force=True)
        self.wait(0.2)

    def run(self, recipe):
        """Perform given recipe and return the file name of the saved image or None."""
        self._recipe = recipe
        self._captured = None
        self._close_all()
        self._main_window().SetSize(recipe.size)
        self.wait()
        try:
            recipe.function(self)
        finally:
            self._close_all()
        return self._captured


class Application(pytis.form.Application):
    """Application performing given screenshot recipes and exiting when done."""

    def __init__(self, recipes, directory):
        self._screenshot_recipes = recipes
        self._screenshot_directory = directory
        self.failed_screenshots = []
        super(Application, self).__init__()

    def OnInit(self):
        if not super(Application, self).OnInit():
            return False
        wx.CallLater(1000, self._take_screenshots)
        return True

    def _take_screenshots(self):
        camera = Camera(self._screenshot_directory)
        for recipe in self._screenshot_recipes:
            try:
                filename = camera.run(recipe)
            except Exception:
                traceback.print_exc()
                filename = None
            if filename:
                print("Saved:", filename)
            else:
                print("Failed:", recipe.name)
                self.failed_screenshots.append(recipe)
        camera.wait(0.2)
        app.exit(force=True)


def take(names):
    """Take the screenshots of the application and return the exit code.

    Arguments:
      names (str): 'all' or comma separated file names of the screenshots to
        take.

    The recipes are read from the file 'screenshots.py' in the application help
    directory and the images are saved to the directory 'img' next to it.  The
    saved file names and the failed recipes are printed to the standard output.

    """
    directory = application_help_dir()
    recipes = load_recipes(os.path.join(directory, 'screenshots.py'))
    if names != 'all':
        names = [n.strip() for n in names.split(',')]
        unknown = [n for n in names if n not in [r.name for r in recipes]]
        if unknown:
            sys.stderr.write("Unknown screenshots: %s\n" % ', '.join(unknown))
            return 1
        recipes = [r for r in recipes if r.name in names]
    directory = os.path.join(directory, 'img')
    if not os.path.isdir(directory):
        os.makedirs(directory)
    # The forms are closed before each recipe, so there is no point in
    # restoring the forms saved on last exit.
    pytis.config.startup_forms = None
    pytis.config.autostart_saved_forms = True
    application = Application(recipes, directory)
    application.run()
    return 1 if application.failed_screenshots else 0
