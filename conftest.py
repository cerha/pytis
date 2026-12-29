# -*- coding: utf-8 -*-
import sys

import pytest

# TODO NOPY2: Remove the exclusion together with Python 2 support.
# pytis.rest and pytis.web require Python 3 (only the wx application and the
# code it shares with the web, such as pytis.data, pytis.presentation and
# pytis.util, remain Python 2 compatible).  Exclude them from collection
# entirely when running under Python 2 so that pytest does not choke on syntax
# errors before any test starts.  The same modules are excluded from the
# Python 2 syntax check in .github/workflows/tests.yml.
# pytis.help.markdown requires LCG with Markdown export, not available for
# Python 2.
if sys.version_info[0] < 3:
    collect_ignore_glob = ['pytis/rest/*', 'pytis/web/*', 'pytis/extensions/dump.py',
                           'pytis/help/markdown.py']


@pytest.fixture
def config():
    """The configuration (`pytis.config`) with options restored after the test.

    The options can't be changed by 'monkeypatch', as recent versions of pytest
    delete the attributes not present in the '__dict__' of the object instead
    of restoring their values.  All options are restored, including those
    changed by the tested code.

    """
    import pytis
    values = [(option, option.value()) for option in pytis.config.options()]
    yield pytis.config
    for option, value in values:
        if option.value() is not value:
            option.set_value(value)


def pytest_addoption(parser):
    parser.addoption(
        '--interactive', action='store_true', default=False,
        help='Run interactive tests that open GUI dialogs and require user interaction.',
    )
    parser.addoption(
        '--legacy-service', action='store_true', default=False,
        help='Skip tests that require pytis2go rpc-json branch features.',
    )


def pytest_configure(config):
    config.addinivalue_line(
        'markers',
        'interactive: test opens GUI dialogs; skipped by default, run with --interactive',
    )
    config.addinivalue_line(
        'markers',
        'new_service: requires pytis2go rpc-json branch; skipped with --legacy-service',
    )


def pytest_collection_modifyitems(config, items):
    if config.getoption('--legacy-service'):
        legacy_skip = pytest.mark.skip(reason='requires pytis2go rpc-json; use without --legacy-service')
        for item in items:
            if item.get_closest_marker('new_service'):
                item.add_marker(legacy_skip, append=False)
    if not config.getoption('--interactive'):
        default_skip = pytest.mark.skip(reason='interactive test; use --interactive to run')
        for item in items:
            if item.get_closest_marker('interactive'):
                # If a parent class already carries a skipif that would fire,
                # use its reason so all items in the class show the same message.
                # Without this, the method-level skip mark would win because
                # iter_markers yields own markers before parent markers.
                reason = next(
                    (m.kwargs.get('reason', 'skipif')
                     for m in item.iter_markers('skipif') if m.args[0]),
                    None,
                )
                item.add_marker(
                    pytest.mark.skip(reason=reason) if reason else default_skip,
                    append=False,
                )
