# Pytis project rules

## Code

- Pytis is a framework shared by several applications.  Changes are kept
  minimal and backwards compatible.  Before changing existing behavior, look
  up why it is as it is (`git blame`, `git log -S`), since a seemingly
  logical change may break applications in ways noticed only much later.
- The application API (`pytis.api`) is checked against its recorded
  signature by `make check-api`.  Changes breaking applications are avoided
  or explicitly announced in the changelog.
- Changes in `pytis.data.gensqlalchemy` are verified by generating the SQL
  of a whole application (such as ecomps) by the old and the new version
  under the same SQLAlchemy version and comparing the output.
- The code runs on Python 2.7 and Python 3 (CI tests both), except for
  `pytis.rest`, which is Python 3 only.  Types are annotated by PEP 484 type
  comments, `typing` is imported conditionally, no f-strings.
- Specification classes (`pytis.presentation`) stay declarative.  They hold
  the specified data and their accessors.  The logic interpreting them
  belongs to the code using the specification (`pytis.form`, `pytis.web`),
  reusable parts to `pytis.util`.
- Private attributes of other objects (`other._foo`) are never accessed.
  Needed objects are passed explicitly as arguments.
- A form command (`@Command.define`) and its `_can_<name>` method stay
  adjacent, `_can_<name>` immediately after the command.  Helpers go before
  the command.
- Executable scripts and module entry points (`python -m ...`) define their
  command line by `pytis.util.CLI`, not by bare `argparse` or `sys.argv`.

## Documentation

- Each commit with a user visible change records it in `changelog.md` within
  the same commit, following [doc/standards/changelog.md](doc/standards/changelog.md).
- Docstrings follow [doc/standards/docstrings.md](doc/standards/docstrings.md).
- `TODO.org` is dead and not maintained.  Open tasks are noted in the
  documentation of the area they concern, not in `TODO.org`.
- User help texts (specification docstrings, `descr` of fields, actions
  etc.) follow [doc/standards/help.md](doc/standards/help.md).
- A change of the look of the user interface (forms, dialogs, toolbars,
  icons, the help browser) is checked against the screenshots of the user
  guide (`help/img`, recipes in `help/screenshots.py`).  The screenshots
  showing the change are regenerated in the same commit (see Screenshots in
  [doc/standards/help.md](doc/standards/help.md)).

## Tests

- Tests are added at the level where the behavior is implemented, following
  [doc/standards/testing.md](doc/standards/testing.md) (web forms by the
  rules of Wiking in `../wiking/doc/standards/testing.md`).  Each fix adds a
  test failing without it.
- New tests use plain `assert` statements, not the `unittest` assertion
  methods (existing tests are not rewritten just for that).
- `make test` runs the whole suite.  Database tests need a local PostgreSQL
  database `test` (`PYTIS_TEST_SKIP_PLPYTHON=1` skips the tests needing
  PL/Python).

## Commits

- Commit messages are in English, imperative.  The first line should fit in 50
  characters if possible.
- No `Co-Authored-By:` in commit messages.
- The translations (`make extract` in `translations/` and the new texts in
  the `.po` files) are committed separately as "Update translations".
  While the commits are not pushed, there is only one such commit, kept as
  the last one: further updates are added to it and it is moved to the end
  after new commits, not repeated for each step of the work.
