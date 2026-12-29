Testing rules
=============

The rules apply to Pytis and the projects using it (LCG, Wiking and the
applications built on top of them).  Each behavior is tested at the lowest
level where it is implemented, so that the test runs fast, doesn't depend on
the particular application data and catches the regression for all
applications at once.  An application only tests its own specifications,
configuration and the integration of the parts below.

**Where to test**

- The data layer -- `pytis/data/test.py`, partly against a PostgreSQL
  database.  `MemData` provides the same interface without a database, so it
  may serve as the data of the tested forms.
- Presentation (specifications, `PresentedRow`) --
  `pytis/presentation/test.py`.
- Wx forms -- `pytis/form/test.py`.
- Web forms (`pytis.web`) are tested within the testing of the web stack
  described in the
  [testing rules of Wiking](https://github.com/cerha/wiking/blob/master/doc/standards/testing.md).

**When to add tests**

- Each fix adds a test which fails without it, at the level of the fix (a
  fix in Pytis is tested in Pytis, not in the application which revealed the
  bug).  When the bug was reported against an application, its test may
  additionally check the integration there, but not the logic of the lower
  level.
- Each new feature adds tests of its behavior at its level.

**Changing the configuration**

- Tests change the options of `pytis.config` through the fixture `config`
  ([`conftest.py`](../../conftest.py)), which restores them after the test:
  `config.help_dir = str(tmp_path)`.  Don't use `monkeypatch` for them, it
  fails when restoring them with recent versions of pytest (CI uses the
  latest one).
