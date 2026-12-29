# Changelog

All notable user visible changes to Pytis.  The entries are brief, see the
documentation of the linked code for details.  The rules for maintaining this
file are described in [doc/standards/changelog.md](doc/standards/changelog.md).

## Unreleased

### Wx application
- New icons of the toolbar, the menus, the status bar and the form fields,
  redrawn in a uniform style based on the Tango and GNOME icons.
- The toolbar icons are 22x22 pixels and the icons of the toolbar, the
  menus and the status bar use their double resolution variants on HiDPI
  displays (new argument `target` of [`get_icon()`](pytis/form/screen.py)).
  Help, Exit, Print, Export, Import and the status bar messages use the
  icons of Pytis instead of the system theme.
- The default `filter_color` (the column header of filtered forms) is a
  lighter green matching the filter icon
  ([`configuration.py`](pytis/util/configuration.py)).
- Fixed file selection and other client dialogs failing with "result
  expired" after 30 seconds with Pytis2Go clients connected through RPyC.
- Fixed the missing icon of menu items with `Command(app.exit)`.
- Fixed the buttons "Back" and "Forward" of the help browser, which skipped
  the help pages ([`Browser`](pytis/form/screen.py)).
- Fixed a traceback when a key was pressed during processing another event
  under Python 3.
- Fixed the untranslated labels of the user interface settings dialog
  (wrong translation domain in [`configui.py`](pytis/defs/configui.py)).  The
  dialog no longer offers the row highlight color for the removed inline
  editing.
- Fixed the toolbar of structured text fields missing the list,
  preformatted text and line break buttons in fields with attachment
  storage and the hypertext link button in fields without it
  ([`inputfield.py`](pytis/form/inputfield.py)).
- The application no longer prints "pdfviewer using PyMuPDF (GPL)" on
  startup.
- F1 in dialogs opens the page of the user guide describing the dialog
  (sorting, searching, filtering) or the whole guide
  ([`dialog.py`](pytis/form/dialog.py)).
- **Incompatible:** The argument `topic` of `Application.help()` (the path
  of a help page) is replaced by `uri`, the whole URI of the help page
  with the scheme `help:` (such as `Command(Application.help,
  uri='help:pytis')`), see [`application.py`](pytis/form/application.py).
- The height of the formatted content in message dialogs (the argument
  `content` of `app.message()`, `app.question()` etc.) is adjusted to the
  length of its text.  It was always 30 lines
  ([`GenericDialog`](pytis/form/dialog.py)).
- Links to help pages in the content of message dialogs open the help
  browser.  The help page was displayed within the dialog instead.
- Fixed the help browser opened from a modal form or dialog, which could not
  be scrolled, clicked or closed until the form or dialog was closed (GTK).
- Translated the toolbar of the PDF file viewer.
- The help browser opens by default in the size showing the whole
  navigation menu and the screenshots of the help in their full size.
- The help browser toolbar no longer takes double space (the toolbar of the
  help window was placed by the window and once more by its layout).
- The toolbar of the help browser and web forms has 22x22 icons like the
  other toolbars, the icons Back, Forward, Reload and Stop are redrawn.
- **Incompatible:** The brief description of the current form is no longer
  offered by the toolbar and the menu "Help", as the help of the form
  displays it too.  The command `InnerForm.describe`, `UICommands.DESCRIBE`
  and its icon are removed ([`form.py`](pytis/form/form.py)).
- The help browser can search for text in the displayed page (Ctrl-F, F3,
  Shift-F3 and a new toolbar button).  The case and diacritics are ignored
  and collapsed parts of the page are searched too.  Other browsers may
  allow it by the new argument `searchable` of
  [`Browser`](pytis/form/screen.py).
- The help browser can search in the whole help (Ctrl-Shift-F or a new
  toolbar field): the views, their fields, profiles, actions and side
  forms, the topics and the user guide.  The exact matches are followed by
  other forms of the searched words and words derived from them (the words
  with the same beginning).  The search is only offered when there is
  an index created by the new command `index` of `python -m pytis.help`,
  which must be run on each deployment of the application or Pytis
  ([`search.py`](pytis/help/search.py)).  The command fails when some
  specifications can not be loaded (they are missing in the index), unless
  they are allowed by `--allow-missing`.
- The address of a help page (such as `help:topic/NAME`) can be entered or
  pasted into the location field of the help browser and opened by Enter.
  Ctrl-L moves the focus to the field and selects the displayed address, so
  that it can be copied.  Only the scheme `help:` is accepted.  Other
  browsers may allow it by the new argument `editable_location` of
  [`Browser`](pytis/form/screen.py).
- The headings of the pages and their chapters in the help browser and in
  the help exported by `python -m pytis.help html` have a button copying
  the address of the page or chapter, displayed on mouse hover (LCG).
- The addresses of the chapters are derived from their titles, such as
  `help:topic/NAME#sec-getting-started`, so they don't change when other
  chapters are added.  The former numbered ones (`#sec4.1`) work too (LCG).
- The help pages of the application menu have stable addresses, the same for
  all users: `help:spec/NAME` for the items opening a view and the path of
  the untranslated titles, such as `help:menu/demo/dialogs`, for other items
  and submenus.  They were numbered (`help:application/19`) by the menu of
  the current user.  The files exported by `python -m pytis.help html` are
  named accordingly ([`help.py`](pytis/help/help.py)).
- Fixed a traceback in the help browser when displaying the address of a
  view with an invalid name ([`help.py`](pytis/help/help.py)).
- The help exported by `python -m pytis.help html` contains a field for
  searching in the whole export.  It works by the same rules as in the
  help browser, also in files opened from a local disk, and needs no index
  created separately ([`static.py`](pytis/help/static.py)).
- The location field in the toolbar of the help browser and web forms
  stretches to the width of the window.  `Browser.toolbar()` returns a
  `wx.Panel` instead of `wx.ToolBar`, also for a `wx.Frame`, so it must be
  always added to a sizer ([`Browser`](pytis/form/screen.py)).
- The help displays the admonitions `note`, `tip`, `warning`, `caution`
  and `example` of LCG structured text in colored frames with an icon (the
  styles come from LCG, see `lcg.Exporter.ADMONITIONS`).
- Translatable texts of the content exported by LCG into the built-in
  browser (such as the labels of widgets or admonitions) are translated,
  they remained in English.
- Pytis Demo: the side form "Other invoices of the customer" of invoices
  demonstrates a binding by a condition with a prefill instead of the
  artificial side form of countries of the same continent.  Invoices
  demonstrate a record check (the due date must not precede the date of
  issue).
- Fixed Pytis Demo failing to start with Pytis installed from a package
  ([`demo.py`](pytis/dbdefs/demo.py)).
- New option `--screenshots=all` of `pytis.run` takes the screenshots of
  the help by performing the recipes from `screenshots.py` in the application
  help directory and exits ([`screenshots.py`](pytis/help/screenshots.py)).
  It is meant for a virtual X server (Xvfb) on Linux.
- New command line interface `python -m pytis.help` generating the help
  without the user interface ([`__main__.py`](pytis/help/__main__.py)).  The
  command `markdown` exports the whole help (the application menu, the pages
  of all views reachable from it and the Pytis user guide) to a directory of
  Markdown files including the images, the command `html` replaces the
  removed script `tools/help-generator.py`.
- The command `html` of `python -m pytis.help` exports the whole help into
  a directory of static HTML files looking the same as in the help browser
  (the menu, the pages of the views and the Pytis user guide), so it can
  be browsed by an ordinary web browser without running the application
  ([`static.py`](pytis/help/static.py)).  It printed a single help page.
  With `--all` it exports the same pages as the Markdown export,
  regardless of the menu and the access rights of the user running it
  ([`CompleteHelpGenerator`](pytis/help/help.py)).  The complete exports
  (`markdown` and `html --all`) report the views whose data object is
  not available, as their help lacks the information given by the data
  types, and exit with a nonzero status.
- The commands `dump` and `diff` of `python -m pytis.help` help to review
  the changes of the help texts: `dump` saves the texts of the help of the
  views, fields, actions etc. and of the topics to a JSON file without
  database access, `diff` writes an HTML table of the texts changed
  between two dumps (such as of two commits of the application) with the
  changes marked by color ([`review.py`](pytis/help/review.py)).
- The descriptions of fields, actions, profiles and side forms from the DMP
  database are only used by the help when they were edited by hand.  The
  others are copies made by `tools/help-updater.py`, which hid the later
  changes of the specifications.
- The help page of a view describes its query fields (`QueryFields`) in the
  chapter "Query fields", including the way of applying their values and a
  link to the general description in the Pytis user guide.  The help texts
  may refer to them by `` `query_fields.field_id` `` and they are included in
  the searching in the help and in the outputs of the commands `coverage`
  and `dump` of `python -m pytis.help`.
- The help of a menu item running a procedure displays the help of the item
  (`MenuItem(help=...)`), otherwise the help of the procedure (its
  docstring or `help()`), instead of the internal form of the command.
- The new command `coverage` of `python -m pytis.help` reports the views,
  fields, profiles, actions and side forms without a description.
- **Incompatible:** The configuration option `help_dir` is the directory of
  the application help (`help/` next to the configuration file by default)
  instead of the Pytis user guide, which is always read from the Pytis
  package.  Settings pointing to Pytis must be removed, otherwise the topics
  of the application help are not found.  The environment variables
  `PYTIS_HELP_DIR` and `PYTISHELPDIR` are no longer supported
  ([`configuration.py`](pytis/util/configuration.py)).
- The topics of Pytis Demo moved to [`help/demo`](help/demo), its `config.py`
  must set `help_dir` to find them.  They are a part of the Pytis package
  (in `assets/help/demo`) together with the index for searching in the help.
- The roles in the access rights in the help are sorted.  Their order was
  random, so the exports differed each time and the fields with the same
  rights as the view might be listed as restricted
  ([`help.py`](pytis/help/help.py)).
- The topics of the application help may be divided into subtopics in
  subdirectories.  The Pytis user guide is read the same way
  ([`HelpTopics`](pytis/help/help.py)).
- Rewritten Pytis user guide ([`help/pytis`](help/pytis)) covering all general
  functions of the user interface, with corrected keyboard shortcuts and
  without the removed inline editing and print preview.  The screenshots are
  taken in Pytis Demo ([`screenshots.py`](help/pytis/screenshots.py)).
- References to views, fields, actions, profiles and side forms in the help
  texts written in backticks (`` `Module.Name` ``, `` `field_id` ``,
  `` `actions.action_id` `` etc., the identifiers may contain hyphens) are
  replaced by the current titles linking to their help
  ([`references.py`](pytis/presentation/references.py)).  The help texts of
  fields, actions, profiles and side forms are now parsed as LCG structured
  text like the specification help.  The help pages have anchors of fields,
  actions, profiles and side forms and the new command `references` of
  `python -m pytis.help` lists the references with custom texts and reports
  the invalid ones.  The tooltips of fields, columns, actions and action
  buttons display the references as plain text titles in quotation marks
  (in the wx application and in web forms).
- The complete description of a field is displayed in a dialog
  ([`FieldHelp`](pytis/form/dialog.py)) by clicking the help icon of the
  field, by `Shift-F1` in the field and by the new item "Field description"
  of the field context menu.  `Shift-F1` and the new item "Column
  description" of the column heading context menu display the description
  of a table column.  The dialog displays the description formatted as in
  the help (quickly, without building the whole help page) with references
  as links to the help and the button "Show in help browser".  The help icon
  context menu offers both.  The tooltips of fields, column headings and
  action buttons display the description formatted as plain text (with
  paragraphs, lists and semantic blocks) shortened to 20 lines, with a hint
  how to display the complete description when shortened or containing
  links.
- The help page of a form opened from the form (`Ctrl-F1`), from the field
  help or by a link is displayed within the application menu item opening
  the form (if there is one), so the item is highlighted in the help menu.
  The menu items defined by `app.run_form()` and `app.new_record()` commands
  (Pytis API) display the help of the form too, they only displayed the
  command.
- The help browser menu scrolls separately from the page content and is
  scrolled to the item of the current page when the page is opened.
- The width of the help text is limited for readability, the images are
  not limited by it and get larger with the help window (up to their
  natural size).
- The keyboard commands (such as `F1`) work in the main window without
  forms regardless of the focus, they only worked until the focus moved
  (such as by a click into the empty window).
- The help exported by `python -m pytis.help` (and the check of its
  references) covers the menu returned by the new specification method
  `Application.help_menu()`, so applications with menus varying by user
  roles may document all the variants.  The new function
  [`merge_menus()`](pytis/presentation/spec.py) returns the union of menus.
- The field help (help pages, tooltips, the field help dialog) also
  describes the computers of the field: how the value is computed, when the
  field can be edited or is displayed, which codebook values are offered
  and what the check verifies.  The descriptions are taken from the new
  argument `descr` of [`Computer`](pytis/presentation/spec.py), which
  `computer()` takes from the docstring of the function by default.  The
  help also says automatically that a field is mandatory, can't be edited
  or takes its value from a codebook (`CbComputer`), names the fields the
  computers without a description depend on and lists the values of fixed
  enumerations (their labels).  The help of an encrypted field names its
  encryption area by the description from the codebook of areas, see
  [`Descriptions.field()`](pytis/presentation/descriptions.py).
- The help pages display these details of fields in a collapsed section
  under the field description (the tooltips only display the description),
  only the sentence about a mandatory field directly follows the
  description.  The related views of a field say how they relate to it:
  the codebook and the links, with the field of the linked view matching
  the field value and the description given by the new argument `descr` of
  [`Link`](pytis/presentation/spec.py).
- The help pages label the fields by the kind of their value (text,
  number, amount, date, yes/no, selection etc., see
  [`field_type_label()`](pytis/presentation/descriptions.py)), the Markdown
  export says it by a sentence.  The type is taken from the data object
  when the specification gives none, which also makes the label of
  mandatory fields reliable (it only considered `not_null` given in the
  specification).  New argument `quiet` of
  [`data_object()`](pytis/util/util.py) suppresses the database error
  dialog.
- The titles of side forms in the help pages are plain text followed by
  an icon linking to the help of the side form view.
- The help pages have a new look: the chapters (fields, actions etc.) are
  separated by lines, the labels of fields are followed by the labels of
  their properties (mandatory, read-only, codebook etc., see
  [`field_properties()`](pytis/presentation/descriptions.py)) instead of the
  sentences in the description and the navigation menu is a light panel
  along the left side of the window.  The labels are distinguished by
  icons and colors (the kinds of the value share one color) and explained
  by their tooltips and by the page "Field Labels" of the user guide
  ([`property_legend()`](pytis/presentation/descriptions.py)).  The
  page of a view starts by the topics describing it and the table of
  contents, followed by the description of the view (without a heading)
  with its own chapters and by the generated chapters at the same level.
  The items of the chapters (fields, actions etc.) are subsections,
  so the table of contents can be expanded to navigate to them directly
  (and so can screen readers by headings and the Markdown export has a
  heading for each item).
- The browser scrolls to the anchor of the current page also when the
  navigation comes from JavaScript (such as from a foldable table of
  contents), instead of reporting a missing page.
- The help of side forms describes which records the side form shows (from
  the binding column) and the help of the binding functions `condition`,
  `arguments`, `prefill` and `enabled`, see
  [`Descriptions.binding()`](pytis/presentation/descriptions.py).
- New topics of the application help: files of structured text
  `help/*.txt` next to the configuration file are the general chapters of
  the application help (typically agendas describing the processes
  spanning several views).  The help browser displays them directly under
  the application help followed by the application menu and the help page
  of a view links the topics describing it ("Related topics").  The references
  to the views determine the views described by a topic, `help/index.txt`
  is the introduction of the application help and determines the order of
  the topics.  The Markdown export includes the topics and the command
  `references` reports the views of the menu described by no topic
  ([`HelpTopics`](pytis/help/help.py)).  The option `--topic` of the
  commands `markdown` and `references` limits them to given topics, their
  views and the views directly related to them.
- The help of a profile describes its filter by `help()` of the condition
  or automatically when it is simple ("Filter:" in the details of the
  profile), see
  [`Descriptions.profile()`](pytis/presentation/descriptions.py).  The
  automatic descriptions of conditions (also in style rules and selection
  restrictions) list the operands of `AND` and `OR` with more than two
  operands or with nested `AND` and `OR` as a (nested) bulleted list.
- The style of a row or a field may be given by a sequence of style rules
  (`StyleRule`, created by `Style.when()`) with the condition as a
  function or an operator evaluated in Python (`Operator.evaluator()`)
  instead of a function: the specification attribute `row_styles` and the
  argument `style` of `Field`.  The help lists the rules of a view under
  "Row highlighting" and of a field under "Highlighting:" with the look of
  their styles and their descriptions (simple conditions are described
  automatically).  The look is described verbally and displayed by a
  sample in the help browser and the HTML export with the codes of the
  colors in its tooltip.  The Markdown export has the codes in the text.
  `Style` has a label and a description and `Application.styles()` lists
  the styles shared within the application, described by the help page
  "Highlighting" ([`StyleRule`](pytis/presentation/spec.py),
  [`Descriptions.styles()`](pytis/presentation/descriptions.py)).
- The help of a field describes the characters allowed by `filter`, the
  case conversion or the described function of `post_process`, the
  described functions of `constraints` of the data type, the maximal size
  and the allowed types and extensions of files, the default value,
  `nocopy` and the validity condition of its codebook (described by
  `help()` or automatically when simple) and the rows edited within the
  record (`nested_rows`), see
  [`Descriptions.field()`](pytis/presentation/descriptions.py).
- `help()` describes also conditions (`pytis.data.Operator`), such as the
  validity condition of a codebook field, and accepts the described object
  as the second argument, so a shared function may be described where it
  is used without modifying it
  ([`help()`](pytis/presentation/spec.py)).
- `help()` describes also values (`pytis.data.Value`) used in conditions.
  The automatic description of the condition contains the given text (such
  as "the current user") instead of the value known when the help was
  generated ([`help()`](pytis/presentation/spec.py)).
- The help of a field describes the constraints of its value given by its
  data type (the length of a text, the range and the decimal places of a
  number, a unique value) under "Constraints:", see
  [`Descriptions.field()`](pytis/presentation/descriptions.py).
- The help of a field taking its value from a codebook (`CbComputer`)
  describes it as "Source:" instead of "Computation:" and names the
  codebook view the value is taken from, see
  [`Descriptions.field()`](pytis/presentation/descriptions.py).
- The description of an action defaults to the help of its handler
  function (its docstring or the decorator `help()`) and the help of its
  function `enabled` says when the action is available, see
  [`Descriptions.action()`](pytis/presentation/descriptions.py).  The functions
  `enabled` of actions and the binding functions given as `Computer`
  instances are described by their description or the fields they depend
  on.
- The help pages list the record integrity checks of the view (`check`) by
  their descriptions, see
  [`Descriptions.record_checks()`](pytis/presentation/descriptions.py).

### Common
- Requires LCG 0.9.9 under Python 3.
- New decorator [`help()`](pytis/presentation/spec.py) defines the user
  help of a function (a computer, an action handler, a binding function)
  or a specification class instead of its docstring (where the text must be
  translatable or the docstring is reserved for developer documentation).
- The field arguments `computer`, `visible`, `runtime_filter` and
  `runtime_arguments` accept plain functions, which are wrapped by
  `computer()` automatically (like `editable`).
- The argument `editable` of [`Field`](pytis/presentation/spec.py) accepts
  True, False or a computer function (wrapped by `computer()`).  The new
  function [`once()`](pytis/presentation/spec.py) makes a field editable only
  in a new record.  The constants `Editable` remain for backwards
  compatibility as aliases of True, False and `once`.
- New argument `ignore_accents` of the operators `WM` and `NW` ignores the
  diacritical marks, so that 'capek' matches 'Čapek'
  ([`data.py`](pytis/data/data.py)).  PostgreSQL needs the extension
  `unaccent` in the database for that.
- New command line tool
  [`python -m pytis.specifications`](pytis/specifications.py) with the
  commands `check` (find errors in the specifications of an application) and
  `dump` (print their properties to compare them before and after a change).
  It replaces the scripts `checkapp`, `dump-specifications.py` and
  `dump-recursive-computers.py`.
- **Incompatible:** Removed `CheckReporter`, `AppChecker`, `DevelChecker` and
  `MenuChecker.batch_check()` from `pytis.extensions`.  Use
  `python -m pytis.specifications check` instead.
- **Incompatible:** `ViewSpec` no longer has the argument and the method
  `description`, use `help`.  The specification attribute `description` is
  deprecated, its text is prepended to the help as its first paragraph
  ([`Specification`](pytis/presentation/spec.py)).  Write the brief
  description of the view as the first paragraph of the help instead.

### Web
- The page selection of browse forms over 100 pages offers about 100 main
  page numbers instead of all the pages (both with and without JavaScript),
  so that very long forms (such as a log of a million records) load, as the
  export of thousands of page links took longer than a request may last.
  The main page numbers go from the current page to both sides: at least a
  few pages by one up to a multiple of ten, at least a few steps by tens up
  to a multiple of hundred, by hundreds up to a multiple of thousand and so
  on up to the first and the last page, with as many steps as fit, so that
  both the near and the distant pages are reachable.
- The text search field of browse forms has no browser suggestions of the
  former queries, so Enter submits the search at once (in Safari, the first
  Enter only chose a suggestion).

## 1.4.0 (2026-11-26)

### Wx application
- Fixed displaying a sequence of `lcg.Content` instances in the built-in
  browser (such as `WebContent` side forms), broken since 1.3.0.
- Fixed the field state tooltip saying that the field is mandatory also when
  an invalid (not empty) value was entered into an empty mandatory field.
- Fields with `nested_rows` are edited in edit forms as a grid of the nested
  rows with a menu of each row to insert, move and remove rows and a button
  to add a row at the end, saved in the same transaction as the main record.
  Fields of the main record, such as totals, may be placed in a row below the
  grid (`footer` argument of [`NestedRows`](pytis/presentation/spec.py)).
- Fixed starting wx applications on macOS, where pygobject is not installed.
- Fixed form colors in the dark mode of the system when the `darkdetect`
  package was not installed.  It is now a dependency of the `wx` extra.
- When the `cleanup` function of a specification fails with an exception
  after saving a record in an edit form, the saving is rolled back and the
  form stays in the state before saving, so that it may be saved again.
  Previously the form stayed inconsistent, with the record saved in the
  uncommitted transaction and nested rows lost.
- Fixed the Tab key not moving the focus out of a non-editable field in edit
  forms.
- Fixed moving the focus by the Tab key to fields on another tab of an edit
  form with tabs (notebook), which remained hidden.  The tab is switched now.

### Common
- Values of array and range types may be indexed and iterated directly, such
  as `row['period'][0]` instead of `row['period'].value()[0]`
  ([`Subscriptable`](pytis/data/types_.py)).
- New field specification argument `nested_rows` making the field value a
  sequence of rows of another view edited within the record, such as invoice
  items within an invoice ([`NestedRows`](pytis/presentation/spec.py),
  [`PresentedRow.nested()`](pytis/presentation/field.py)).
- Nested rows may be automatically numbered by their position, so that their
  computed fields may depend on it or the order may be saved
  (`position` argument of [`NestedRows`](pytis/presentation/spec.py)).
- Nested rows may inherit values of fields of the main record, which are kept
  up to date when they change in the main record, so that the computers and
  runtime filters of the nested rows may depend on them (`inherit` argument
  of [`NestedRows`](pytis/presentation/spec.py)).
- Nested rows may be prefilled also by dictionaries of field values of new
  rows, such as `prefill={'items': [{'price': 10}]}`.
- The state of a row may be saved and restored later, including the original
  values and nested rows ([`PresentedRow.save_state()`](pytis/presentation/field.py)).
- [`PresentedRow.set_row()`](pytis/presentation/field.py) may change the flag
  of a new record (`new` argument).
- Callbacks registered in a row may be unregistered
  ([`PresentedRow.unregister_callback()`](pytis/presentation/field.py)).
- Binary values (bytes) may be used in `init_values` of database
  specifications ([`gensqlalchemy`](pytis/data/gensqlalchemy.py)).
- New argument `inline` of [`WebContent`](pytis/presentation/spec.py)
  displaying the content of a binding directly within the page in web forms
  (rather than in an iframe), ignored in wx forms.
- New method `override()` of the field list passed to `_customize_fields()`
  replacing the fields bound to the same database columns by given fields
  created by a `Field` subclass or with another identifier
  ([`Specification._Fields`](pytis/presentation/spec.py)).
- Texts in form layout may be computed from the current record by a computer
  function ([`Text`](pytis/presentation/spec.py)).  Wx forms update the text
  when the fields it depends on change.  Empty text takes no space in the
  layout.
- Values computed from a row, which don't belong to any field, may be
  registered in the row to be recomputed on changes of their dependencies as
  computed fields ([`PresentedRow.register_computed()`](pytis/presentation/field.py)).
- Fixed the `fallback` of computers of `editable`, `visible`, `check`,
  `runtime_filter` and `runtime_arguments` being returned instead of the
  computed result once all validated input fields were valid.
- `MemData` implements `search()` and `distinct()`, so that it may be used
  as the data of web browse forms, such as in tests
  ([`MemData`](pytis/data/data.py)).
- **Incompatible:** Allows SQLAlchemy 2.0 (was limited to 1.4.x).
  Applications whose database specifications were not verified with
  SQLAlchemy 2.0 must require `sqlalchemy~=1.4.0` themselves.
- Depends on LCG 0.9.5 under Python 3 (`lcg.landing` and `Dropdown` argument
  `menu` used by web forms), declared for all installations, not only by the
  extra `wx`.

### Web
- Fields with `nested_rows` are edited in edit forms as a table of the nested
  rows with a menu of each row to insert, move and remove rows and a button
  to add a row at the end.  The values of computed fields of the rows and of
  the footer are updated as the rows change.
- Invalid field values are indicated (by a red frame and the error message
  in the tooltip) already while editing the form.  The invalid fields are
  also indicated after the form submission, which previously only reported
  the errors above the form.
- Codebook fields with the selection type `CODEBOOK` or `LIST` are displayed
  as a choice (a select box) in web forms until the codebook field is fully
  implemented ([`Field`](pytis/web/field.py)).
- Form names may contain dots, such as the names of Wiking modules created for
  Pytis specifications (`billing.Invoices`).  They are converted to dashes in
  the CSS classes and identifiers derived from them
  ([`Form`](pytis/web/form.py)).
- The messages about the results of browse forms (such as the number of found
  records) and the summary of validation errors are announced together with
  the element focused on page load, so VoiceOver in Safari announces them
  once, also without reading the page automatically (it announced nothing
  or twice).  The errors no longer have the role `alert` (LCG)
  ([#568](https://itsng.oui.technology/its/issues/568)).
- Screen readers distinguish the levels of the alphabetical index in the
  index search dropdown: it is presented as a menu with a labeled group for
  each level, which screen readers announce when the focus moves into it.
  Typing moves to the next link beginning with the typed text and the
  up/down arrows move between the levels predictably (LCG)
  ([#569](https://itsng.oui.technology/its/issues/569)).
- The validation error of an empty mandatory field says that the field is
  mandatory ("Empty value (this field is mandatory)", as in wx forms).  Each
  error in the summary above the form is one link (the field label and the
  message), so that screen readers read it as one item, and the invalid
  fields have the attribute `aria-invalid` and are described by their error
  message, so that screen readers announce the error with the field
  ([#572](https://itsng.oui.technology/its/issues/572)).
- Skipping to a record of a browse form (by the alphabetical index or when
  returning to the list after editing the record) displays the position of
  the record ("Skipped to record 344 of 2344."), which is announced together
  with the focused record.  Unlike searching, skipping doesn't filter the
  records ([`BrowseForm._export_message()`](pytis/web/form.py))
  ([#563](https://itsng.oui.technology/its/issues/563)).
- Fixed exporting a `BrowseForm` created without the `cell_editable`
  argument, which failed with an exception.

## 1.3.4 (2026-11-12)

### Wx application
- Fixed a crash of side forms defined by
  [`WebContent`](pytis/presentation/spec.py) when the content is empty, such
  as when the content column has no value in the current row.  An empty page
  is displayed instead.

### Common
- Fixed computed fields getting values belonging to the previously set row
  after the row changed, such as when stepping through a batch insertion.
  Computers reading a codebook field through `cb_value()` or `enumerate()`
  found nothing, as the runtime filter of the previous row excluded the new
  value, and computers using `original_row()` or `field_changed()` compared
  with the original row of the previous row
  ([`PresentedRow`](pytis/presentation/field.py)).
- Allows any SQLAlchemy 1.4.x release (was pinned to 1.4.0).

### Web
- Requires LCG 0.9.3.
- Fixed a crash of row expansion in browse forms with filters (profiles), as
  the request sent the parameters of both the top and bottom form controls.

## 1.3.3 (2026-11-05)

### Web
- New dialog [`ConfirmationDialog`](pytis/web/dialog.py) asking the user to
  confirm an action without a data object.  The confirmation button receives
  the initial focus and the prompt is its description, so that screen readers
  read the prompt together with the button.
- The found record in browse forms now receives the keyboard focus also when
  the list is displayed without the anchor `#found-record`, such as after
  returning from the record's detail by "Back to list" or after inserting or
  updating the record ([`BrowseForm`](pytis/web/form.py)).
- The confirmation button of [`DeletionForm`](pytis/web/form.py) receives the
  initial focus and the prompt is its description for screen readers, also
  when the form is inserted inline into the list
  ([#524](https://itsng.oui.technology/its/issues/524)).
- Cancelling a form inserted inline into a list returns the focus to the
  control which invoked it.
- The found record is displayed a quarter of the window below its top edge
  rather than right at it, so that the context above it, such as the heading
  of its section, remains visible
  ([#526](https://itsng.oui.technology/its/issues/526)).
- Fixed the focus indication of the found record in browse form tables
  clipped on the left and right side.  It now appears only after the user
  starts navigating by keyboard, as the record is highlighted anyway.
- Fixed the focus indication of the found record and of the form control
  which reloaded the page in asynchronously loaded forms, which appeared on
  page load before the user started navigating by keyboard.

## 1.3.2 (2026-11-04)

### Common
- New field specification argument `autofill` giving hints to web browsers
  and password managers about the meaning of the field value
  ([`Field`](pytis/presentation/spec.py)).

### Web
- Non-editable text fields are read-only rather than disabled, so the user may
  focus them and read their value, and password managers may use them, such as
  the login name in a password change form.
- Password fields indicate to password managers whether they expect a new or
  the current password.
- The menu of actions of a list layout item is placed beside the item heading
  rather than inside it, so that screen readers don't read it as a part of the
  heading.
- Fixed the style of text fields narrower than 80 characters in edit forms,
  which was not consistent with wider text fields.

## 1.3.1 (2026-11-04)

### Wx application
- A failure to update stored user settings, such as form profiles, is now
  reported instead of being silently ignored.
- Saving a user profile deleted in another application instance meanwhile
  now reports an error instead of creating the profile again.
- Fixed a traceback after a database error during initialization of a side
  form in a [`MultiSideForm`](pytis/form/dualform.py).  The error is only
  reported to the user and the side form tab remains empty.
- Fixed dialogs not responding to mouse clicks when opened by a mouse click,
  such as a database error dialog after switching a side form tab.
- Fixed a traceback on a key press in a side form whose initialization failed.
- Fixed user profiles missing in a form whose user profiles filter by another
  user profile.  New profiles saved in such a form were lost or overwrote the
  missing ones ([`FormProfileManager`](pytis/form/managers.py)).
- Fixed new user profiles overwriting each other when saved in several
  application instances at the same time.  The identifiers of new profiles
  are now derived from their database key, so identifiers of deleted profiles
  are not reused by new ones
  ([`FormProfileManager.insert_profile()`](pytis/form/managers.py)).
- Fixed editing the title when duplicating or renaming a profile in the
  profile selector.  The title field now receives the keyboard focus and the
  Enter key confirms the title also on macOS.  Leaving the field by Escape or
  Tab cancels the editing instead of displaying the unsaved title as if it was
  the current profile.
- Fixed selecting a profile in the profile selector, which sometimes did not
  react to mouse clicks on macOS.
- Fixed the size of the profile selector button not matching the profile
  title field.
- Fixed the profile selector missing in the toolbar of codebook forms.  It
  is also disabled now for forms without profiles.

### Web
- The found record in web forms is now highlighted by a translucent
  background tint in both the table and list layout
  ([#521](https://itsng.oui.technology/its/issues/521)).
- The summary of validation errors above web forms is now announced by
  screen readers ([`EditForm`](pytis/web/form.py))
  ([#475](https://itsng.oui.technology/its/issues/475)).
- The messages about the results of searching, filtering and paging in
  browse forms, such as the number of found records, are now announced by
  screen readers ([`BrowseForm`](pytis/web/form.py)).
- The focus now returns to the browse form control which reloaded the form
  (search field, query field and paging selections, Previous/Next buttons)
  instead of the start of the page, also in asynchronously loaded forms
  ([`BrowseForm`](pytis/web/form.py))
  ([#520](https://itsng.oui.technology/its/issues/520)).
- The Tab key leaves the alphabetical index of a browse form instead of
  passing through all its letters, which are traversed by the arrow keys
  (LCG) ([#520](https://itsng.oui.technology/its/issues/520)).

## 1.3.0 (2026-10-21)

### Wx application
- The application state is saved whenever a form is opened or closed, so the
  open forms, recent forms and window geometries survive an unclean exit
  ([`ApplicationState`](pytis/form/managers.py)).
- The form active on last exit is shown and focused on startup.
- The size and position of the help browser window is remembered.
- Actions with [`ActionContext.GLOBAL`](pytis/presentation/spec.py) are now
  supported in wx forms.  They are offered in the context menu of an empty
  form (or below the last row), in the selection context menu and below a
  separator in the row context menu.  Their handler receives the form as
  `pytis.api.Form`.
- Actions on row selection iterate lazily over a stable database snapshot
  without a row limit ([`Form.selection`](pytis/form/form.py)).  The user is
  warned when the data are refreshed during or after the row selection.
- The tabular variant of the check list dialog (`columns`) works again
  (requires wxPython 4.1).  Items may be disabled through
  [`CheckListItem`](pytis/presentation/spec.py), long values are truncated
  with the full value in a tooltip.  New API method
  [`app.checklist()`](pytis/api/api.py).
- New configuration option [`stylesheets`](pytis/util/configuration.py) and
  specification methods
  [`Application.stylesheets()`](pytis/presentation/spec.py) and
  [`Application.resource_path()`](pytis/presentation/spec.py) for styling the
  content displayed in the built-in browser.  Style sheets given in the
  `resources` of `lcg.Content` are applied too.
- Pytis2Go clients communicate over JSON-RPC.  The protocol is detected
  automatically and shown in the status bar, RPyC remains supported including
  the clients older than 2.3.0 ([`pytis.remote`](pytis/remote/remote.py)).
  [`tools/x2go-ping.py`](tools/x2go-ping.py) works with both protocols.
- Viewer form content is defined by
  [`ViewerContent`](pytis/presentation/spec.py) subclasses (`WebContent`,
  `PdfContent`, `XMLContent` and their `ColumnContent` variants) passed to
  `Binding`.  The `Binding` argument `content_type` is deprecated.
- Navigation policy of viewer forms and
  [`app.web_view()`](pytis/api/api.py): `restrict_navigation` may be a
  function, `SAME_ORIGIN` or `NO_NAVIGATION`, and the new `on_navigation`
  hook may replace a navigation by an action.  The browser implements
  [`pytis.api.Browser`](pytis/api/api.py) and `app.web_view()` accepts an
  URI.
- XML documents are displayed with syntax highlighting
  ([`XMLContent`](pytis/presentation/spec.py),
  [`xml_to_html()`](pytis/util/util.py), uses `pygments` when available).
- New API method [`app.popup_menu()`](pytis/api/api.py).
- The published Pytis API is recorded in
  [`pytis/api/signature.txt`](pytis/api/signature.txt) and guarded by tests,
  [`tools/check-api.py`](tools/check-api.py) reports the incompatible changes
  against a given revision.
- The dynamic API namespaces `app.status`, `app.param`, `form.field` and
  `form.selection` have their API classes for type checkers
  ([`StatusFields`](pytis/api/api.py), `Params`, `Fields`, `Selection`).
- Callable layout items ([`GroupSpec`](pytis/presentation/spec.py)) are
  supported in wx forms.
- Array values are formatted for display in the grid.
- Local files are launched on macOS.
- **Incompatible:** API implementations must derive from
  [`pytis.api.APIImplementation`](pytis/api/api.py).  Implementation errors
  are reported as `TypeError`.
- **Incompatible:** `pytis.api.BaseApplication` moved to
  [`pytis.application.BaseApplication`](pytis/application.py).
- The configuration option [`resource_path`](pytis/util/configuration.py) only
  needs to list application specific directories, Pytis built-in directories
  are searched automatically ([`resource_dirs()`](pytis/util/util.py)).
- The custom URI schemes `form:`, `call:` and `help:` are only honored in the
  content produced by the application, not in remotely loaded pages.
- [`Form.initialized()`](pytis/form/form.py) only returns true when the
  initialization finished successfully, the former meaning is available as
  `initialization_started()`.  Multiforms no longer return partially
  initialized subforms.
- The active form is focused when the main frame is activated, so the
  keyboard commands work right after startup.
- The keyboard focus returns to the active form after clicking a notebook tab.
- Fixed selection context actions operating on another row than the
  highlighted one.
- Fixed actions on row selection in forms over table functions.
- Fixed rows from wrong positions displayed after prepending into a full
  fetch buffer.
- Fixed slow grid operations with wxPython 4.1 and newer.
- Fixed `main_form` and `side_form` API properties of dual forms.
- Fixed editing and deleting ListField codebook items.
- Fixed the first help topic display in a new help browser window and links
  to sections within specification help pages.
- Fixed PDF rendering with PyMuPDF 1.14.17 and newer.
- Fixed `readlines()` of files opened by `app.open_file()`.
- Fixed moving the focus away from a query field on autoapply refresh.
- Fixed status bar updates from other than the main thread.
- Fixed crash on startup when the environment defines no language (macOS).
- Fixed falling back to another Pytis2Go UI backend when Tcl/Tk is broken.

### Common
- New function [`sql.select()`](pytis/data/gensqlalchemy.py) for more
  convenient view query definitions.  The helpers `_exclude()`, `_alias()` and
  `reorder_columns()` are deprecated.
- New tool [`gsql-migrate`](tools/gsql-migrate.py) building schema migrations
  from templates, `NEW`/`OLD` shorthands in rule bodies.  It sets the
  comments of the altered tables and generates PL/Python functions as
  `plpython3u`.  Comments alone are generated by `gsql --comments`.
- New methods [`Data.first_row()`](pytis/data/data.py) and
  `Data.unique_row()`, new function
  [`pytis.data.create()`](pytis/data/dbdata.py).
- [`Data.rows()`](pytis/data/data.py) accepts `limit` and `offset`,
  [`Data.select_aggregate()`](pytis/data/data.py) accepts `arguments`.
- New abstract base class [`pytis.data.Transaction`](pytis/data/dbdata.py).
- New data type [`Iban`](pytis/data/types_.py).
- [`dbfunction()`](pytis/data/dbdata.py) accepts `connection_name` and
  `connection_data`.
- `RestrictedData.update()` returns the reason when access rights block all
  updated columns, `insert()` logs it
  ([`pytis/data/access.py`](pytis/data/access.py)).
- New declarative command line wrapper for scripts
  [`pytis.util.CLI`](pytis/util/util.py).
- Pytis API and widely used functions have type annotations, the package is
  marked as typed (PEP 561).
- Database specifications and gensqlalchemy migrated to SQLAlchemy 2.0.
- `MemData` initial data are loaded regardless of access rights.
- Runtime data (resources, translations) are kept under the package
  directory `assets`.
- Docstrings converted to Google style
  ([doc/standards/docstrings.md](doc/standards/docstrings.md)).
- Development dependencies are defined as dependency groups in
  [`pyproject.toml`](pyproject.toml), see [readme.md](readme.md) for the build
  steps.
- Depends on `standard-mailcap` in Python 3.13 and newer.
- Fixed passing arrays of range values to database queries and functions.
- Fixed "current transaction is aborted" errors on new connections with a
  password in databases not using Pytis crypto.
- Fixed a successful `DBParams` update reported as a failure.
- Fixed the deprecated method `Binary.Data.buffer()`.
- Fixed `gsql` hanging during database specification traversal.
- Several Python 3 fixes.

### REST API
- Multi-column keys for top-level relations, composite key path parameters
  are documented in OpenAPI.
- New configuration option [`api_key`](pytis/util/configuration.py), a dict
  of sender names to keys.  A missing or wrong key is answered by 401.
  Operations may be restricted to particular senders
  ([`require_identity()`](pytis/rest/rest.py)).
- [`ResourceSpec.sources`](pytis/rest/rest.py) declares where each column
  value comes from: `Body`, `Header`, `Raw`, `Derived`, `Default` or
  `Identity`.
- `ResourceSpec.unreturned` leaves a column out of responses.
- `ResourceSpec.create_status` and `update_status` let the written record
  decide the response status ([`Status`](pytis/rest/rest.py)).
- Writes through view based resources.
- A JSON object in the DETAIL of a database error becomes the response body,
  a value refused by the database is answered by 422.  The schema declares
  the possible error codes.
- Columns not supplied by a write are read back from the database.
- Write operations are logged.

### Web
- The page and the number of records per page are selected by links in
  dropdowns.
- The index search is a dropdown among the paging buttons.
- Browse form table rows are stacked as cards when the table doesn't fit.
  Stacking may be disabled by the CSS custom property
  `--pytis-table-stacking: none`, the table then scrolls horizontally.
- Field labels are displayed above the fields on narrow screens and edit form
  fields shrink to the available width.
- Only icons of the paging buttons are displayed on narrow screens.
- The list of page numbers displayed without JavaScript is abbreviated.
- Date input is accepted with or without the spaces of the locale format.
- The found record of a browse form is focused (for screen readers) and the
  calendar button of date fields is labeled.
- `pytis.cms` passes the current menu record and the attachment storage
  authorization through `req.vars`.
- **Incompatible:** New URI kind [`UriType.RECORD`](pytis/web/field.py) for
  the URI of the record itself (form submission, action buttons, asynchronous
  requests).  URI providers must handle it, including `record` being `None`.
- **Incompatible:** Profiles and filters are selected by links in dropdowns
  when all query fields are enumerations, the
  [`BrowseForm`](pytis/web/form.py) argument `immediate_filters` was removed.
- **Incompatible:** Form icons are generic LCG icons, the images in
  `resources/images` were removed.
- JavaScript rewritten to ES6 and minified by `rjsmin`, its translations
  exported by `pojson`.
- Python 2 compatibility code removed from `pytis.web` (web applications
  are Python 3 only since 2020).
- Fixed descending sorting on the default sorting column.
- Fixed bypassing the `export()` method of `ListView` subclasses.

## History from 1.1.0 to 1.3.0.dev1

Rough overview of the main topics of each year, by the year when the work was
merged.  Only a few releases were made in this period, see the respective
years.

### 2026 (until 1.3.0.dev1)
- Wx: Row selection in list forms: new command `ListForm.select_all()`
  (Ctrl-a), `unselect_selected_rows()` renamed to `clear_selection()`,
  selection items in the context menu of `SelectRowsForm`.  Selection
  iteration no longer allocates row lists for large selections, yields the
  originally selected rows even when the data change meanwhile and handles
  rows deleted before being processed.
- Wx: Interactive import (`import_interactive()`): the input encoding may be
  chosen and decoding errors are detected upfront, the separator selection is
  easier, invalid lines may be inserted and fixed interactively, skipped or
  the batch cancelled, and the position within the input file is displayed.
- Wx: New argument `arguments` of `app.run_form()`.
- Wx: **Incompatible:** The DMP menu is no longer constructed automatically,
  DMP applications call `pytis.extensions.dmp_menu()` in their
  `Application.menu()`.
- Wx: Dialog icons are included in Pytis, as newer systems (Debian 13) lack
  them in 48 px.
- Wx: Support for PyMuPDF 1.24.3 and newer (module `pymupdf` instead of
  `fitz`) and for newer wx PDF viewer versions.
- Wx: Remote API methods `session_password`, `enter_text` and `select_option`
  backported for older Pytis2Go clients.
- Pytis is a flit package installed by pip (dependencies in `pyproject.toml`
  with the extra `wx`), the sources moved from `lib/` to the repository root.
  `setup.py`, `requirements.txt` and `install.md` were removed, see the
  readme for installation.  The legacy `bin/pytis` launcher and `lib/pytis`
  symlink keep existing deployments working.
- Default resource, icon and translation directories are located within the
  installed package (`assets`).  `PYTIS_TRANSLATION_PATH` is still accepted,
  Pytis and LCG translations are added to it automatically.
- `make update` updates the generated files after git checkout without
  building documentation.
- `pytis.data.transaction()` is used throughout Pytis,
  `DBPostgreSQLTransaction` is a context manager committing or rolling back
  on exit.
- Translation source messages of `pytis.defs` and `pytis.cms` are in English,
  remaining Czech docstrings and comments translated.
- Fixed generating random keys and passwords in Python 3 (`tools/crypto`).
- Depends on `standard-cgitb` in Python 3.13 and newer.
- New tool `tools/dump-search.py` searching database dumps (with optional
  prefiltering by grep or ripgrep), `tools/dump-subset.py` handles sequences
  referenced by column defaults and sequence adjusting is optional.
- New functions dumping the application structure (menu, views, database
  objects, columns and relations) to Markdown (`pytis/extensions/dump.py`).
- Pytis Demo: action processing a long table row selection, Pytis CMS
  disabled (it requires Wiking).
- REST API: New FastAPI based framework `pytis.rest` for declarative HTTP
  REST APIs over database specifications.  Resources may combine data from
  multiple tables into nested JSON structures with CRUD operations over the
  whole hierarchy.  Pydantic models are generated from the specifications
  (column docs become field descriptions, internal keys are hidden).
  Authorization, API key authentication, explicit sorting, filtering and
  column exclusion are supported.  The dependencies are the optional `rest`
  extra.

### 2025
- Wx: Forms of the main window are displayed in notebook tabs instead of a
  window stack.  The tabs have a context menu, show the form title as their
  tooltip and long tab titles are shortened dynamically.  The active form is
  remembered between runs.  The Window menu was removed and the logo in the
  empty main frame (option `logo`) is no longer displayed.
- Wx: The form activation commands were renamed from `raise_*` to
  `activate_*`, `raise_next_form` and `raise_prev_form` were merged into
  `Application.activate_next_form(back=False)`.  Their keys changed from
  Ctrl-Down/Ctrl-Up to Ctrl-Alt-Right/Ctrl-Alt-Left.
- Wx: New Pytis API attribute `Form.title` and method `Form.activate()`
  (returns false when blocked by a modal form), new argument `name` of
  `app.web_view()`.
- Wx: Command definition and handling rewritten.  Command methods are marked
  by `@Command.define` in `CommandHandler` subclasses and commands are
  `pytis.presentation.Command` instances holding their arguments.  Menu items
  are defined through the public API, e.g.
  `MenuItem(title, Command(app.run_form, 'spec.Name'))`.
  **Incompatible:** The `COMMAND_*` class constants and the `MenuItem`
  argument `args` were removed (the arguments go to the `Command`).  Legacy
  aliases remain for `Application.COMMAND_NEW_RECORD`, `COMMAND_RUN_FORM`,
  `COMMAND_RUN_PROCEDURE`, `COMMAND_EXIT`, `COMMAND_HANDLED_ACTION`,
  `COMMAND_RELOAD_RIGHTS` and `COMMAND_CLEAR_RECENT_FORMS`.
- Wx: New API method `app.call()` calling any function, e.g. as a menu command
  `Command(app.call, function, ...)`.  **Incompatible:** `ConfigForm`,
  `Application.handled_action` and application defined custom commands were
  removed in favor of `app.call()` and `app.input_form()`.  Configuration
  editing moved to `pytis.defs.configui` (procedures `ui_settings` and
  `export_settings`).
- Wx: Menus with application managed content are identified by the `Menu`
  argument `id` (constants such as `Menu.RECENT_FORMS_MENU`).
  **Incompatible:** The `Menu` argument `name` was renamed to `id`.
  `pytis.form.recent_forms_menu()` is deprecated.
- Wx: Dialog buttons rewritten: buttons are recognized by their values rather
  than labels and may have icons and tooltips.  Icons were added to the
  standard dialogs, edit form submit buttons and the batch insertion, bug
  report, editor conflict and Find/Sort/Filter dialogs.  The argument
  `compact` of `wx_button()` was removed.
- Wx: `Question` and `MultiQuestion` merged into `Question`, whose answers may
  be given as dictionaries with `label`, `value`, `descr` (tooltip) and
  `icon`.  **Incompatible:** `MultiQuestion` was removed, the `GenericDialog`
  arguments `report` and `report_format` were replaced by `content` (as in the
  Pytis API) and `report_size` was removed.
- Wx: Progress dialog reimplemented in Python with reliable refreshing.  Time
  measures are localized, their precision is set by the new `app.run()`
  argument `time_precision`, a progress of -1 switches to an indeterminate
  mode.  `OperationDialog` was removed (use `progress=False`).  The progress
  of `app.run()` with `over` is computed correctly.
- Wx: A single text editor replaced `ResizableEditForm`,
  `ResizableInputForm` and `StructuredTextEditor`.  Multiline fields of
  `app.input_text()` are resizable and its new arguments `text_format`,
  `attachment_storage` and `compact` are accepted, `label=None` gives an
  unlabeled field in `app.input_*()`.  **Incompatible:** `ResizableEditForm`
  and `StructuredTextEditor` were removed.
- Wx: Form profiles can be exported to and imported from JSON files, the
  initial profile is marked by a star, profile actions have icons.
- Wx: New configuration option `icon_path` (directories searched for `.png`
  or `.svg` icons), so applications can use their own icons.
- Wx: `--startup-forms` recognizes multiforms automatically, the forms don't
  need to be present in the menu and are opened on top of the saved forms.
- Wx: The remote connection status tooltip and the log show the client
  version, OS, X2Go session and version, local and remote Python and RPyC
  versions and the UI backend.
- Wx: New configuration option `allow_local_file_dialogs` (false in X2Go
  sessions by default) controlling whether file dialogs fall back to the
  server file system when no remote connection is available.
- Wx: `app.echo()` works in standalone scripts (`BaseApplication`).
- Wx: **Incompatible:** The form constructor argument `spec_kwargs` was
  removed, also from `app.new_record()`.  `TitledForm` was removed.
- Wx: Specification reloading fixed in Python 3, works also for `pytis.demo`.
- Wx: The help is generated from the current application menu, the
  application menu is used when the DMP menu tables are empty.
- Wx: Locale aware sorting works on macOS (new `pytis.util.strxfrm()`), fixed
  `Float` validation in macOS locale formats.
- Wx: Fixed grid column resizing with wxPython 4.2, keyboard commands in web
  forms, toolbar buttons all disabled when the last one was disabled.
- Wx: Fixed actions using the `rows` iterator without a selection, the Ok
  button and exit question of insert forms with `inserted_data`.
- Wx: Remote file fixes: writing `pytis.data.Binary.Data` values, writing in
  text mode with an encoding in Python 3, a lost connection in
  `app.open_file()`.
- Wx: Fixed an endless loop when closing idle transactions in Python 3, the
  dialog return value on Escape (`None`), CSV import errors, browser reload
  and the local file viewer for unknown MIME types.
- Wx: Form action logging no longer fails when the log table doesn't exist.
- New iterator `Data.rows()` over selected rows, usable as a context manager,
  replacing `fetchone()` loops throughout Pytis.
- `pytis.util.data_object()` accepts gensqlalchemy table and view
  specifications.
- New function `pytis.util.send_bug_report()`.  The configuration option
  `sender_address` defaults to the database user at the host's domain.
- `DBParams` raises `ProgramError` when reading or updating its row fails.
- `gsql pytis.dbdefs` generates SQL for Pytis' own database objects.
- **Incompatible:** Removed `pytis.util.resolver()`, the `resolver` argument
  of `Specification.__init__()`, the deprecated `LayoutSpec` (use `GroupSpec`
  directly), `pytis.util.super_()` and `pytis.util.XStack`.
- Removed the tool `tools/config-updater.py` and the configuration file
  templates.
- New argument `prefix` of `pytis.util.public_attributes()` and
  `public_attr_values()`.
- Crypto functions work with both PyCrypto and PyCryptodome.
- Python 2/3 compatibility fixes in gensqlalchemy, `JSON` values and schema
  validation, `pytis.util.Structure` and the resolver.
- `requirements.txt` pins SQLAlchemy 1.4, and RPyC 3.3.0 and PyMuPDF 1.14.20
  for Python 2.7, pygobject <= 3.50 on Linux.
- Pytis help updated (aggregated views, dual forms, keyboard shortcuts).
- GitHub test workflows for Python 2.7 and 3, which can also run locally by
  `act` (see `doc/tutorials/testing.org`), tests converted to pytest.
- New tool `tools/dump-subset.py` dumping the rows of a table matching
  `--where` together with all rows they reference by foreign keys (cycles
  handled).  The output is COPY blocks or INSERTs with
  `--on-conflict-do-nothing` for merging into an existing database, sequences
  are adjusted, the connection options are psql-like.
- Pytis Demo: reorganized menu, a panel of dialog tests and a web form demo.

### 2024
- Wx: New argument `preview` of `app.run_form()` (a read-only preview of the
  current record in a side form).  New argument `force` of `app.exit()`
  (exit without asking, still saves the user configuration).
- Wx: `app.run_form()`, `app.new_record()`, `app.edit_record()` and similar
  methods accept a specification class or instance in place of the
  specification name.  `app.edit_record()` allows overriding the layout.
- Wx: New Pytis API property `app.forms` and method `Form.close()`.
  `pf.close_forms()` is deprecated, use the Pytis API instead.
- Wx: New argument `transaction` of `app.input_form()`.  `app.run()` with
  `over` no longer allows passing `progress` to `update()` (progress is
  updated automatically).  The experimental argument `new_thread` of
  `app.run()` was removed.
- Wx: Basic support for the dark theme (requires the optional `darkdetect`
  module, without it nothing changes).
- Wx: The application frame size and position are saved and restored.
- Wx: **Incompatible:** Removed unused `pytis.form` functions and classes,
  including `run_dialog` (use `pf.app.run_dialog`), `refresh`, `exit`,
  `launch_url`, `select_file` and similar, `new_record`, `delete_record`,
  `run_procedure`, `help_proc`, `printout`, `message`, `current_form`,
  `top_window`, `refresh_status`, `set_status`, `has_access`, `IN`,
  `InputDialog`, `InputNumeric`, `InputDate` and `LookupForm.SORTING_*`.
- Wx: Status bar help texts are displayed for popup menus.
- Wx: Bug report dialog is displayed for errors in runtime filters and check
  functions.  Errors in computer functions are no longer suppressed in
  `row.get()` and `row.format()`.
- Wx: Web forms embedded in wx forms keep their content on refresh and on
  non-navigation actions.
- Wx: Remote access: obsolete Pytis2Go client versions are announced and
  Pytis2Go gets the Python version from a file.
- Wx: Fixed `app.run_form()` with `multi=False`, `app.launch_file()` in
  `local` mode, `app.run()` with `over` in Python 3 and completion sorting
  case sensitivity.
- **Incompatible:** DMP code moved to `pytis.extensions.dmp`, application DMP
  commands are limited to a known subset and `ConfigForm` is excluded from
  `pe.get_menu_forms()`.
- Logging of all exports to the database (table `e_pytis_action_log`).
  **Incompatible** for existing databases with that table: drop its column
  `info` and add a column `data` of type `json`.
- Subscript and superscript support in output markup.  Print specification
  `body()` may return a tuple or list, so `pytis.output.NewPage()` works at
  the top level.  `pytis.output.LCGFormatter` renamed to `Formatter`.
- New type `pytis.data.PgName` for legacy specifications, argument
  `precision` of timestamps in gensqlalchemy, `JSON`/`JSONB` in the
  gensqlalchemy type map, `pytis.data.binval()` exported.  `t_changes.id`
  and `log_trigger` use `BigInteger`.
- Fixed `pd.dbfunction()` for functions returning void and for functions
  given by name.  `DBParams` assignment to an invalid column raises
  `AttributeError`.  `PresentedRow` got `items()` and `values()`.
- **Incompatible:** Removed legacy code of user settings managers (settings
  must be migrated to JSON), the configuration option `cache_spec_onstart`
  and `pytis.extensions.cache_spec`, the unused `pytis.extensions` functions
  `nr`, `sf`, `ddf`, `ef`, `pytis.util.Stack` and
  `pytis.data.gensqlalchemy.include()`.
- Python 3.12 support (`importlib` instead of `imp`), `pycryptodome` instead
  of `pycrypto`, support for newer `pymupdf` and `PyPDF2` versions.
- Web: Fixed `pytis.cms.specname` conflict with `Specification._spec_name()`.

### 2023
- Wx: The Pytis API covers most of what applications used to do through
  `pytis.form` functions and `run_dialog()`.  New methods `app.run()` (runs a
  function with a progress dialog, optionally repeated `over` a sequence of
  arguments), `app.launch_file()`, `app.launch_url()`, `app.input_form()`,
  `app.splitpath()`, `app.has_access()`, `app.edit_record()`,
  `app.new_record()`, `app.delete_record()`, `app.show_record()`,
  `app.run_form()`, `app.codebook()`, `app.run_procedure()`,
  `app.printout()`, `app.decrypted_areas()` and `app.web_view()`.  The
  preferred import convention is `from pytis.api import app`.
- Wx: `app.question()` supports multiple choice questions and the arguments
  `title` and `timeout`, `app.message()`, `app.error()` and `app.warning()`
  accept `title` and `content` (including `lcg.Content`).  File selection
  methods moved to the API with only `filetypes` supported.
- Wx: **Incompatible:** The input functions `InputDialog`, `InputNumeric` and
  `InputDate` of `pytis.form` were replaced by `app.input_text()` and related
  API methods.  The unused form constructor argument `data_kwargs` and
  `RepeatedOperationDialog` were removed.
- Wx: Status bar fields, the application title and forms are accessible
  through the API: `app.status` (field `text`, `icon` and `tooltip`),
  `app.title`, `app.main_form`, `app.side_form`, `form.profile` and
  `form.select_row()`.  `pytis.form.built_in_status_fields()` is deprecated,
  call `super().status_fields()` in applications.  Status fields are
  initialized after database login, so `Application.status_fields()` may use
  the database.
- Wx: Progress dialog: new argument `maximum`, `message` replaces `newmsg` in
  the update call, fixed abortion and pulsing with recent wx versions.
- Wx: Batch insertion (`inserted_data` of edit forms, `app.input_form()` and
  interactive CSV import) accepts iterators of unknown length, loads one
  record at a time, reports the saved and remaining records and asks about
  unsaved changes.
- Wx: Files returned by `app.open_selected_file()` support `mode` and
  `encoding` (also with old Pytis2Go clients), the iterator protocol and
  transparent buffering making remote access much faster.  `app.open_file()`
  supports `encoding` and its default mode is `'r'`.  CSV import no longer
  creates a temporary file in remote mode.
- Wx: A dialog is displayed when editing a locked record fails.
- Wx: The error dialog for invalid values always names the column, XLSX
  export no longer splits `Range` fields, new configuration option
  `xlsx_export_author`.
- Wx: Fixed editing records with binary fields from list forms, ListField
  codebook record actions, menu events in popup forms, the keyboard context
  menu in empty forms, aggregation on table functions without arguments and
  the DMP menu falling back to the static menu when empty.
- Explicit table locking specification `SQLView.lock_tables` and `lock_key`
  replaced the unreliable and slow automatic detection of locked tables.
- New class `pytis.presentation.Folding` distinguishing everything unfolded
  from the default folding in profiles.
- The symbolic `IN` operator moved to `pytis.presentation`, saved profiles
  with it and with null filters load correctly.
- New method `Enumeration.label()`.
- `insert_many()` inserts multiple rows in a single statement.  Fixed INSERT
  into views with a serial key without `RETURNING`.
- Logged database operations include row data only in the DEBUG mode.
- `tools/config-updater.py`: options `--user` and `--dry-run`, table
  selection, handling of invalid specifications.
- New statement level logging trigger for tables with large bulk changes,
  `plpython3u` as the language of the control data functions.
- Fixed `%` handling in gensqlalchemy table definitions and materialized view
  refresh, `rsa_encrypt()` accepts non-ASCII passwords.

### 2022
- Wx: New context menu actions manipulating the row selection (add or remove
  the current row, clear the selection).  Actions with `context=SELECTION`
  get the default icon `selection.png`, row actions are not offered while a
  selection is active.  The selection is no longer created by mouse drag
  (use Ctrl or Shift).
- Wx: The query fields panel can refresh materialized views.  Forms over a
  `materialized_view` show the time of the last refresh and a refresh button,
  new argument `concurrently` of the data object method `refresh()`.
- Wx: New Pytis API methods `app.refresh()` and `app.exit()`, form properties
  `row`, `selection`, `main_form` and `side_form` and the form method
  `refresh()`.
- Wx: New function `pf.temp_file_launcher()`, `pf.open_data_as_file()`
  accepts a file-like object, `pf.select_file()` and `pf.select_directory()`
  (and the corresponding `pytis.remote` functions) accept an initial
  `directory`.
- Wx: Autocompletion in text fields uses the wxPython built-in implementation.
  The field text selection is kept when the field loses focus.
- Wx: Remote client: new macOS UI backend (JXA scripting through `osascript`),
  viewers launched in a new instance on macOS, `TkUIBackend` dialogs stay on
  top.
- Wx: Remote connection status detection reworked: `client_available()` means
  the connection is possibly available, the former meaning is available as
  `client_connection_ok()`.  An X2Go session without Pytis2Go is treated as
  local and a lost connection is reported consistently.
- Wx: `pytis.remote.open_selected_file()` and related functions: new argument
  `filetypes` replacing `patterns` and `pattern` (the old arguments still
  work), the unused `template` removed.
- Wx: **Incompatible:** Removed the obsolete configuration options
  `clipboard_primary_selection` and `use_wx_clipboard`, the arguments
  `initial_folding` (use `folding`) and `codebook_runtime_filter` (use
  `runtime_filter`), the `BindingSpec` argument `sash_ratio` and
  `CodebookSpec.arguments()`.
- Wx: User settings (application options, form settings, profiles and
  aggregated views) are saved as JSON, the old formats are still read.
- Wx: Fixed browser navigation, menu icons under GTK, attachment dialog
  usability and incremental search in aggregated views.
- New data types `UUID`, `JSON` and `JSONB` (values are Python dicts or lists,
  optional JSON schema validation).
- Database specifications: `plpython3u` support (gsql option `--plpython3`),
  new gsql option `--limit-class`, fixed `when` clause of triggers,
  `with_oids` dropped (PostgreSQL 12 compatibility).
- The column `doc` of database definitions is used as the field description
  and view columns inherit `label` and `descr` from the table columns.
- Python 3 compatibility fixes (binary files, `tools/dmp`, gensqlalchemy
  function bodies, binary values), `pygobject` added to the dependencies.
- Removed obsolete modules `pytis.extensions.gensql` and
  `pytis.extensions.www`.
- Web: **Incompatible:** Pytis CMS database definitions are extended in place
  by `pytis.dbdefs.db_pytis_cms.use_cms()` and the decorator `extend()` (e.g.
  `@CmsRoles.extend`) instead of overriding classes.
- Web: `DbAttachmentStorage` support in Pytis CMS (`db:table:column` format of
  `PYTIS_CMS_ATTACHMENTS_STORAGE`).

### 2021
- Wx: Password fields have an eye icon toggling the display of the value.
- Wx: The search, filter and sort dialog content is scrollable, so the dialog
  no longer exceeds the screen with many condition items.  The aggregation
  setup dialog is no longer tiny.
- Wx: No "Unsaved changes" dialog when closing `InputForm` and no unjustified
  "unapplied changes" dialog in forms with query fields and `autoinit`.
- Wx: A database connection closed by PostgreSQL for inactivity is retried
  (`DBRetryException`) when setting `search_path` and when fetching rows
  during scrolling, so the exception mostly no longer reaches application
  code.
- Wx: Fixed the PDF viewer with newer PyMuPDF versions, a major slowdown of
  list forms with wxPython 4.1.0 and newer, and modality after closing a
  codebook form opened above another modal dialog.
- Wx: **Incompatible:** Removed remote functions `library_version()` and
  `x2goclient_version()` from `pytis.remote`, the client version is kept in
  `RPCInfo`.
- Wx: Pytis2Go client UI backends work on macOS: Zenity is allowed and Tk
  preferred, the Win32 backend is used only on Windows, files are opened by
  `open`, "All files" filters allow files without extension, and the Tk and
  Zenity backends work in Python 2 and 3.
- Wx: Crypto is initialized right after database login, the login dialog
  behaves correctly after an invalid password.
- New function `pytis.data.dbfunction()` for calling database functions by
  name or by function specification, with positional or keyword arguments
  and the `transaction` argument.  `dbtable()`, `dbfunction()` and
  `transaction()` live in `pytis.data`, `pytis.extensions.dbfunction` is
  deprecated.
- **Incompatible:** Removed `DBConfig`, `cfg_param` and the extension
  functions accessing database parameters from `pytis.extensions`, as well as
  the unused `smssend()`, `load_field()` and `save_field()`.
  `PostgreSQLUserGroups` is no longer public in `pytis.data`.
- `pytis.util.send_mail()`: new arguments for the SMTP server, port and
  message id, `Attachment` accepts any `mime_type`, fixed sending to multiple
  recipients, sender name and date formatting.  Bug report emails are sent
  through it as well.
- New `pytis.util.NullLogger`.
- `pytis.extensions.GPGEmail` works with gnupg newer than 2.1.19.
- Crypto: the plain text key is no longer used when `db_key` is not defined in
  the database, crypto functions don't use `SQLRaw`, new
  `pytis.data.reset_crypto_password()`.
- The `connection_data` argument of `pytis.data.dbtable()` is optional.
- Depends on `psycopg2-binary` instead of `psycopg2`, support for older
  psycopg2 versions dropped.  `pytis.config` no longer depends on LCG.
- PDF output: argument `compact` of `Table` and `LongTable` suppresses the
  default cell padding, letter list item indexes.
- gensqlalchemy: SQLAlchemy 1.4 support, casting to `Time` and `DateTime`,
  `SQLTrigger` with a WHEN condition, no default `RETURNING` clause in insert
  rules.
- gensqlalchemy: **Incompatible:** `SQLFunction.from_clause` no longer
  returns a select, use the new `from_clause_select` for the previous
  behavior.
- Web: Fixed inline editing in web forms.

### 2020
- Wx: New public Pytis API `pytis.api` for applications, accessed as
  `pytis.api.app`.  Only what is marked by `pytis.api` decorators is public.
  It covers shared parameters, forms (`name`, `field`, `condition`, sorting,
  `clear_selection()`), fields (`Field.write()`, `Field.on_list_change()`)
  and basic dialogs (`app.message()`, `app.warning()`, `app.error()`,
  `app.question()`).  It is usable from actions with `context=SELECTION` and
  in scripts after `app.init()`.  A tutorial and examples were added.
- Wx: New shared parameters `app.param` (`DBParams`) replacing
  `pytis.extensions.DBConfig`, with row caching, multiple callbacks per value,
  `DBParam.cbvalue()` and `DBParams.reload()`.
- Wx: New function `pytis.form.printout()` replacing
  `pytis.extensions.printdirect()` (removed), all print use cases share the
  same resolvers.
- Wx: Query fields: the Apply button may trigger a callback, no data are shown
  before applying the query fields when `autoinit` and `autoapply` are false.
  The argument provider is called even without `query_fields`.
- Wx: Experimental `hidden` mode of `pytis.form.Application` for running
  application tests without visible windows.
- Wx: Export to CSV/XML can save the file (also in remote mode), the default
  `export_encoding` is UTF-8, the option `export_directory` and the command
  `EXPORT_CSV` were removed.
- Wx: **Incompatible:** `pytis.form.message()` no longer supports the
  arguments `timeout`, `log_`, `kind` and `data`.  `row.form()` access to
  form instances was disabled, use the API through `row.form` instead.
- Wx: Remote client: the client API may be pushed from the server, the Pytis2Go
  RPyC service may run in a separate process, `pytis.remote.select_file()`
  and `select_directory()` accept `title`.  The "direct connection" mode and
  the `rpc_*` options were dropped.
- Most of the code made Python 3 compatible while keeping Python 2
  compatibility, migration and testing tutorials added.
- Help displays access rights of columns and actions.  New script
  `tools/help-generator.py` generating help non-interactively and function
  `pytis.util.run_as_script()`.
- New function `pytis.util.send_mail()` replacing the `*Email` classes and
  `pytis.extensions.emailsend()` (removed).
- Pytis Demo merged into the Pytis repository, including its database
  definitions with initial data and a script recreating its database.
- New decorator `pytis.presentation.procedure`.  `ViewSpec` accepts only
  named arguments, so that procedures may be defined as public methods of
  specification classes.
- New configuration option `resource_path` and environment variable
  `PYTIS_HELP_DIR`.  Invalid configuration paths are reported.
- gensqlalchemy supports the `Interval` type and `REFERENCING` of statement
  triggers and no longer uses `oid` columns (PostgreSQL 12).  The obsolete
  `gensql.py` was removed.
- **Incompatible:** Removed support for `proc_spec` specifications,
  `app_commands.py`, plain text print specifications, output parameters
  passed through the output resolver, the configuration options
  `printing_command` and `fallback_table_print` and custom validation error
  messages.
- `Data.search()` accepts `arguments`.  Encryption works with multiple
  database connections.
- Web: Range fields, binary fields displayed `inline`, the summary line may be
  suppressed.  Web applications are Python 3 only.
- Web: Adapted to Wiking authentication, session and application API changes,
  support for the Wiking role `OWNER` dropped.
- Web: Restyled web forms (borderless tables, full size single line text
  fields, row expansion styling, found record highlighted by outline).
- Web: Fixed search, record insertion, HTML escaping in headings and the
  position of the "No records" message.

### 2019
- Wx: Field state indication redesigned: invalid fields are marked by the
  label color and a state icon (also for fields unavailable due to access
  rights and for non-editable fields) instead of background colors.  Field
  sizes are computed more consistently and the filter dialog supports range
  fields.
- Wx: Input dialogs (`InputDialog`, `InputNumeric`, `InputDate`) replaced by
  `InputForm`, new functions `input_text()`, `input_number()` and
  `input_date()` should be used instead.  Form layout may include
  `lcg.Content`.
- Wx: Row fetching and caching in list forms reimplemented.  The fetch buffer
  is a general `pytis.data.FetchBuffer` growing in both directions with
  absolute cursor moves, the grid table (`ListTable` renamed to `GridTable`)
  caches rows and styles in an LRU cache, which makes scrolling, grouping and
  styling faster.  Grid column sizing rewritten.
- Wx: Inline editing of grid cells removed (it was unusable).
- Wx: Side forms are managed purely through `AuiNotebook`, which fixes
  commands invoked on a wrong side form.  Side forms newly added to the
  specification are shown even to users who customized the tabs.
- Wx: Structured text fields can be opened as PDF (`COMMAND_VIEW_FIELD_PDF`).
- Wx: Improved bug report dialog, exceptions in `Application.init()` and
  `post_init()` display it as well.
- Wx: Smoother password entry for encryption keys.
- Wx: New command line option `--autostart-saved-forms`.
- Wx: wxPython 4.0 and newer PyMuPDF versions in the PDF viewer,
  `wx.CheckListBox` instead of `CheckListCtrl`, the clipboard code is GTK 3
  only, remote clipboard syncing dropped.
- Wx: `Browser.load_content()` accepts `lcg.Content`, so the `content`
  function of a `Binding` may return it directly.
- Wx: Fixed browser server shutdown on exit, remote writing of binary data
  and time field spin buttons.
- **Incompatible:** `pytis.data.Binary` values contain `bytes` directly,
  `Binary.Buffer` was renamed to `Binary.Data`, `buffer()` is deprecated and
  `load()`, `save()` and `path()` were removed.  New function
  `pytis.data.binval()`.
- **Incompatible:** `fetch(position)` is the preferred way of retrieving rows
  from data objects, `fetchone()` remains as an alias and its deprecated
  `transaction` argument was removed.
- **Incompatible:** Applications must use `pytis.config` instead of
  `import config`.  Removed the deprecated `pytis.extensions.data_object()`
  and `pytis.form.create_data_object()`, the `Field` argument `type_` (use
  `type`), the defaults of the options `config_file` and `user_config_file`
  and the option `lc_numeric`.
- Port to Python 3 started while keeping Python 2 compatibility: no asterisk
  imports, `bytes` for binary values, requirements files.
- New function `pytis.util.data_object()` creating data objects universally
  (also in scripts), new `pytis.data.transaction()`.
- `python-gnupg` instead of `GnuPGInterface`, `file-magic` for MIME type
  detection.
- Mail functions use UTF-8 by default and handle Unicode headers.
- Output: `HGroup`/`VGroup` accept `width`, `height` and padding, containers
  accept alignment, PDF output supports font and background colors,
  `FieldSet` orientation, new function `lcg_node()`.
- gensqlalchemy: SQLAlchemy 1.3.5 compatibility, `DateTime` type, removed
  `WITH (isstrict)` unsupported by PostgreSQL 11.
- Fixed Excel export of time zone aware values, exported files are opened
  after export.

### 2018
- Wx: Migration to wxPython 3.0 and further to 4.0 and GTK 3.  The embedded
  GTK WebKit browser was replaced by `wx.WebView`, wx 2.8 support dropped,
  tab navigation between input fields implemented by Pytis, many sizing,
  focus and event handling problems fixed.  Resources of the browser content
  (including help) are served by a separate local HTTP server.
- Wx: New `pytis.form.FileViewer` (also as a standalone frame) displaying PDF
  documents in a side form with a button panel (PyMuPDF).
- Wx: **Incompatible:** `Binding` arguments for content side forms unified:
  `content` (a function or a column id) together with the new `content_type`
  (`'html'`, `'lcg'`, `'uri'` or `'pdf'`).  `uri` is deprecated and
  `preview_column` removed (use `content_type='pdf'`).
- Wx: The user is asked on startup which forms saved on exit to restore.  All
  open forms are saved on exit, the exit confirmation was removed.  Forms are
  restored also in applications not using DMP.
- Wx: Improved bug report dialog: the user may describe the problem and send
  the report by email, the traceback is shown as HTML.
- Wx: Input fields with help display a help icon next to the field.
- Wx: Radio box fields have an explicit item for the NULL value, nullable
  radio fields should define `null_display`.
- Wx: Interactive CSV import may read a file from the client machine in
  remote sessions (`pytis.form.open_selected_file()`), respects the prefill
  of side forms and validates values in the layout order.
- Wx: New procedure `application.close_forms()`, `new_record()` accepts
  `set_values`.
- Wx: Menu cached after reloading menu, rights and specifications, redundant
  selects removed on form startup.
- Wx: The main frame title shows the X2Go display number instead of the
  database and user (shown in the status bar), new icons for the remote
  connection status.
- Wx: New command line option `--dump-queries COUNT` dumping the most time
  consuming SQL queries on exit, fixed `--profile`.
- Wx: **Incompatible:** Support for legacy application specifications (an
  `application` module with functions instead of the `Application` class)
  dropped.
- Wx: The X2Go session password prefills the database password,
  `config.dbuser` is updated after login.
- Wx: Pytis2Go rewritten as a systray service: a single instance runs
  multiple X2Go clients in separate processes (including Windows), a session
  manager lists running sessions, profiles may be grouped into submenus,
  new arguments `--no-agent-authentication` and
  `--no-kerberos-authentication`.
- Wx: **Incompatible:** The client side code (`pytis.x2goclient` and the
  client parts of `pytis.remote`) moved to the separate library `p2go`.
- gensqlalchemy: partial indexes, PostgreSQL 10 identity columns instead of
  `SERIAL`, Pytis database objects in a separate schema.
- `pytis.output.Image` accepts image data in memory.  Temporary PDF files are
  kept until the external viewer finishes.
- Logging messages translated to English, first `setup.py`.
- Web: New experimental argument `embed` of web forms for embedding in another
  form, improved paging controls and label alignment.

### 2017
- Wx: Pytis2Go (`bin/pytis2go`) has a new startup application with profile
  and session selection, an authentication dialog with a username field and
  a menu of auxiliary functions.  It tries the previously successful
  authentication method first.
- Wx: Pytis2Go checks for a Pytis upgrade before starting a session, manages
  desktop shortcuts and can run as a task bar service.
- Wx: The X2Go client no longer depends on Pyhoca CLI and is localized (new
  submodule `pytis.x2goclient`).  Each Pytis2Go instance starts its own RPyC
  server, which is more robust against blocked ports and tunnel failures.
- Wx: Status bar fields can be refreshed explicitly (`StatusBar.refresh`).
- Wx: Help icons next to input fields with help.
- Wx: Per field check functions defined by the new `Field` argument `check`,
  validation messages shown in the status line.
- Wx: Computer input fields may be validated before the computer is called
  (`validate` and `novalidate` arguments of `Computer`), the computer is not
  called with invalid input and a `fallback` value may be defined.  New script
  `tools/dump-recursive-computers.py` detecting cyclic computer dependencies.
- Wx: Automatic links to codebooks pass runtime arguments to the linked form,
  explicit links may define `arguments`.
- Wx: Query fields are validated before the providers are called, `check()`
  is handled in query fields.
- Wx: Virtual field values are preserved on form commit.
- Wx: Saved filters may contain the `NOT` operator.
- Wx: Fixed handling of closed database connections in commit, rollback and
  validation, a database error in the row counting thread no longer freezes
  the UI.
- `PresentedRow` computed values reimplemented, inner Python values may be
  assigned directly (`row['x'] = 5`), validation results are cached.
  **Incompatible:** `PresentedRow.original_presented_row()` and `validated()`
  were removed.
- **Incompatible:** `pp.row_function` removed (use `pp.computer`), legacy
  filter sets and the alias `FieldSpec` (use `Field`) dropped.
- New configuration options `use_dmp_roles` and `use_dmp_rights`, DMP objects
  may be created in a separate schema.
- New configuration option `session_variables` setting custom PostgreSQL
  session variables on each new connection.
- gensqlalchemy: new method `SQLFunction.from_clause`, better handling of
  exclude constraints.
- The help generator no longer depends on DMP, Pytis help texts revised.
- `MemData` accepts `key` and rows as tuples of Python values, `Specification`
  may define `MemData` rows.  New `maxlen` of `pytis.data.sval`, new output
  parameter `P_ARGUMENTS`.
- Web: Experimental inline editing in web forms (update, insert, copy and
  delete through the new `DeletionForm`) in `ListView` and browse forms.
- Web: `Binding` supports `enabled`, `pp.Binding` replaces `wiking.Binding`.
  The calendar widget is bundled with Pytis JavaScript and CSS.
- Web: Flexible layout of vertical groups and query fields, fixes in query
  fields, HTML escaping and textarea sizing.

### 2016
- Wx: Export to XLSX (`xlsxwriter`) in list forms, export of selected rows
  only.  **Incompatible:** Export to XLS using `pyExcelerator` was removed.
- Wx: Status bar reimplemented: fields (`StatusField`) may display
  periodically refreshed values and icons, tooltips (also multiline or given
  by a function) and an on-click handler.  Built-in fields are defined by
  `pytis.form.built_in_status_fields()`, `pytis.form.set_status_text()` was
  renamed to `set_status()`.
- Wx: Visible columns of a list form may be toggled in a dialog.
- Wx: Side form context menu filters offer also `NOT IN`, `pytis.form.IN`
  accepts `condition`.
- Wx: New arguments `language`, `handler` and `context` of `PrintAction`.
- Wx: New `Field` argument `codebook_update_set_values`.
- Wx: Actions with `secondary_context` are enabled in single forms.
- Wx: `ProgressDialog` supports an indeterminate mode.
- Wx: Directories last used in file dialogs are remembered per context.
- Wx: Remote client operations (`pytis.remote`) reimplemented with multiple UI
  backends (wx, Tk, Zenity, Win32) chosen by platform.  New functions
  `select_directory()` and `run_python()`, file dialogs with a title and
  multiple filename filters (`patterns`), a broken connection is detected
  before falling back to local operation, the required client version is
  checked on startup.
- Wx: Fixed remote viewers for non-PDF files and launching exported files in
  remote mode, `launch_file` is no longer blocking.
- Wx: New X2Go client launcher `bin/pytis2go.py` with broker support,
  `tools/x2go-ping.py`, X2Go support documented.
- **Incompatible:** `LTree` sorts as ltree by default, pass `text=True` for
  ltree values with national characters.
- Database introspection is performed again for fields with an explicit
  `type`, which may change some field properties in applications.
- Output: suppressing the first line indent, box masks and specific image
  sizing in print templates.
- Big fields are omitted from selects where the type comes from database
  definitions.
- `form-profile-validator.py` can update profiles and filters.
- Fixed gensqlalchemy table returning functions, trigger functions and
  `ALTER ... OWNER TO`.
- Web: The first profile is the default in web forms.
- Web: Accessibility improvements (WCAG 2 AA): no `<th>` in presentational
  tables, contrast and screen reader handling of the not null indicator.
- Web: Improved printing of web forms, fixed HTML escaping in tree views and
  CKEditor icons.

### 2015
- Wx: The application may be specified by a class derived from
  `pytis.presentation.Application` with methods such as `menu()` and `init()`
  and application commands as `cmd_*` methods.  The legacy module level
  functions and `app_commands` still work.
- Wx: New specification argument `on_copy_record`, `pytis.form.new_record()`
  accepts `copied_row`, `on_new_record` may return a dictionary of values
  prefilling the default insertion form.
- Wx: Keyboard layout is saved between sessions.
- Wx: Error dialog supports a custom `message`.
- Wx: **Incompatible:** Field editability is no longer implicitly derived from
  `computer` or a zero `width`.  Such fields need explicit
  `editable=Editable.NEVER` (added by
  `tools/modify-specifications.py --set-explicit-ineditable`).
- Wx: Fixed editability of checkbox, radio box, image and file fields.
- Wx: X2Go client (`x2goclient.py`): X2Go ssh broker, GSS authentication,
  session resuming and terminating, desktop shortcuts, wx dialogs, settings
  file and own VcXsrv variants for Windows.  New `x2go-ping` utility and
  `x2goproxy.py`.
- Wx: Initial support of client side encryption (`open_data_as_file()`
  argument `decrypt`).
- gensqlalchemy: crypto areas, foreign tables and user mappings, unlogged
  tables and array types (arrays also in `pytis.data` and read-only in web
  forms).
- Time zones: `pytis.data.DateTime` and `Time` know whether they carry a time
  zone (`without_timezone`), mismatches on insert or update are reported.  New
  script `tools/tzcheck` finding specifications with a possible mismatch.
- Range types: unbound ranges, arbitrary bound kinds, new operators, native
  SQLAlchemy range types.
- New data type `pytis.data.Email`.  `Float` uses decimal values (new `digits`
  and `precision` arguments of `fval`).  A list or tuple passed as
  `enumerator` is converted to `FixedEnumerator`.
- Database functions may be given by their database specification instead of
  the name.  Field types are taken from the column binding type when
  available.
- New select argument `limit`, the obsolete `pgsql` database backend removed.
- Output: `pytis.output.Image` argument `standalone`, dimensions and colors of
  output markup given directly, `Group` padding and spacing, new `HGroup` and
  `VGroup`.
- New tools `tools/dump-specifications.py` and `tools/modify-specifications.py`
  and tutorial `doc/tutorials/Fields.txt`.
- Web: Expandable table rows in `BrowseForm` (arguments `expand_row` and
  `async_row_expansion`).
- Web: New `VirtualForm`, virtual fields may produce LCG content.
- Web: `Action` accepts `icon` and `form_content`, row actions menu with
  action icons also in `ItemizedView`.
- Web: Search covers non-string columns and enumerator values, flexible
  horizontal groups and responsive layouts, `email` input type for `Email`
  fields.

### 2014
- Wx: Range type fields (`DateRange`, `DateTimeRange` etc.) supported in edit
  and browse forms.
- Wx: Form profiles may be grouped into named groups (nested profile menus).
  `unnest()` gives flat sequences of `ViewSpec.profiles()` and `actions()`
  (replacing the argument `linear` of `actions()`), `filter_sets` of
  `Profile` and `ViewSpec` are deprecated.
- Wx: Dual form split orientation may be specified for multiforms and
  switched by the new command `DualForm.COMMAND_RESPLIT`.
- Wx: Query fields: new `QueryFields` arguments `load` and `save`, values
  reloaded on form refresh, warning about unapplied values when switching
  forms, the panel is on top by default.
- Wx: **Incompatible:** The `QueryFields` argument `autoapply` now means
  automatic updates after each field change without the Apply button.  The
  initial automatic apply is controlled by the new argument `autoinit`, so
  existing uses of `autoapply` must be changed to `autoinit`.
- Wx: New field argument `formatter` formatting the value for read-only
  presentation.
- Wx: Values which don't fit table cells are shown as grid tooltips, numeric
  columns are aligned right.
- Wx: The help browser may open forms and run procedures.
- Wx: New application specification function `post_init`, startup forms not
  present in the application menu are not opened.
- Wx: New configuration option `login_selection` restricting the login dialog
  to a selection of login names, optionally with passwords.
- Wx: The main frame title can be changed by `pytis.form.frame_title()`.
- Wx: Keyboard layout switcher (command `SWITCH_KEYBOARD_LAYOUT`).
- Wx: Big fields omitted from `ShowForm` selects.
- Wx: More robust handling of closed transactions and timeouts in forms.
- Wx: **Incompatible:** `pytis.windows` renamed to `pytis.remote`
  (`client_available()` replacing `windows_available()`).  Communication with
  the client uses RPyC over X2Go, with `x2gobroker` support and GNU/Linux
  clients.
- Wx: X2Go client `x2goclient.py` with new options, zenity dialogs, automated
  client upgrades and Windows support.
- Crypto administration form (adding crypto users, changing passwords).
- **Incompatible:** Output specifications are less dependent on resolvers
  (`pytis.output.Formatter` takes the resolver as the first argument,
  `data_table()` takes a view and data objects).
- New `PrintSpecification.style`, `lcg.Content` in output markup.
- New data types `LocalDateTime` and `LocalTime`, argument `without_timezone`
  of date and time types, type cloning works for more types.
- gensqlalchemy: materialized views, `EXCLUDE` constraints, check constraints
  defined by a method, better upgrades of defaults and indexes.
- New tool `tools/dbdefscheck` checking form specifications against database
  definitions.
- Web: Dynamic `EditableBrowseForm` with row insertion and deletion.
- Web: Query fields support runtime dependencies and application defined
  layouts, profiles and filter sets are implemented as query fields.
- Web: Inline editing of table cells in browse forms.
- Web: Form field validation moved from Wiking into `pytis.web`, database
  errors displayed in edit forms.
- Web: CKEditor improvements.

### 2013
- Wx: **Incompatible:** `argument_provider` is called consistently in wx and
  web forms: without `query_fields` with no arguments, with `query_fields`
  with a `PresentedRow` of the query field values.
- Wx: Query fields: the panel can be moved and minimized, the table function
  is called after the query fields are submitted, query fields work in side
  forms and aggregation forms, `query_fields` may be a method.  New
  specification argument `condition_provider`.
- Wx: Idle transactions are closed or rolled back, select transactions are
  read-only.  New configuration option `edit_form_timeout` closing an edit
  form after a period of inactivity.
- Wx: Access rights of codebook fields are checked before running insert
  forms.
- Wx: Basic support for wx 2.9 and macOS.
- Wx: Remote client API: new functions `select_directory`, `select_file` and
  `open_file` in `pytis.windows`, communication works also with X2Go.
- Internationalization works for wx applications.  Translations are split into
  domains (`pytis-wx`, `pytis-data`, `pytis-defs`, `pytis-web`), the path may
  be set by `PYTIS_TRANSLATION_PATH`.
- Initial support for menu translations in DMP.
- Data types are cloned in specifications.  Passing data type arguments
  directly to `Field` is deprecated, use `type` with a type instance (converted
  by `tools/convert-field-type-specifications.py`).
- New helpers for field property changes in specifications, codebooks derived
  from database references, presentation specifications related to
  gensqlalchemy specifications.
- New field specification attribute `visible`.
- Support for PostgreSQL range types, `Numeric` mapped to `pytis.data.Float`,
  `DateTime` with microseconds.
- gensqlalchemy: functions and views as return types, overloaded and
  aggregate functions, functional and unique indexes, `InsertFromSelect`.
- gensqlalchemy moved from `pytis.extensions` to `pytis.data`, Pytis database
  definitions converted to gensqlalchemy.
- Database upgrades: `gsql --upgrade` compares the specifications with the
  database and generates upgrade commands for tables, columns, indexes,
  constraints, triggers and functions.  New `gsql` options.
- Emacs support for database specifications (`gensqlalchemy.el`), new tool
  `specinfo` (with `specinfo.el`).
- New database change logging (`LogTrigger`, `f_view_log`, log rotation), new
  utility `tools/dbrename.py`.
- Remote debugging support (`pytis.util.debug`).
- Web: **Incompatible:** Query fields replace `filter_fields`, use
  `query_fields` with `argument_provider` or `condition_provider`.
- Web: Editable browse forms (`EditableBrowseForm`), asynchronous profile
  selection, index search and sorting, asynchronous tooltips
  (`UriType.TOOLTIP`).  Web form CSS and CKEditor style sheets moved from
  Wiking to Pytis, `BooleanField` renamed to `CheckboxField`.
- Web: CKEditor 4.1 with table editing, figure captions, definition lists and
  index items.

### 2012
- Released 1.2.0 (2012-03-20) and 1.2.1 (2012-03-30).
- Wx: New help browser based on the embedded WebKit browser replacing the wx
  help controller.  Help is stored in the database, managed through DMP
  (specifications, fields, bindings, actions, profiles, menu items) and
  access is limited by DMP rights.  Pytis help moved into the repository as
  text files, help classes moved to the new module `pytis.help`.
- Wx: Attachments (images and other files) in structured text fields through
  a new dialog.  Attachments are handled by the new `AttachmentStorage` API
  (`FileAttachmentStorage`, `HttpAttachmentStorage`, `DbAttachmentStorage`),
  new `Field` argument `attachments_directory`.
- Wx: Sensitive data support: new `tools/crypto` utility managing encryption
  keys, crypto password dialogs, encrypted columns (also binary ones).
- Wx: `query_fields` in `ViewSpec`: a query panel passing its values to
  `argument_provider` (table functions).
- Wx: `ActionContext.SELECTION` uses the current row when no selection is
  active, the selection can be cleared from the context menu.
- Wx: Files and binary field values can be opened as local files (also on
  remote Windows workstations) and saved with a default file name.  New
  Windows remote service commands `version`, `run_python` and `restart`.
- Wx: Dynamically changing enumerations in `ListBoxField` and `ChoiceField`,
  `Field` arguments `inline_display` and `inline_referer`.
- Wx: Side forms of a multiform can be closed and reopened, their order is
  saved, `wx.aui.AuiNotebook` replaced `wx.Notebook`.  Form profiles may have
  a `description`.
- Wx: Login, password and `run_form` dialogs replaced by `InputForm`, new
  dialog choosing the default printer, configuration option
  `rpc_remote_view`.
- Wx: New command reloading all specifications.
- Codebooks can be printed in custom print templates, new configuration option
  `output_row_limit`.
- New class `Enumeration` for code based enumerations.
- New data types `ISODateTime`, `Name`, `DoublePrecision`, `SmallInteger`,
  `LargeSerial` and `Serial`.
- Access rights processing reworked (column rights computed in DMP),
  `tools/dmp` can remove rights and exclude columns.
- Transactions use repeatable read instead of serializable isolation, lost
  database connections are recovered when starting a transaction.
- New `gensqlalchemy` module (`pytis.extensions.gensqlalchemy`) defining
  database objects as Python classes on top of SQLAlchemy, the `gsql.py`
  script generating SQL, automatic conversion of `gensql` specifications,
  Emacs helpers `gensqlalchemy.el` and `dump-compare.el`.  Pytis database
  specifications converted (`pytis.dbdefs`).
- `ViewSpec` argument `referer`.
- Web: Row actions as a popup menu (`popup_actions` of `ListLayout`).
- Web: HTML fields use CKEditor with Pytis dialogs for images, video, audio
  and other attachments, MathML and LCG exercises.
- Web: Asynchronous loading of web forms, time zone conversion, textual
  codebook fields.
- Web: Pytis CMS image attachments (`PYTIS_CMS_ATTACHMENTS_STORAGE`).

### 2011
- Released 1.1.1 (2011-01-17).
- Wx: Form profiles replace the saved filters and form state.  A profile
  bundles the filter, sorting, grouping, columns and their widths, folding
  and aggregations, is stored in the database and selected in the form
  toolbar.  Predefined profiles are defined by `Profile` and `Profiles` (the
  `profiles` argument of `ViewSpec`).  `tools/config-updater.py` and
  `tools/form-profile-validator.py` convert and validate the stored data.
  **Incompatible:** `initial_folding` renamed to `folding`, the deprecated
  `conditions` argument is no longer supported.
- Wx: User defined aggregated views, saved and managed through the UI or
  defined in the specification (`AggregatedView`).
- Wx: The built-in HTML viewer was replaced by an embedded WebKit browser.
  Forms may display web content in side forms (`Binding`), new configuration
  option `http_proxy`.
- Wx: Editor of structured text fields with a toolbar, search and replace,
  preview and PDF export.  **Incompatible:** The data types `StructuredText`
  and `SimpleFormattedText` were removed in favor of the field attribute
  `text_format`.
- Wx: New form class `InputForm`, new argument `set_values` of `EditForm`, new
  directory selection dialog.
- Wx: Optional slider in number fields, `minimum` and `maximum` of `Integer`
  and `Float`.
- Wx: The current grid row is marked by a rectangle, layout items may be
  functions.
- Wx: Context menu `IN` and `NOT IN` filters for all links.
- Wx: Lengthy form starts, sorting, filtering and profile changes may be
  interrupted (`stop_check` argument of `select`), side forms are initialized
  lazily.
- Wx: Clipboard handling reworked.
- Wx: New remote Windows services (`pytis.windows`) for Pytis running under
  X2Go/NX: file export, launching files and URLs on the client, clipboard
  access, remote upgrade.  New configuration option
  `rpc_communication_enabled`.
- Wx: Logging of user actions into the database.
- Python 2.6 required, `datetime` instead of `mx.DateTime`, unicode strings
  throughout, Pyro remote calls dropped.  **Incompatible:** Applications must
  be converted to unicode strings.
- Printing reimplemented on top of LCG and ReportLab (PDF), the Lout formatter
  was removed.  Print specifications are defined by `PrintSpecification` and
  `PrintAction`, print rights are integrated into DMP, users may edit their
  print templates stored in the database.
- The specification resolver was rewritten to work on Python modules, Pytis
  built-in specifications moved to `pytis.defs`.  **Incompatible:**
  Specifications no longer receive the resolver as an argument.
- `dmp` reorganized with new commands `add-member`, `copy-rights`,
  `rename-specification`, `convert-system-rights` and `ls`.
- New data type `Array`, encrypted database columns (`crypto_names`),
  `TimeInterval` for the `interval` type.
- New data operators `OpFunction` and `ANY_OF`, shorthand functions for
  `Value` creation (`sval()` etc.), `RawCondition` removed.
- Web: Form profiles in `BrowseForm`, user editable filter fields, table
  function arguments through `filter_fields`, runtime filters for all
  filtered fields.
- Web: Row action buttons, forms in `ListView` items, styling of web form
  buttons and field labels, busy cursor during AJAX updates.
- Web: Depends on LCG 0.5.1.

### 2010 (since 1.1.0)
- Wx: Workarounds of wx crashes when leaving forms (new command
  `SAFE_LEAVE_FORM`) and of the missing row crash in list forms.
- Wx: Computed and default values work in `ListField`.
- Fixed `fetchone` to always use the transaction of the select.
- New conditional operator `FunctionCondition`.
- Web: `simplejson` is not required in Python versions including `json`.

## 1.1.0 (2010-11-22)
- Solved major problems for running the fat client with wx 2.8.
- Several fixes of display and AJAX handling in web forms.
- Common DMP library.
- Dual aggregation forms for the fat client.
- Asynchronous row counting in wx forms.
- Support for time interval values.
- Several gensql improvements and fixes.
- Added support for ARIA properties `aria-required` and `aria-described-by`
  in web forms.
- Added support for multiple filters in web forms.
- Cache codebook display values in web forms.
- Form statistics (database update needed!) and new configuration option
  `form_statistics`.
- Support for setting search_path in PostgreSQL and new configuration option
  `dbschemas`.
- Many bug fixes and other minor improvements.

## 1.0.0 (2010-01-21)
- First official release.
