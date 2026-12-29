Help writing rules
==================

The help of a Pytis application is generated from its specifications by
`pytis.help`.  It is displayed in the help browser of the application (F1,
Ctrl-F1) and exported to Markdown by `python -m pytis.help markdown` as a
source for an AI assistant answering the users' questions.  Both outputs come
from the same content, so the texts are written once, in the specifications.

The rules apply to Pytis and to the applications.  The applications add
their own terminology and rules (such as `doc/napoveda.md` in SPVC).

**Audiences**

- *Users* read the help in the application and ask the AI.  The texts in the
  specifications of the user interface (`defs/`) are written for them.
- *Developers and data analysts* read the documentation of the database
  objects (`dbdefs/`) and of the code.  Internal details belong there, not to
  the user help.

**Where to write what**

| Place | Content |
|-------|---------|
| Docstring of the specification | Description of the view.  The first paragraph is a brief summary (what the view shows and what it is for), the following paragraphs the detailed description (how to work with it, processes, relations to other views). |
| `Field(descr=...)` | Meaning of the field and how to fill it in.  The tooltip displays the beginning of the text formatted as plain text (about 20 lines), the whole text is displayed by the field help dialog (click on the help icon or `Shift-F1`), so the beginning should be understandable alone. |
| Docstring of a computer function | What the computer of a field property does, in the user's terms: how the value is computed (`computer`), when the field can be edited (`editable`), when it is displayed (`visible`), which codebook values are offered (`runtime_filter`, `runtime_arguments`) and what the check verifies (`check`).  The field help displays each description as a paragraph with a label of the property ("Computation:", "Availability:" etc., "Source:" for a `CbComputer`) in the details of the field, which are collapsed under the description on the help page and not displayed by the tooltip. |
| Docstring of the action handler or `Action(descr=...)` | What the action does, its conditions and consequences.  The docstring of the function `enabled` describes when the action is available ("Availability:" in the details of the action). |
| `MenuItem(help=...)` or the docstring of the procedure run by the menu item | What the menu item does.  The help of an item opening a view is the help of the view. |
| Docstrings of the record checks (`check` of the specification) | What the check of the whole record verifies.  The help page lists the descriptions in the chapter "Record checks", the checks without a description are left out. |
| Docstrings of the other field functions and `help()` of conditions | Which codebook records are offered (`validity_condition`, "Selection restriction:"), what the entered value must satisfy (`constraints` of the data type) and how it is adjusted (`post_process`, both in "Constraints:") and the default value (`default`, "Default value:").  The functions and conditions without a description are left out. |
| `StyleRule(descr=...)` | When the style of a row (`row_styles`) or a field (`Field(style=...)`) is used, in the user's terms ("The worker is retired.").  The help lists the rules of a view ("Row highlighting") and of a field ("Highlighting:") with the description of the look of their styles.  Without it, the help of the condition is used, a simple condition given as an operator is described automatically, otherwise the description of the style. |
| `Style(label=..., descr=...)` | The name and the meaning of a style shared by the application (`Application.styles()`), such as "Inactive".  The help lists these styles on the page "Highlighting" and the rules using them show their label. |
| `Profile(descr=...)` | Which records the profile shows and when to use it.  A simple filter is described automatically ("Filter:" in the details of the profile), a complex filter may be described by `help()` of the condition. |
| `Binding(descr=...)` | What the side form shows in relation to the main form. |
| Docstrings of the binding functions | Which records the side form shows (`condition`, `arguments`), what is prefilled in its new records (`prefill`) and when it is available (`enabled`). |
| `Link(descr=...)` | Why the record opened by the link from the context menu of a field is related to the field. |
| Topics (`help/*.txt`) | The chapters of the application help: typically agendas (processes spanning several views), but also the automation running in the background, the overall concepts of the application etc., see Topics below. |
| Encryption areas | The meaning of the area of the encrypted fields (`Field(crypto_name=...)`) is the description of the area in the codebook `crypto.CryptoAreas` in the database, edited in the application.  It is displayed by the tooltip of the label "encrypted" of a field. |
| Database objects | Docstrings of tables, views and functions and `doc` of columns: developer documentation of the data model.  For backwards compatibility, `doc` of a column is still used as `descr` of the fields without their own (also through database views), so applications which used it for user descriptions keep them.  Such texts may be moved to `descr` gradually, new user descriptions are written to `descr`. |

The description of a view is written as the docstring of the specification,
the description of a function passed to a specification (a computer, an
action handler, a binding function) as the docstring of the function (a
function passed to a field property is wrapped by `computer()`
automatically, which takes over its docstring).  The decorator `help()`
defines the text instead of the docstring where the text must be
translatable (`_("...")`) in applications supporting several languages, as
docstrings are not translated, or where the author wants to keep developer
documentation in the docstring:

    @pp.help(_("Only the contracts of the selected client are offered."))
    def _contract_filter(self, row, client):
        """Return the condition of the contracts of given client."""
        return pd.EQ('client', pd.ival(client))

A condition (`pd.Operator`) has no docstring, so its description is only
given by `help()`, with the condition passed as the second argument or to
the returned decorator.  The second argument also describes a function in
the place where it is used, such as a method shared by several fields,
which then has a description specific to each field (the function itself
is not modified):

    validity_condition=pp.help(_("Only the persons not cancelled are offered."),
                               pd.EQ('cancelled', pd.dval(None))),
    style=pp.help(_("Negative amounts are red."), self._style),

Conditions described automatically contain the values known when the
specification is loaded.  A value which depends on the user or on the
current time would be misleading ("has the value TCE"), so it is described
by `help()` too.  The rest of the condition is still described
automatically:

    filter=pd.EQ('author', pp.help(_("the current user"), pd.sval(user))),

The text becomes a part of the sentence ("the field Author has the value
*the current user*"), so it starts with a lowercase letter and has no final
period.

The style of a row or a field is preferably given by a sequence of style
rules (`StyleRule`, typically created by `Style.when()`) rather than by a
function, as the help lists all the variants of the style with their
meaning, while a function is described only as a whole.  The conditions of
the rules given as operators are evaluated in Python and the simple ones
are described automatically:

    def row_styles(self):
        return (
            self._STYLE_INACTIVE.when(pd.NE('cancelled', pd.dval(None)),
                                      descr=_("The worker is retired.")),
            self._STYLE_RED.when(pd.LT('balance', pd.fval(0))),
        )

Otherwise internal notes for developers go to `#` comments, not to the
docstring.  A computer may also be given its description explicitly as
`computer(function, descr=...)`.  The specification attribute `help` is an
older way to define a translatable description of a view, still supported
for backwards compatibility.

The values of an enumeration have no descriptions of their own (the help
lists their labels), so their meaning is explained in `descr` of the field
where the labels are not clear, typically by an itemized list.

The query fields (`query_fields`) are described by the same means as the
form fields.  The help page of the view lists them in the chapter "Query
fields", so `descr` says how the value influences the displayed data ("The
balances are calculated to the end of this day.").

Unlike the attribute `help`, the docstring and the decorator are not
inherited, so a derived specification has no description unless it defines
its own.  A variant which doesn't differ for the user takes over the
docstring of its base explicitly (`__doc__ = Base.__doc__`).

**Example**

A view using the most common possibilities.  The comments only explain the
example, they are not a part of the help:

    class Invoices(Specification):
        """Issued invoices and their payments.

        A paid invoice can not be changed.  Payments are matched
        automatically by the variable symbol.

        >> .warning
        Check the bank account of the client before issuing the invoice.
        <<

        """
        public = True
        title = _("Invoices")

        def fields(self):
            return (
                Field('number', _("Number"), type=pd.String()),
                Field('state', _("State"), type=pd.String(), enumerator=InvoiceState,
                      # The meaning of the values, which is not clear from their labels.
                      descr=_("The state of the invoice processing:\n\n"
                              " * Open: waits for the payment.\n"
                              " * Closed: paid or cancelled, see `actions.cancel`.")),
                Field('price', _("Price"), type=pd.Float(precision=2)),
                Field('vat', _("VAT"), type=pd.Float(precision=2)),
                Field('total', _("Total"), type=pd.Float(precision=2),
                      computer=computer(self._total),
                      descr=_("The amount to be paid by the client.")),
            )

        def _total(self, row, price, vat):
            """The sum of `price` and `vat`."""  # "Computation:"
            return (price or 0) + (vat or 0)

        def _cancel(self, row):
            """Cancels the invoice.  The client is not notified."""

        def _can_cancel(self, row):
            """Only for open invoices."""  # "Availability:"
            return row['state'].value() == 'open'

        def actions(self):
            return (
                Action('cancel', _("Cancel"), self._cancel, enabled=self._can_cancel),
            )

        def profiles(self):
            return (
                # The filter is described automatically.
                Profile('open', _("Open"), filter=pd.EQ('state', pd.sval('open')),
                        descr=_("Use it to check the payments expected.")),
            )

        def row_styles(self):
            return (
                Style(foreground='#a00000').when(
                    pd.GT('total', pd.fval(100000.0)),
                    descr=_("The invoice must be approved by the director.")),
            )

        def check(self, row, price, vat):
            """VAT must not be higher than the price."""  # "Record checks"
            if (vat or 0) > (price or 0):
                return 'vat', _("VAT is higher than the price.")

**Topics**

The topics are the general chapters of the application help, each a file
of LCG structured text `help/NAME.txt` next to the configuration file of
the application (the directory of the screenshots).  The name starts with
a letter and may contain letters, digits, underscores and hyphens (such as
`bank-statements`), the files starting with `_` are ignored.  Typically, a
topic describes an agenda, a whole of views the users work with together
(such as the processing of bank statements): the processes spanning the
views, the automation running in the background and the concepts.  But a
topic may also describe the concepts of the whole application, the
background processing, the terms etc.  The title is the first heading of
the file (`= Title =`).  An agenda may start as a plain list of its views
and grow into a continuous text later.

A topic refers to the views it describes by references to the views
(`` `Module.Name` ``).  The references to their fields, actions etc.
don't count.  A view may be described by several topics.  The help
browser displays the topics directly under the application help,
followed by the application menu, the help page of a view links the
topics describing it ("Related topics").

The file `help/index.txt` is the introduction of the application help
(its page has the title of the application help, so the index starts by
no heading).  It refers to the topics by their names (`` `NAME` ``, the
topics refer to each other the same way) and the references determine
the order of the topics.  Without the index, the topics are ordered
alphabetically.  The command `references` (see Export) reports the views
of the menu described by no topic and the topics missing in the index.

A long topic may be divided into subtopics.  It is then a subdirectory
`help/NAME/`, where `index.txt` is the text of the topic (with its heading)
and refers to the subtopics, the other `*.txt` files, the same way.  The
names must be unique in the whole help, so a subtopic is referred just by
its name.  The Pytis user guide is written this way.

The application help directory is `help/` next to the configuration file.
Another one may be given by the configuration option `help_dir`.

The directory `help/` of Pytis itself contains:

- `help/pytis/`: the Pytis user guide, its texts (read the same way as the
  topics, its `index.txt` starts by a heading), images (`img/`) and their
  recipes (`screenshots.py`).  Applications read its copy in the assets of the
  package, so a change of the guide appears in them after `make assets`.
- `help/demo/`: the application help directory of Pytis Demo.  As its
  `config.py` is usually in the root of Pytis, it must contain:

      help_dir = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'help', 'demo')

  When Pytis is installed from a package, the directory is a part of it,
  including the index for searching (created by `make build`):

      help_dir = os.path.join(os.path.dirname(pytis.__file__), 'assets', 'help', 'demo')

- `help/html/`, `help/md/` etc.: the output of `make help` (see Export),
  not tracked by git.

**What not to write**

The help generator adds the following information automatically, so it is
not repeated in the texts:

- the kind of the value of a field (text, number, amount, date, yes/no
  etc.), as given by the type of the field or of its data column,
- the constraints of the value entered by the user given by the data type
  (the length of a text, the range and the decimal places of a number,
  a value unique in the whole view), the characters allowed by `filter`
  and the case conversion by `post_process`,
- the view of the rows edited within the record (`nested_rows`) or their
  columns with `descr` when they belong to no view, and the lowest and
  highest number of the rows,
- the maximal size of a file, the files offered for selection
  (`filename_extensions`) and the file types allowed by
  `pytis.extensions.mime_type_constraint()`,
- a constant default value and that the value is not taken over to a copy
  of the record (`nocopy`),
- simple validity conditions of a codebook (`validity_column` and the
  comparisons of codebook columns with constants in `validity_condition`),
- the look of the styles of the style rules (colors, bold etc., displayed
  also by a sample with the codes of the colors in its tooltip in the
  help browser and in HTML and with the codes in the text in Markdown) and
  the simple conditions of the rules given as operators,
- the simple filters of profiles (comparisons of the fields with constants),
- the codebook of a field and links to the related views, with the fields
  by which the records are related,
- which records a side form shows according to its binding column,
- the purpose of the panel with the query fields, whether their values are
  applied immediately or by a button and the link to the user guide,
- the source of the values taken over from another view (`CbComputer`),
- the meaning of the labels of a field ("mandatory", "computed",
  "encrypted" etc.), explained by their tooltips and by the page "Field
  Labels" of the Pytis user guide,
- the area of an encrypted field,
- that a field is mandatory or can not be edited at all (`editable=False`)
  or only when inserting a record (`editable=pp.once`),
- the fields a computer depends on, when it has no description (the
  description names them where it matters),
- the values of fixed enumerations (their labels),
- the access rights to the view and its actions.

The general work with forms (filtering, sorting, searching, editing,
exporting, profiles, side forms) is described in the Pytis user guide.  The
application help only refers to it, see the terminology below.

**Style**

- Write for the user: no names of tables, columns, specifications,
  database roles or functions.  Views, fields, actions, profiles and side
  forms are referred to by references (see below), which display their
  titles and labels.
- Write the purpose and meaning, not the implementation.  The user wants to
  know what a value means and where it comes from, not how the code works.
- Write short simple sentences and structure longer texts by lists and
  sections.  Do not repeat the same information in several places, write it
  once and refer to it.
- Keep the terms consistent with the terminology below and with the
  terminology of the application.  When the existing texts (labels, titles,
  messages) use different terms for the same thing, unify them.
- Fix typos, grammar and terminology in every text touched while documenting
  (help, labels, titles, messages).  Mind the column width when changing a
  column label: the label should not get substantially longer than the
  column.
- Czech texts use the Czech quotation marks („…“, U+201E and U+201C), no
  semicolon and no long dash (—), as recommended for Czech.

**Markup**

The texts use the LCG structured text.  Only these texts are parsed.  The
values in the texts generated by Pytis (such as the labels of an enumeration)
are displayed as they are.  The most important constructs:

- sections `= Title =`, `== Subtitle ==` (the chapters of the help of a
  view are followed by the generated chapters, such as "Form fields", at
  the same level and the table of contents at the top covers both),
- itemized lists ` * item`, numbered lists ` 1. item`,
- emphasis `*bold*`, `/italic/`, `=code=`,
- links to the Pytis user guide `[help:pytis/filtering filtrování]`,
- references to views, fields, actions, profiles and side forms
  `` `Module.Name` `` (see below),
- semantic blocks displayed in a frame and exported as alerts:

      >> .tip
      Text of the tip.
      <<

  The available kinds are `note` (supplementary information), `tip`
  (practical advice), `warning` (risk of a mistake or data loss), `caution`
  (irreversible operations) and `example` (a concrete example of use).
  What is only important to know belongs to the ordinary text or a note.
- screenshots `[filter-dialog.png Description of the image]` (see below).

**References**

Views, fields, actions, profiles and side forms are referred to by
references in backticks.  The help generator replaces each reference by the
current title of the view or the label of the field (a link to its help in
the exported help), so the text never shows technical names and stays
correct when the title changes.  Outside the help (tooltips, menu item
help) the reference is displayed as the plain title in quotation marks.
A reference to a nonexistent object is an error of the help export.

| Reference | Refers to |
|-----------|-----------|
| `` `Module.Name` `` | the view (specification) |
| `` `field_id` `` | a field of the current view |
| `` `Module.Name.field_id` `` | a field of another view |
| `` `query_fields.field_id` `` | a query field of the current view (a single name always refers to a form field) |
| `` `actions.action_id` ``, `` `profiles.profile_id` ``, `` `bindings.binding_id` `` | an action, a profile or a side form of the current view |
| `` `Module.Name.actions.action_id` `` (and so on) | an action, a profile or a side form of another view |
| `` `NAME` `` | a topic (in the topics, see above) |

The kind of the reference is given by the number of its parts after the
name of the specification: one part is a field, two parts a kind
(`query_fields`, `actions`, `profiles`, `bindings`) and an identifier.  A relative reference
is resolved within the current view first, the name of a specification is
tried only when that fails.  The parts are separated by dots, the reference
starts with a letter or an underscore and may further contain letters,
digits, underscores and hyphens, so the identifiers of actions, profiles and
side forms with hyphens are referred to as they are
(`` `profiles.paid-late` ``).

The text displayed instead of the title follows the target after a space,
for example where the title must be declined in Czech or shortened:
`` `UctoVypisy.Vypis ve výpisech` ``, `` `datum datem splatnosti` ``.  Use
it only when the title doesn't fit the sentence.  The command
`python -m pytis.help --config CONFIG references` lists the custom texts
together with the current titles, so that they can be checked (by AI or by
hand) whether they still correspond, and reports the invalid references
(the export reports them too).

Backticks thus always denote a reference in the help texts.  Literal values
(what the user types) are written in quotation marks or as `=code=`.

**Screenshots**

The screenshots are never taken by hand.  Each image has a recipe in a
Python file (`help/pytis/screenshots.py` for the Pytis user guide, taken in
Pytis Demo), a function decorated by `pytis.help.screenshots.screenshot` which
opens the forms and dialogs through `pytis.api.app` and captures the result.
The images are regenerated by running the application with the option
`--screenshots=all` of `pytis.run` (`--screenshots=a.png,b.png` takes only
the given ones).  They are taken on Linux in a virtual X server (Xvfb) with
the light GTK theme, so that they don't depend on the desktop of whoever
takes them:

    GTK_THEME=Adwaita:light xvfb-run -a -s '-screen 0 1600x1200x24' \
        python -m pytis.run --config=config.py --screenshots=all

The screenshots of the Pytis user guide need also `--help-dir=help/pytis`.

The recipes are read from `screenshots.py` in the application help directory
and the images go to its subdirectory `img`, where the help finds them by
name.
A recipe is added together with the reference to
the image in the help text.  Images used by no help text are removed with
their recipes.  The export reports missing images as warnings.  A change
of the look of the user interface is checked against the screenshots and
the screenshots showing it are regenerated in the same commit.

**Export**

The help is exported by `python -m pytis.help`, run in the same
environment and the same way as the application (with its `PYTHONPATH`
and `PYTIS_TRANSLATION_PATH`), as it runs the application without showing
any windows and connects to its database.  The export into Markdown
requires Python 3.  For Pytis Demo, `make help` in the Pytis directory runs
all the exports with the proper environment (see `Makefile` for the
particular targets).  It needs the build tools of Pytis in the current
environment and reports those missing.  Other applications only need Pytis
installed from a package and their configuration file.  The language of the
output is given by `--lang`, the language of the environment is used by
default.

    python -m pytis.help --config=config.py markdown DIRECTORY [--spec NAME] [--topic NAME] [--lang LANG]
    python -m pytis.help --config=config.py references [--spec NAME] [--topic NAME] [--all]
    python -m pytis.help --config=config.py html DIRECTORY [--all] [--lang LANG]
    python -m pytis.help --config=config.py dump FILE [--spec NAME] [--topic NAME] [--lang LANG]
    python -m pytis.help --config=config.py diff OLD NEW OUTPUT [--lang LANG]
    python -m pytis.help --config=config.py coverage [--spec NAME] [--topic NAME] [--list]
    python -m pytis.help --config=config.py index [--lang LANG] [--allow-missing NAME]

- `markdown` exports the help into Markdown files in the given directory.
  `--spec` exports only the pages of given specifications, `--topic` only
  the pages of given topics, of their views and of the views directly
  related to them (both may be repeated and combined).
- `references` checks the references, see above, and the completeness of
  the topics.  `--spec` and `--topic` limit the check the same way as
  the export (the completeness of the topics is then not checked).
- `html` exports the whole help into static HTML files in the given
  directory, as displayed by the help browser of the application (the
  same menu, pages and look), to be browsed by any web browser without
  running the application.  `index.html` is the application help.  The
  pages are those of the menu of the help browser of the user running the
  export and the pages linked from them, the resources (style sheets,
  scripts and images) are in `_resources/`.  Links opening forms work only
  in the application, so they are exported without the target.  With
  `--all` the export covers the same pages as `markdown` (see below),
  regardless of the user running it, and keeps the look of the help
  browser.  The field above the menu searches in the exported pages by
  the same rules as the help browser and works also in files opened from
  a local disk.  The searched texts are a part of the export
  (`_resources/scripts/search-index.js`), so the command `index` is not
  needed.  The rules are implemented twice, in `pytis/help/search.py` and
  `javascript/pytis-help-search.js`, and must be changed together.
- `dump` saves the help texts to a JSON file: the help of the views, the
  descriptions of fields (including the generated details, such as the
  descriptions of computers), record checks, profiles, actions and side
  forms and the topics, in the form in which they are written (with
  references unresolved).  It needs no database,
  only the specifications, so it is cheap to run for another version of
  the application.  Without `--spec` and `--topic` it covers all topics
  and all public specifications.
- `diff` writes an HTML page with a table of the texts changed between
  two dumps, the original and the new text side by side with the changes
  marked by color.  The same change of a text in several specifications
  (typically inherited from a common base class) forms one row.
- `coverage` prints how many views, fields, profiles, actions and side
  forms have no description, in total and by the view, starting by the
  views with the most missing descriptions.  `--list` prints also the
  particular parts.  Only the descriptions written by the author count,
  not the generated details, and fields without a label are left out.  It
  needs no database, as `dump`.  A missing description is not necessarily
  a mistake, many fields are clear from their label and the generated
  details.
- `index` creates the index for searching in the help
  (`help/search-index.LANG.json`, not to be added to the repository).  The
  help browser only offers the searching when the index corresponds to the
  current sources of the application and Pytis (except for tests and the
  user interface in `pytis/form`), so the command belongs to their
  deployment.  The language must be the one in which the application
  runs.  Applications whose specifications don't read the database when
  they are loaded may create the index without `--config`, giving the
  specifications by `--module` and the application help directory by
  `--help-dir` (see `make demo-help-index` creating the index of Pytis Demo
  for the package).  The specifications which can not be loaded are
  reported and the exit status is nonzero, but the index of the others is
  saved.  Known errors waiting for a fix may be allowed by
  `--allow-missing` (preferably in a versioned file, such as `Makefile`,
  with a reference to the description of the problem).  The option must be
  removed when the specification is fixed, the command fails otherwise.

`dump` and `diff` are the recommended way of reviewing the help texts
written or completed by AI.  The texts are spread over many
specifications, docstrings and computers, so the diff of the sources is
hard to read, while the table shows each changed text as the user sees it
(with its label and the generated details, such as the descriptions of
computers), once even when inherited by many views.  The reviewer checks
that the texts are true (they correspond to the behavior of the
application), that the existing texts were not reworded without a reason
and that the labels and texts follow the rules above.  Dump the texts of
the commit preceding the changes (exported by `git archive COMMIT | tar
-x -C DIR`, with `config.py` copied there) and of the working tree:

    git archive HEAD | tar -x -C /tmp/old
    cp config.py /tmp/old/
    (cd /tmp/old && python -m pytis.help --config=config.py dump /tmp/old.json)
    python -m pytis.help --config=config.py dump /tmp/new.json
    python -m pytis.help --config=config.py diff /tmp/old.json /tmp/new.json /tmp/diff.html

Both dumps must be made by the same version of Pytis, otherwise the
changes of the generated texts appear as changes too.  Dumping the
specifications from a different directory (`/tmp/old`) requires its
modules to be found before those of the working tree (`PYTHONPATH`
relative to the current directory, such as `lib`).

The exported directory contains `index.md` (the introduction of the
application help from `help/index.txt` or the list of topics, followed
by the application menu with links to the help pages of the
specifications), `topic/` (the pages of the topics),
`spec/` (a page for each specification with its description, fields,
profiles, actions, side forms and access rights), `pytis/` (the Pytis user
guide) and `img/` (images).
The links between the pages are relative, so the directory may be moved
or handed over to an AI as a whole.  The existing files are overwritten,
but no files are removed, so a clean export needs an empty directory.

The Markdown export (and `html --all`) covers all specifications
reachable from the menu returned by
`pytis.presentation.Application.help_menu()` (the union of the menus of
all user roles in applications where they differ) together with their
side forms, codebooks and links, regardless of the access rights of the
user running the export.  Both `markdown` and `references` exit with a
nonzero status when invalid references are found, `html` when some of the
linked pages are not found.  The complete exports (`markdown` and `html
--all`) also report the views whose data object is not available
(such as a missing database table) and exit with a nonzero status, as the
help of their fields lacks the information given by the data types
(mandatory fields, value types and constraints).

**Terminology of the user interface**

The application help refers to the operations of the user interface by the
following terms (in Czech, as the Pytis user guide is in Czech).  The
keyboard shortcut is given at the first mention of the operation on the
page, as it identifies the operation unambiguously.

| Term | Usage |
|------|-------|
| náhled | Tabular view of records opened from the menu, also the specification as a whole ("náhled „Výpisy“"). |
| formulář | The window in which the records are displayed or edited (řádkový, editační, náhledový, duální formulář). |
| záznam, řádek | A record of a view, "řádek" only when the table display matters. |
| políčko | A value of a record.  "Sloupec" only when the table display matters (sorting, filtering, column width). |
| vedlejší formulář | The form below the main form showing records related to the current record ("vedlejší formulář „Položky výpisu“"). |
| číselník | A view from which the value of a field is selected. |
| profil | A predefined set of filtering, sorting and columns of a view ("profil „Nedořešené výpisy“"). |
| akce | An application operation in the context menu of a row.  At the first mention on a page: "akce „X“ v kontextovém menu řádku (pravé tlačítko myši)", then just "akce „X“". |
| „Nový záznam“ (F6) | Insertion of a new record.  When the view offers more ways of insertion, the choice is named: "„Nový záznam“ (F6), volba „X“". |
| „Kopírovat záznam“ (Ctrl-F6) | Insertion of a new record as a copy of the current one. |
| „Upravit záznam“ (F5) | Editing of the current record. |
| „Smazat záznam“ (F8) | Deletion of the current record. |
| „Filtrovat“ (Ctrl-f), „Zrušit filtr“ (Ctrl-Shift-f) | Filtering of the records. |
| „Řadit“ (F4) | Sorting of the records. |
| „Hledat“ (F3) | Searching for a record. |
| „Exportovat do souboru“ (Ctrl-e) | Export of the records. |
| „Nápověda k aktuálnímu formuláři“ (Ctrl-F1) | Help page of the current view. |
