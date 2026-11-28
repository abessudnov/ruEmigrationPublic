// paper-layout.typ
//
// GUIDE FOR READERS
//
// Why this file exists
//   The page design of the PDF comes from the "preprint" extension
//   (_extensions/mvuorre/preprint). This file holds the few adjustments the
//   paper needs on top of it: the space above headings, how tables and
//   captions are set, and where figures and tables are placed on the page
//   (the gap between paragraphs is set in _paper-format.yml). It is shared by the paper and
//   its appendix (both list it under "include-before-body" through
//   _paper-format.yml), so the two documents look the same.
//
// How to read Typst code
//   Typst is the typesetting program that makes the PDF (the role LaTeX used
//   to play). Lines starting with "//" are comments. Two kinds of command are
//   used below:
//     #set thing(option: value)   changes a default from here onwards, much
//                                 like options() or theme_set() in R;
//     #show thing: ...            says how every "thing" (a table, a caption,
//                                 a figure) is to be displayed.
//   Sizes: "pt" is a point; "em" is relative to the current font size.
//
// Why it is included at the start of the body, not in the header
//   Rules written here come after the template's own rules and therefore take
//   priority where the two disagree. They apply to everything from the first
//   section onwards and leave the title block alone.

// ---- space above headings ----

// The gap between paragraphs is set in _paper-format.yml ("spacing: 1.5em").
// The template gives headings a fixed 1em of space above, which is now less
// than the gap between two paragraphs, so a new section would look more
// closely tied to the text before it than two paragraphs of the same
// section are to each other. The rules below put more space above each
// heading: 2.4em above section headings ("2. Background"), 2em above
// subsection headings ("Measuring emigration") and 1.8em above the level
// below that. The space under a heading is left as the template sets it, so
// a heading stays close to the text it introduces.
// why "weak: true": weak space is dropped at the top of a page and does not
// add to the space the neighbouring blocks ask for (the largest wins), so
// the numbers above are the actual gaps.
#show heading.where(level: 1): it => { v(2.4em, weak: true); it }
#show heading.where(level: 2): it => { v(2em, weak: true); it }
#show heading.where(level: 3): it => { v(1.8em, weak: true); it }

// ---- tables ----

// No box around every cell. Typst draws a full grid by default; the only
// rule kept is the line under the column headings, which Quarto writes into
// each table itself. "inset" is the padding inside each cell.
#set table(stroke: none, inset: 6pt)

// Tables are set smaller than the body text (9pt against 12pt).
// why: the prediction table has eight columns with confidence intervals; at
// body size its cells wrap onto two or three lines.
#show table: set text(size: 9pt)

// Inside tables: single line spacing and no justification.
// "leading" is the gap between lines; 0.65em is Typst's single spacing (the
// body uses 1.5 times this, set by "linestretch: 1.5" in the YAML header).
// why not justified: in narrow columns, justification stretches the spaces
// between words.
#show table: set par(justify: false, leading: 0.65em)

// ---- captions of figures and tables ----

// Captions are single-spaced and slightly smaller than the body (10pt).
// why: the table captions carry long notes (ten lines and more); at one and
// a half spacing they would take a third of a page each.
// To set captions like the body text instead, delete the next two lines.
#show figure.caption: set text(size: 10pt)
#show figure.caption: set par(leading: 0.65em)

// Whether a caption goes above or below is not decided here: the YAML header
// sets "tbl-cap-location: bottom" (figures are below by default).

// ---- reference list ----

// The reference list is written by pandoc's citation step as one block with
// the label "refs", holding one small block per entry; "<refs>" below selects
// it. The wording of the entries is not touched here, only how they are set:
//   - a hanging indent (second and later lines of an entry are indented), so
//     that the author names stand out at the left margin;
//   - a little more space between entries (1.3em) than between the lines of
//     one entry (0.975em at one-and-a-half spacing).
// why: the template gives entries no indent and less space between entries
// than between lines, so one entry cannot be told from the next.
#show <refs>: set par(hanging-indent: 1.8em)
#show <refs>: set block(spacing: 1.3em)

// ---- placement of figures and tables on the page ----

// Not decided here, because the paper and the appendix differ:
//   - in the paper, figures and tables "float" to the top or bottom of a
//     page, so that a display which does not fit in what is left of a page
//     does not leave the rest of the page empty;
//   - in the appendix, which is mostly tables, each table stays where it is
//     written and long tables may run over a page break.
// Each document sets its own rule in a short block of Typst code at the top
// of its text (look for "{=typst}" in the .qmd files).

// ---- references to figures and tables ----

// A reference in the text to a figure or a table ("Figure 2", "Table C3") is
// a link to it in the PDF: clicking it jumps there. The template prints such
// references in black, so they do not look like links, while web addresses
// and links to sections are blue. The rule below prints them in the same
// blue. Delete it to have them in black again (they stay clickable).
#show ref: set text(fill: blue)
