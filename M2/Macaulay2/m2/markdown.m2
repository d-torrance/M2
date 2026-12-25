--  Copyright 2020 by Mahrud Sayrafi
-----------------------------------------------------------------------------
-- markdown output
-- See https://github.com/adam-p/markdown-here/wiki/Markdown-Cheatsheet
-- The known targets are:
--   * hover documentation from LanguageServer, mainly in VS Code (the
--     Macaulay2/vscode-macaulay2 extension) and Emacs with eglot.  VS Code
--     hovers don't support html: inline tags are removed, keeping their
--     text, and html blocks are removed entirely, though a blank line inside
--     one (e.g. in a PRE) ends it early, leaving the rest as text.  Links
--     need a scheme like https: or file:.  Eglot renders markdown with
--     markdown-mode's gfm-view-mode, which hides markup like emphasis, code
--     backticks, link targets, escapes, and kbd tags, but shows other html
--     tags and comments as is, along with the "\" of a hard line break.
--   * GitHub release notes, from M2/BUILD/mahrud/changelog-markdown.m2,
--     where GitHub's sanitizer strips most html besides e.g. kbd, samp, var,
--     sub, sup, and small, along with all classes
-- (LearnM2 used to generate Jekyll pages with markdown, but now uses html in
-- JSON files, so HEAD, TITLE, BODY, and DIV's class below are kramdown and
-- Jekyll leftovers.)  For comparison, see what pandoc, html2text,
-- markdownify, and turndown do with the same html.
-- TODO: avoid raw html, since neither editor renders it.  This is ongoing
-- work on the parse-markdown branch; these notes are a handoff for whoever
-- picks it up.
-- Done so far: MENU is written as markdown redoMENU x, and every TABLE of
-- TR rows of TD cells is written in markdown (see the comment above
-- markdown TABLE), including example tables, whose PRE cells become fenced
-- macaulay2 code blocks.  Raw html still comes from: LABEL, SMALL, SUB, and
-- SUP (the ":= html" group below), COMMENT, BR where "\" wouldn't work
-- (renderChildren), OL and ANCHOR when markdown can't express their
-- attributes, and TABLE with other contents (e.g. an empty one), which is
-- deliberately left unspecified and untested.
-- How decisions have been made: the main use case is hovers, so check what
-- VS Code and eglot will actually show (see above), and check what real
-- documentation contains (grep the packages) before handling a case.  Do
-- what pandoc's gfm writer does (pandoc -f html -t gfm) where it writes
-- markdown, but not where it falls back to html, since hovers drop that;
-- that's why tables with cells that don't fit on one line are written as
-- blocks.  Don't spend code or tests on inputs no one writes.
-- The plan, one commit per step:
--   1. drop SCRIPT, IFRAME, and COMMENT (e.g. "empty documentation body");
--      the setupRenderer default writes their contents as text now
--   2. separate blocks without their own methods (e.g. SCRIPT, IFRAME,
--      INDENT) from what's around them: markdown DIV{SCRIPT "foo()", "after"}
--      gives "foo()after" now.  Add HypertextParagraph and
--      HypertextContainer methods that write the children followed by a
--      blank line, like a DIV.  Also take LABEL out of the ":= html" group
--      below.  Inline types without methods (e.g. KBD, SAMP, VAR, BUTTON,
--      CDATA) already write their contents with the tag dropped, and INPUT
--      writes nothing (task list checkboxes are handled by LI).
--      Macaulay2/M2#4883 writes KBD, SAMP, and VAR as code spans, like TT,
--      against an older version of this file.
--   3. drop the kramdown and Jekyll leftovers: HEAD and TITLE give "", BODY
--      and HTML just write their children, DIV drops "{:.class}", which GFM
--      shows as text (e.g. "{:.waystouse}" in markdown help "sum"), and the
--      note below about the layout, excerpt, and Liquid raw tags goes
--   4. decide what to do with the other html fallbacks: OL with "reversed",
--      "type", or a "start" markdown can't use (maybe a list starting at 1),
--      and ANCHOR with attributes besides "href" and "title" (maybe drop
--      them)
--   5. if we decide to, write BR as two trailing spaces rather than "\",
--      which eglot shows, and maybe drop a BR at the end of a block rather
--      than writing "<br>", which eglot shows and VS Code drops (amend
--      "Write BR as a backslash line break in markdown")
--   6. decide what to do with SUB, SUP, and SMALL: GitHub renders their
--      html, but VS Code flattens x<sub>1</sub> to x1 and eglot shows the
--      tags; x_1 and x^2 might be a compromise
--   7. move this file to the Markdown package: markdown isn't exported from
--      Core anyway, and only LanguageServer imports it (it would use
--      PackageImports => {"Markdown"} instead).  Move the TOH and LATER
--      methods from format.m2 too, drop markdown from methods.m2 and
--      loadsequence, and use importFrom(Core, ...) for the internals used
--      here (getPrimaryTag, fixup, isUndocumented, isMissingDoc,
--      htmlFilename, toURL, htmlClass).  changelog-markdown.m2 would load
--      Markdown rather than importing markdown from Core.
-- Workflow: leave each step uncommitted until it's been reviewed.  Changes
-- to code from an earlier commit on the branch go into that commit: commit
-- with git commit --fixup, then run GIT_SEQUENCE_EDITOR=: git rebase -i
-- --autosquash --autostash, resolving conflicts so that each commit keeps
-- the conventions of its time (e.g. plain locals before "Make markdown's
-- list and table state thread-local"), and check that the final tree is
-- the one from before the rebase.
-- Tests are in packages/Markdown/tests/to-markdown.m2; run check "Markdown".
-- Don't link to other packages' documentation in them: if it isn't
-- installed (e.g. Debian's architecture-dependent builds, which run make
-- with an empty PACKAGES), fetchRawDocumentation loads the whole package,
-- so use Markdown's own nodes, which check loads.  Where the output has
-- unimportant details like extra blank lines, compare fromMarkdown of it
-- with fromMarkdown of the expected markdown.
-- Before submitting, these commit messages need updating, since tables
-- were later changed in fixups: "Write tables as GFM pipe tables in
-- markdown" still describes the old rules (a TH header row, html for
-- attributes, and state "in globals"), and the last paragraph of "Make
-- markdown's list and table state thread-local", about lastMatch, no
-- longer applies.
-- TODO: links to the documentation are local paths, which VS Code hovers
-- can't follow and release notes can't use.  Macaulay2/M2#4883 points them
-- to macaulay2.com in LanguageServer; changelog-markdown.m2 rewrites them
-- with a regular expression that misses some prefixes (e.g. /opt/homebrew)
-- and could use the same approach
-----------------------------------------------------------------------------

-* Note: users can modify the behavior of markdown on individual types in
-- order to adjust its output to different markdown processors.
-- For example, to specify the layout and excerpt:
markdown HEAD := x -> concatenate("---\n",
    "layout: package", newline,
    "excerpt: [headline]", newline,
    apply(x, markdown), "---\n")
-- or to skip wrapping BODY in Liquid raw tags:
markdown BODY := x -> concatenate(shorten apply(x, markdown))
*-

needs "format.m2"

-----------------------------------------------------------------------------
-- Local utilities
-----------------------------------------------------------------------------

-- Trim extra newlines
shorten := s -> replace("\n+$", "\n", concatenate(s, newline))

-- Parse attributes
parseAttr := (T, x) -> first override(T.Options, toSequence x)

-- Render the children of x, writing BR in html where GFM's "\" wouldn't
-- work: when no inline content follows it, or when x must fit on one line
isBlock := y -> instance(y, HypertextParagraph) or instance(y, HypertextContainer) or instance(y, HR)
renderChildren := (x, oneLine) -> (
    l := toList x;
    apply(#l, i -> if instance(l#i, BR) then (
	    j := i + 1;
	    while j < #l and (instance(l#j, BR) or instance(l#j, Option)
		or instance(l#j, String) and match("^[ \t\n]*$", l#j)) do j = j + 1;
	    if oneLine or j == #l or isBlock l#j then html l#i else markdown l#i)
	else markdown l#i))
children        := x -> renderChildren(x, false)
oneLineChildren := x -> renderChildren(x, true)
-- code, comments, and the like are written as is
verbatim := x -> concatenate apply(x, y -> (
	if instance(y, String) then y
	else if instance(y, CODE) then verbatim y
	else markdown y))

-----------------------------------------------------------------------------
-- Setup default rendering
-----------------------------------------------------------------------------

-- Rendering by concatenation of rendered inputs
setupRenderer(markdown, concatenate, Hypertext)

-----------------------------------------------------------------------------
-- (markdown, MarkUpType) methods
-----------------------------------------------------------------------------

-- See hypertext.m2 for the full list
markdown HTML  := x -> concatenate children x
markdown HEAD  := x -> concatenate("---\n", children x, "---\n")
markdown TITLE := x -> concatenate("title: ", verbatim x, newline)

markdown BODY  := x -> concatenate(
    "{% raw %}", shorten children x, "{% endraw %}")
markdown SPAN  := x -> concatenate children x
markdown PARA  := x -> concatenate(children x, 2:newline)
markdown DIV   := x -> (
    c := (parseAttr(DIV, x))#"class";
    concatenate(shorten children x, if c =!= null then ("{:.", c, "}"), 2:newline))

markdown LABEL :=
markdown SMALL :=
markdown SUB   :=
markdown SUP   := html

markdown LINK  :=
markdown META  :=
markdown STYLE :=
markdown Option  :=
markdown Nothing := x -> ""
markdown COMMENT := x -> concatenate("<!--", verbatim x, "-->")

-- Text
-- Escape what markdown would read as syntax in a string, assuming that it
-- could start a line and that anything could come before or after it
textEscapes := {
    -- trailing spaces would give a hard line break, a blank line would end
    -- the paragraph, and an indented line could start a code block
    (///[ \t]*\n[ \t\n]*///, "\n"),
    (///\A[ \t]{4,}///, " "),
    -- backslashes that would escape something
    (///\\(?=[!-/:-@\[-`{-~]|\n|\z)///, ///\\\\///),
    -- inline syntax: code spans, emphasis (an underscore between letters or
    -- digits can't start or end any), strikethrough, html and autolinks,
    -- entities, and links and images
    (///[`*~]///, ///\\$&///),
    (///(?<![A-Za-z0-9])_|_(?![A-Za-z0-9])///, ///\\_///),
    (///<(?=[A-Za-z/!?]|\z)///, ///\\<///),
    (///&(?=#?[A-Za-z0-9]+;|\z)///, ///\\&///),
    (///\](?=[(\[]|\z)///, ///\\]///),
    -- GFM's extended autolinks
    (///\bwww\.///, ///www\\.///),
    (///\b(https?|ftp):(?=//)///, ///\1\\:///),
    (///(?<=[A-Za-z0-9._+-])@(?=[A-Za-z0-9_-])///, ///\\@///),
    -- blocks at the start of a line: headings, block quotes, link reference
    -- definitions and task list checkboxes, list items, setext heading
    -- underlines, thematic breaks, and table delimiter rows
    (///^( {0,3})(#{1,6}(?=[ \t]|$)|[>\[]|[+-](?=[ \t]|$))///, ///\1\\\2///),
    (///^( {0,3}[0-9]{1,9})([.)])(?=[ \t]|$)///, ///\1\\\2///),
    (///^( {0,3})(?==+[ \t]*$|\|?[ \t]*:?-+:?[ \t]*(?:\|[ \t]*:?-+:?[ \t]*)*\|?[ \t]*$)([-=|:])///,
        ///\1\\\2///),
    -- the closing sequence of a heading
    (///(\A|[ \t])(#+)(?=[ \t]*$)///, ///\1\\\2///)}
markdown String := s -> (scan(textEscapes, r -> s = replace(r#0, r#1, s)); s)
markdown LITERAL := identity
markdown TEX     := verbatim

-- Headers
markdown HEADER1 := x -> concatenate(newline, 1:"#", " ", oneLineChildren x, newline)
markdown HEADER2 := x -> concatenate(newline, 2:"#", " ", oneLineChildren x, newline)
markdown HEADER3 := x -> concatenate(newline, 3:"#", " ", oneLineChildren x, newline)
markdown HEADER4 := x -> concatenate(newline, 4:"#", " ", oneLineChildren x, newline)
markdown HEADER5 := x -> concatenate(newline, 5:"#", " ", oneLineChildren x, newline)
markdown HEADER6 := x -> concatenate(newline, 6:"#", " ", oneLineChildren x, newline)

-- Emphasis
markdown EM     :=
markdown ITALIC := x -> concatenate("_",  children x, "_")  -- *asterisks* or _underscores_
markdown BOLD   :=
markdown STRONG := x -> concatenate("**", children x, "**") -- **asterisks** or __underscores__.
markdown DEL    := x -> concatenate("~~", children x, "~~") -- ~~tildes~~

-- Lists
-- the number of the last item written in the current ordered list, or null
-- if it's unordered or there isn't one
threadLocal listCounter
-- write the items of a list with listCounter starting at c
listItems := (x, c) -> (
    old := listCounter;
    listCounter = c;
    items := apply(select(x, y -> not instance(y, Option)), markdown);
    listCounter = old;
    -- Markdown only puts list items in paragraphs when there are blank lines
    -- between them, so add those if any item has a PARA
    if any(x, y -> instance(y, LI) and any(y, z -> instance(z, PARA)))
    then between(newline, toList items) else items)
markdown OL := x -> (
    o := parseAttr(OL, x);
    start := o#"start" ?? 1;
    if instance(start, String) then start = try changeBase(start, 10);
    -- markdown lists can only start at 0 through 999999999, and there's
    -- nothing like the "reversed" and "type" attributes
    if not instance(start, ZZ) or start < 0 or start >= 10^9
    or o#"reversed" =!= null or o#"type" =!= null then return html x;
    -- only a list starting at 1 can interrupt a paragraph, so other lists
    -- need a blank line to separate them from text before them
    shorten concatenate((if start == 1 then 1 else 2):newline,
	listItems(x, start - 1)))
markdown UL := x -> shorten concatenate(newline, listItems(x, null))
-- a task list item starts with a checkbox, possibly in a paragraph;
-- returns its "[ ] " or "[x] " and the rest of the item
taskBox := x -> (
    y := if #x > 0 then x#0;
    if instance(y, PARA) then (
	(box, p) := taskBox y;
	(box, if box === "" then x else replace(0, p, x)))
    else if instance(y, INPUT) and (o := parseAttr(INPUT, y))#"type" === "checkbox"
    then (if o#"checked" =!= null then "[x] " else "[ ] ", drop(x, 1))
    else ("", x))
markdown LI := x -> (
    pre := if listCounter === null then "- "
    else (listCounter = listCounter + 1; listCounter | ". ");
    (box, y) := taskBox x;
    -- indent every line after the first to the width of the marker so that
    -- later blocks, including nested lists, stay in the list item
    s := shorten replace("\\A[\n ]+", "", concatenate children y);
    concatenate(pre, box, replace("\n([^\n])", concatenate("\n", #pre:" ", "\\1"), s)))

-- Description lists
markdown DL := x -> (
    l := toList x;
    shorten concatenate(2:newline, apply(#l, i -> (
		if i > 0 and instance(l#i, DT) and instance(l#(i - 1), DD)
		then newline,
		markdown l#i))))
markdown DT := x -> shorten concatenate oneLineChildren x;
markdown DD := x -> shorten concatenate(": ", children x)

-- Links
markdown MENU := x -> markdown redoMENU x
-- (markdown, TOH) defined in format.m2
markdown TO     := x -> markdown TO2 x
markdown TO2    := x -> (
    -- TODO: essentially the same as html(TO2) -- de-duplicate?
    (tag, name) := (x#0, x#1);
    if tag.Format != tag.Package then tag = getPrimaryTag fixup tag;
    if (isUndocumented or isMissingDoc) tag
    then concatenate(markdown TT name, " (missing documentation)")
    else markdown ANCHOR {
	"title" => headline tag,
	"href"  => toURL htmlFilename tag, name})
markdown ANCHOR := x -> (
    elems := partition(a -> instance(a, Option), toList x, {true, false});
    attrs := hashTable elems#true;
    -- if we have "href" and possibly "title" attributes, then use markdown
    if (
	#attrs == 1 and attrs#?"href" or
	#attrs == 2 and attrs#?"href" and attrs#?"title")
    then concatenate("[", markdown \ elems#false, "](",
	attrs#"href",
	(1, format attrs#"title") ?? "", ")")
    -- otherwise fall back to html
    else html x)
markdown HREF   := x -> concatenate("[", markdown last x, "](", toURL first x, ")")

-- Images
markdown IMG := x -> (
    (o, cn) := override(IMG.Options, toSequence x);
    if o#"alt" === null then error ("IMG item is missing alt attribute");
    concatenate("![", markdown o#"alt", "](", toURL o#"src",
	if o#"title" =!= null then (" ", format o#"title"), ")"))

-- Code and Syntax Highlighting
-- the info string comes from a "language-foo" class on a CODE child
fenceLanguage := x -> (
    for y in x do if instance(y, CODE) then for c in htmlClass y do
    if match("^language-.", c) then return substring(c, #"language-");
    "")
markdown PRE  := x -> concatenate(newline, "```", fenceLanguage x, newline,
    shorten verbatim x,
    "```", newline)
markdown TT   :=
markdown CODE := x -> concatenate("`", verbatim x, "`")

-- Blockquotes
markdown BLOCKQUOTE := x -> (
    s := replace("\\A\n+|\n+\\z", "", concatenate children x);
    concatenate(newline, apply(separate("\n", s), l -> (
		if l == "" then ">\n" else ("> ", l, newline))), newline))

-- Horizontal Rule
markdown HR := x -> concatenate(2:newline, "---", 2:newline)

-- Line Breaks
markdown BR := x -> "\\\n"

-- Tables
-- | Tables        | Are           | Cool  |
-- | ------------- |:-------------:| -----:|
-- | col 3 is      | right-aligned | $1600 |
-- | col 2 is      | centered      |   $12 |
-- | zebra stripes | are neat      |    $1 |
-- the widths and alignments of the columns of the table being written, or
-- null if its cells shouldn't be padded, and the column of the current cell
threadLocal tableWidths
threadLocal tableAlign
threadLocal tableCol
-- the alignment of a cell from the "text-align" in its style, or null
cellAlign := y -> (
    for e in toList y do if instance(e, Option) and e#0 === "style"
    and instance(e#1, String)
    and (m := regex("(^|;) *text-align: *(left|center|right) *(;|$)", e#1)) =!= null
    then return substring(m#2, e#1);
    null)
-- write a row of cells, keeping track of the column for TD
tableRow := r -> concatenate("| ", between(" | ", apply(#r, j -> (
		tableCol = j; markdown r#j))), " |", newline)
-- a pipe table, mostly like pandoc: the header is the first row if it's all
-- TH and empty otherwise, attributes are dropped, and columns are aligned
-- like their header cells.  If a cell doesn't fit on one line, the cells
-- are written as blocks instead (pandoc uses html, which hovers drop).
markdown TABLE := x -> (
    rows := select(toList x, y -> not instance(y, Option));
    fallback := () -> concatenate(newline, html x, newline);
    if #rows == 0 or any(rows, r -> not instance(r, TR)
	or any(toList r, y -> not instance(y, Option) and not instance(y, TD)))
    then return fallback();
    tds := apply(rows, r -> select(toList r, y -> instance(y, TD)));
    k := max apply(tds, r -> #r);
    if k == 0 then return fallback();
    if #tds#0 == 0 or any(tds#0, y -> not instance(y, TH))
    then tds = prepend({}, tds);
    tds = replace(0, join(tds#0, k - #tds#0:TH{}), tds);
    align := apply(tds#0, cellAlign);
    -- write the cells without padding first to find the column widths
    tableWidths = null;
    cells := apply(tds, r -> apply(r, markdown));
    if any(cells, r -> any(r, s -> match("\n", s))) then return concatenate(
	newline, apply(rows, r -> apply(toList r, y -> if instance(y, TD) then
		markdown DIV select(toList y, z -> not instance(z, Option)))));
    w := apply(k, j -> max(3, max apply(cells, r -> if r#?j then width net r#j else 0)));
    delimiter := apply(k, j -> (
	    if align#j === "left" then concatenate(":", w#j - 1:"-")
	    else if align#j === "right" then concatenate(w#j - 1:"-", ":")
	    else if align#j === "center" then concatenate(":", w#j - 2:"-", ":")
	    else concatenate(w#j:"-")));
    (tableWidths, tableAlign) = (w, align);
    s := concatenate(newline, tableRow tds#0,
	"| ", between(" | ", delimiter), " |", newline,
	apply(drop(tds, 1), tableRow), newline);
    tableWidths = null;
    s)
markdown TR := x -> tableRow select(toList x, y -> instance(y, TD))
-- a cell's contents with their pipes escaped, padded to the width of its
-- column.  Like pandoc, a cell with just a PARA is written as the PARA's
-- contents; a cell with other blocks ends with newlines, so that TABLE
-- knows to write the cells as blocks.
markdown TD := x -> (
    c := select(toList x, y -> not instance(y, Option)
	and not (instance(y, String) and match("^[ \t\n]*$", y)));
    if #c == 1 and instance(c#0, PARA) then x = c#0;
    s := concatenate oneLineChildren x;
    s = replace("\\|", "\\\\|", replace("^[ \t]+|[ \t]+$", "", s));
    if tableWidths === null then return s;
    (w, a) := (tableWidths#tableCol, tableAlign#tableCol);
    n := w - width net s;
    if a === "right" then concatenate(n:" ", s)
    else if a === "center" then concatenate(n//2:" ", s, (n - n//2):" ")
    else concatenate(s, n:" "))
