--  Copyright 2020 by Mahrud Sayrafi
-----------------------------------------------------------------------------
-- markdown output
-- See https://github.com/adam-p/markdown-here/wiki/Markdown-Cheatsheet
-- TODO: task lists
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

-----------------------------------------------------------------------------
-- Setup default rendering
-----------------------------------------------------------------------------

-- Rendering by concatenation of rendered inputs
setupRenderer(markdown, concatenate, Hypertext)

-----------------------------------------------------------------------------
-- (markdown, MarkUpType) methods
-----------------------------------------------------------------------------

-- See hypertext.m2 for the full list
markdown HTML  := x -> concatenate(apply(x, markdown))
markdown HEAD  := x -> concatenate("---\n", apply(x, markdown), "---\n")
markdown TITLE := x -> concatenate("title: ", apply(x, markdown), newline)

markdown BODY  := x -> concatenate(
    "{% raw %}", shorten apply(x, markdown), "{% endraw %}")
markdown SPAN  := x -> concatenate apply(x, markdown)
markdown PARA  := x -> concatenate(apply(x, markdown), 2:newline)
markdown DIV   := x -> (
    c := (parseAttr(DIV, x))#"class";
    concatenate(shorten apply(x, markdown), if c =!= null then ("{:.", c, "}"), 2:newline))

markdown LABEL :=
markdown SMALL :=
markdown MENU  :=
markdown SUB   :=
markdown SUP   := html

markdown LINK  :=
markdown META  :=
markdown STYLE :=
markdown Option  :=
markdown Nothing := x -> ""
markdown COMMENT := x -> concatenate("<!--", apply(x, markdown), "-->")

-- TODO: implement other literal character changes based on this reference:
--       https://daringfireball.net/projects/markdown/syntax#code
markdown LITERAL :=
markdown String  := identity
markdown TEX     := x -> concatenate apply(x, markdown)

-- Headers
markdown HEADER1 := x -> concatenate(newline, 1:"#", " ", apply(x, markdown), newline)
markdown HEADER2 := x -> concatenate(newline, 2:"#", " ", apply(x, markdown), newline)
markdown HEADER3 := x -> concatenate(newline, 3:"#", " ", apply(x, markdown), newline)
markdown HEADER4 := x -> concatenate(newline, 4:"#", " ", apply(x, markdown), newline)
markdown HEADER5 := x -> concatenate(newline, 5:"#", " ", apply(x, markdown), newline)
markdown HEADER6 := x -> concatenate(newline, 6:"#", " ", apply(x, markdown), newline)

-- Emphasis
markdown EM     :=
markdown ITALIC := x -> concatenate("_",  apply(x, markdown), "_")  -- *asterisks* or _underscores_
markdown BOLD   :=
markdown STRONG := x -> concatenate("**", apply(x, markdown), "**") -- **asterisks** or __underscores__.
markdown DEL    := x -> concatenate("~~", apply(x, markdown), "~~") -- ~~tildes~~

-- Lists
lvl := -1              -- nesting level
ctr := new MutableList -- counters for ordered lists, null for unordered
pushLvl :=  n     -> (lvl = lvl + n; n)
popLvl  := (n, s) -> (lvl = lvl - n; s)
-- Markdown only puts list items in paragraphs when there are blank lines
-- between them, so add those if any item has a PARA
listItems := x -> (
    items := apply(select(x, y -> not instance(y, Option)), markdown);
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
    popLvl(pushLvl 1, (ctr#lvl = start - 1;
	    -- only a list starting at 1 can interrupt a paragraph, so other
	    -- lists need a blank line to separate them from text before them
	    shorten concatenate((if start == 1 then 1 else 2):newline,
		listItems x))))
markdown UL := x -> popLvl(pushLvl 1, (ctr#lvl = null; shorten concatenate(newline, listItems x)))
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
    pre := if ctr#lvl === null then "- " else (ctr#lvl += 1; ctr#lvl | ". ");
    (box, y) := taskBox x;
    -- indent every line after the first to the width of the marker so that
    -- later blocks, including nested lists, stay in the list item
    s := shorten replace("\\A[\n ]+", "", concatenate apply(y, markdown));
    concatenate(pre, box, replace("\n([^\n])", concatenate("\n", #pre:" ", "\\1"), s)))

-- Description lists
markdown DL := x -> shorten concatenate(apply(x, markdown));
markdown DT := x -> shorten concatenate(apply(x, markdown));
markdown DD := x -> shorten concatenate(lvl:"   ", ": ", apply(x, markdown))

-- Links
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
    concatenate("![", o#"alt", "](", toURL o#"src",
	if o#"title" =!= null then (" ", format o#"title"), ")"))

-- Code and Syntax Highlighting
-- the info string comes from a "language-foo" class on a CODE child
fenceLanguage := x -> (
    for y in x do if instance(y, CODE) then for c in htmlClass y do
    if match("^language-.", c) then return substring(c, #"language-");
    "")
markdown PRE  := x -> concatenate(newline, "```", fenceLanguage x, newline,
    shorten apply(x, y -> if instance(y, CODE) then apply(y, markdown) else markdown y),
    "```", newline)
markdown TT   :=
markdown CODE := x -> concatenate("`", apply(x, markdown), "`")

-- Blockquotes
-- TODO: new lines should also start with >
markdown BLOCKQUOTE := x -> concatenate("> ", apply(x, markdown), 2:newline)

-- Horizontal Rule
markdown HR := x -> concatenate(2:newline, "---", 2:newline)

-- Line Breaks
markdown BR := x -> "<br/>\n"

-- Tables
-- | Tables        | Are           | Cool  |
-- | ------------- |:-------------:| -----:|
-- | col 3 is      | right-aligned | $1600 |
-- | col 2 is      | centered      |   $12 |
-- | zebra stripes | are neat      |    $1 |
-- the widths and alignments of the columns of the table being written, or
-- null if its cells shouldn't be padded, and the column of the current cell
tableWidths := null
tableAlign  := null
tableCol    := 0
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
    s := concatenate apply(select(toList x, e -> not instance(e, Option)), markdown);
    s = replace("\\|", "\\\\|", replace("^[ \t]+|[ \t]+$", "", s));
    if tableWidths === null then return s;
    (w, a) := (tableWidths#tableCol, tableAlign#tableCol);
    n := w - width net s;
    if a === "right" then concatenate(n:" ", s)
    else if a === "center" then concatenate(n//2:" ", s, (n - n//2):" ")
    else concatenate(s, n:" "))
