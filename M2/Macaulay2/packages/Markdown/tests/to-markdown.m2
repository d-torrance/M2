-- Tests for toMarkdown, mostly checking that converting to markdown and
-- back gives the same hypertext

-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)
roundTrip := s -> (
    x := fromMarkdown s;
    same(fromMarkdown toMarkdown x, x))

-- toMarkdown is a synonym for markdown
assert(toMarkdown === markdown)

-- inline elements
assert Equation(toMarkdown EM "em", "_em_")
assert Equation(toMarkdown STRONG "strong", "**strong**")
assert Equation(toMarkdown DEL "del", "~~del~~")
assert Equation(toMarkdown ANCHOR {"href" => "http://x.com", "link"},
    "[link](http://x.com)")
assert Equation(
    toMarkdown ANCHOR {"href" => "http://x.com", "title" => "t", "link"},
    "[link](http://x.com \"t\")")
assert roundTrip "*em* and **strong** and ~~del~~\n"
assert roundTrip "line one\nline two\n"
assert roundTrip "[link](http://x.com)\n"
assert roundTrip "[link](http://x.com \"title\")\n"
assert roundTrip "www.example.com\n"
assert roundTrip "![alt text](img.png)\n"
assert roundTrip "![alt](img.png \"title\")\n"
assert roundTrip "a <b>inline</b> html\n"
assert roundTrip "a < b & c\n"

-- text is escaped
literal := s -> same(fromMarkdown toMarkdown PARA s, DIV{PARA{s}})
scan({"*not em*", "_x_", "a\\b", "a\\*b", "C:\\", "`code`", "~~del~~",
        "<b>tag</b>", "&amp; &#123;", "[link](url)", "![img](x)",
        "www.example.com", "see http://x.com", "foo@bar.com",
        "# heading", "C #", "> quote", "- item", "+ item", "1. item",
        "2) item", "[ ] task", "[x]: url", "a\n---", "a\n===", "a\n- b",
        "---", "***", "___", "a | b\n--|--", "a\n| --- |"},
    s -> assert literal s)
-- but only where needed
assert Equation(toMarkdown "x_1 QQ[x,y] a-b 1.5 #L a < b & c",
    "x_1 QQ[x,y] a-b 1.5 #L a < b & c")
assert roundTrip "\\*not em\\* and \\# and 1\\. and a\\\\b\n"
-- and not in code
assert Equation(toMarkdown CODE "a*b", "`a*b`")
assert Equation(toMarkdown PRE CODE "x_1*y\n", "\n```\nx_1*y\n```\n")
assert Equation(toMarkdown TEX "$x_1$", "$x_1$")
assert Equation(toMarkdown COMMENT "a*b", "<!--a*b-->")

-- hard line breaks
assert roundTrip "a\\\nb\n"
assert roundTrip "a\\\n\\\nb\n"
assert roundTrip "\\\nb\n"
assert roundTrip "*a\\\nb*\n"
assert roundTrip "- a\\\n  b\n"
assert roundTrip "> a\\\n> b\n"
-- use html where "\" would be a literal backslash or would end a line that
-- can't have more than one
assert Equation(toMarkdown PARA {"a", BR{}}, "a<br>\n\n")
assert Equation(toMarkdown PARA {"a", BR{}, BR{}, "\n"}, "a<br><br>\n\n\n")
assert Equation(toMarkdown EM {"a", BR{}}, "_a<br>_")
assert instance(last first fromMarkdown toMarkdown DIV {"a", BR{}, UL {LI "b"}}, LITERAL)
assert Equation(toMarkdown HEADER1 {"a", BR{}, "b"}, "\n# a<br>b\n")

-- blocks
assert roundTrip "# Heading 1\n"
assert roundTrip "## Heading *2*\n"
assert roundTrip "para one\n\npara two\n"
assert roundTrip "---\n"
assert roundTrip "> quote\n"
assert roundTrip "> quote\n> two lines\n"
assert roundTrip "> a\n>\n> b\n"
assert roundTrip "> # heading\n> text\n"
assert roundTrip "> - a\n> - b\n"
assert roundTrip "> ```\n> code\n>\n> more\n> ```\n"
assert roundTrip "> > a\n> > b\n>\n> c\n"
assert roundTrip "- > a\n  >\n  > b\n"
assert roundTrip "> a\n\n> b\n"
assert roundTrip ">\n"
assert instance(last fromMarkdown toMarkdown DIV {"text", BLOCKQUOTE "a"}, BLOCKQUOTE)
assert roundTrip "<div>html</div>\n"
assert roundTrip "```\ncode\n```\n"
assert roundTrip "```macaulay2\n1+1\n```\n"
assert Equation(toMarkdown PRE M2CODE "1+1\n", "\n```macaulay2\n1+1\n```\n")
assert roundTrip "```ruby\ndef foo\n```\n"
-- only the first word of the info string is kept
assert same(fromMarkdown "```ruby baz\ndef foo\n```\n",
    fromMarkdown "```ruby\ndef foo\n```\n")

-- lists
assert roundTrip "- a\n- b\n"
assert roundTrip "1. a\n2. b\n"
assert roundTrip "0. a\n1. b\n"
assert roundTrip "123. a\n124. b\n"
-- OL starts at 0 by default, like net and html
assert Equation(toMarkdown OL {LI "a", LI "b"}, "\n\n0. a\n1. b\n")
-- a list that doesn't start at 1 can't interrupt a paragraph
assert instance(last fromMarkdown toMarkdown DIV {"text", OL {LI "a"}}, OL)
-- fall back to html when markdown can't express the list
assert Equation(toMarkdown OL {"start" => -1, LI "a"},
    html OL {"start" => -1, LI "a"})
assert Equation(toMarkdown OL {"reversed" => "", LI "a"},
    html OL {"reversed" => "", LI "a"})
assert roundTrip "- a\n  - nested\n- b\n"
assert roundTrip "1. a\n   - nested\n2. b\n"
-- loose lists
assert roundTrip "- a\n\n- b\n"
assert roundTrip "- a\n\n  more\n- b\n"
assert roundTrip "9. a\n\n   more\n10. b\n\n    more\n"
assert roundTrip "- a\n  - nested\n\n    para\n- b\n"
assert roundTrip "- ```\n  code\n\n  more\n  ```\n- b\n"
-- task lists
assert roundTrip "- [ ] a\n- [x] b\n"
assert roundTrip "- [ ] a\n\n- [x] b\n\n  more\n"
assert roundTrip "1. [x] a\n2. b\n"
assert roundTrip "- [ ] a\n  - [x] nested\n"
-- description lists (kramdown syntax)
assert Equation(toMarkdown UL {LI {"a", UL {LI DL {DT "b", DD "c"}}}},
    "\n- a\n  - b\n    : c\n")
assert Equation(toMarkdown UL {LI {"a", DL {DT "b", DD "c"}}},
    "\n- a\n\n  b\n  : c\n")
assert Equation(toMarkdown DL {DT "a", DT "b", DD "c", DD "d", DT "e", DD "f"},
    "\n\na\nb\n: c\n: d\n\ne\n: f\n")
-- menus, like net and html
m := toMarkdown MENU {"Section", TO "fromMarkdown"}
assert match("\\A\n### Menu\n\n#### Section\n\n- \\[fromMarkdown\\]\\(", m)

-- tables
assert roundTrip "| a | b |\n| --- | --- |\n| c | d |\n"
assert roundTrip "| a | b | c | d |\n| :-- | :-: | --: | --- |\n| e | f | g | h |\n"
assert roundTrip "| f\\|oo |\n| --- |\n| b `\\|` az |\n| b **\\|** im |\n"
assert roundTrip "| a | b |\n| --- | --- |\n"
assert roundTrip "| a |\n| --- |\n| *b* |\n\npara\n"
assert roundTrip "text\n| a |\n| --- |\n| b |\n"
assert roundTrip "- | a |\n  | --- |\n  | b |\n"
assert roundTrip "| a<br>b |\n| --- |\n"
assert Equation(toMarkdown TABLE {TR {TH {"a", BR{}, "b"}}}, "\n| a<br>b |\n| ------ |\n\n")
assert Equation(toMarkdown TABLE {TR {TH "abc", TH {"style" => "text-align: right", "d"}},
	TR {TD "e", TD {"style" => "text-align: right", "fghij"}}},
    "\n| abc |     d |\n| --- | ----: |\n| e   | fghij |\n\n")
-- attributes are dropped, except for the alignment of the header cells
assert Equation(toMarkdown TABLE {"class" => "x", "id" => "y",
	TR {"class" => "z", TH {"class" => "w", "a"},
	    TH {"style" => "color: red; text-align: center", "b"}},
	TR {TD {"style" => "text-align: right", "c"}, TD "d"}},
    "\n| a   |  b  |\n| --- | :-: |\n| c   |  d  |\n\n")
-- like pandoc, an empty header row when there are no TH, TH in later rows
-- as ordinary cells, the header padded to the longest row, and a cell with
-- just a PARA as its contents
assert Equation(toMarkdown TABLE {TR {TD "a"}}, "\n|     |\n| --- |\n| a   |\n\n")
assert Equation(toMarkdown TABLE {TR {TH "a"}, TR {TH "b"}},
    "\n| a   |\n| --- |\n| b   |\n\n")
assert Equation(toMarkdown TABLE {TR {TH "a"}, TR {TD "b", TD "c"}},
    "\n| a   |     |\n| --- | --- |\n| b   | c   |\n\n")
assert Equation(toMarkdown TABLE {TR {TH "a"}, TR {TD PARA "b"}},
    "\n| a   |\n| --- |\n| b   |\n\n")
-- the cells are written as blocks when one doesn't fit on a line
assert same(fromMarkdown toMarkdown TABLE {TR {TH "a"},
	TR {TD {PARA "b", PARA "c"}, TD "d"}, TR {TD UL {LI "e"}}},
    fromMarkdown "a\n\nb\n\nc\n\nd\n\n- e\n")
assert same(fromMarkdown toMarkdown DIV {"x", TABLE {TR {TD PRE "b"}}, "y"},
    fromMarkdown "x\n\n```\nb\n```\n\ny\n")
