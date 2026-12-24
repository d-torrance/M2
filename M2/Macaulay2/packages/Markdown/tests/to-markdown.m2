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

-- blocks
assert roundTrip "# Heading 1\n"
assert roundTrip "## Heading *2*\n"
assert roundTrip "para one\n\npara two\n"
assert roundTrip "---\n"
assert roundTrip "> quote\n"
assert roundTrip "> quote\n> two lines\n"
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
