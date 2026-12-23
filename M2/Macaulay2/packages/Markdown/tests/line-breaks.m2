-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 653
assert same(fromMarkdown "foo  \nbaz\n",
    DIV{PARA{"foo",BR{},"baz"}})

-- example 654
assert same(md ///
foo\
baz
///,
    DIV{PARA{"foo",BR{},"baz"}})

-- example 655
assert same(fromMarkdown "foo       \nbaz\n",
    DIV{PARA{"foo",BR{},"baz"}})

-- example 656
assert same(fromMarkdown "foo  \n     bar\n",
    DIV{PARA{"foo",BR{},"bar"}})

-- example 657
assert same(md ///
foo\
     bar
///,
    DIV{PARA{"foo",BR{},"bar"}})

-- example 658
assert same(fromMarkdown "*foo  \nbar*\n",
    DIV{PARA{EM{"foo",BR{},"bar"}}})

-- example 659
assert same(md ///
*foo\
bar*
///,
    DIV{PARA{EM{"foo",BR{},"bar"}}})

-- example 660
assert same(fromMarkdown "`code  \nspan`\n",
    DIV{PARA{CODE{"code   span"}}})

-- example 661
assert same(md ///
`code\
span`
///,
    DIV{PARA{CODE{"code\\ span"}}})

-- example 662
assert same(fromMarkdown "<a href=\"foo  \nbar\">\n",
    DIV{PARA{LITERAL{"<a href=\"foo  \nbar\">"}}})

-- example 663
assert same(md ///
<a href="foo\
bar">
///,
    DIV{PARA{LITERAL{"<a href=\"foo\\\nbar\">"}}})

-- example 664
assert same(md ///
foo\
///,
    DIV{PARA{"foo\\"}})

-- example 665
assert same(fromMarkdown "foo  \n",
    DIV{PARA{"foo"}})

-- example 666
assert same(md ///
### foo\
///,
    DIV{HEADER3{"foo\\"}})

-- example 667
assert same(fromMarkdown "### foo  \n",
    DIV{HEADER3{"foo"}})

-- example 668
assert same(md ///
foo
baz
///,
    DIV{PARA{"foo\nbaz"}})

-- example 669
assert same(fromMarkdown "foo \n baz\n",
    DIV{PARA{"foo\nbaz"}})

-- example 670
assert same(md ///
hello $.;'there
///,
    DIV{PARA{"hello $.;'there"}})

-- example 671
assert same(md ///
Foo χρῆν
///,
    DIV{PARA{"Foo χρῆν"}})

-- example 672
assert same(md ///
Multiple     spaces
///,
    DIV{PARA{"Multiple     spaces"}})
