-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 1
assert same(fromMarkdown "\tfoo\tbaz\t\tbim\n",
    DIV{PRE{CODE{"foo\tbaz\t\tbim\n"}}})

-- example 2
assert same(fromMarkdown "  \tfoo\tbaz\t\tbim\n",
    DIV{PRE{CODE{"foo\tbaz\t\tbim\n"}}})

-- example 3
assert same(fromMarkdown "    a\ta\n    ὐ\ta\n",
    DIV{PRE{CODE{"a\ta\nὐ\ta\n"}}})

-- example 4
assert same(fromMarkdown "  - foo\n\n\tbar\n",
    DIV{UL{LI{PARA{"foo"},PARA{"bar"}}}})

-- example 5
assert same(fromMarkdown "- foo\n\n\t\tbar\n",
    DIV{UL{LI{PARA{"foo"},PRE{CODE{"  bar\n"}}}}})

-- example 6
assert same(fromMarkdown ">\t\tfoo\n",
    DIV{BLOCKQUOTE{PRE{CODE{"  foo\n"}}}})

-- example 7
assert same(fromMarkdown "-\t\tfoo\n",
    DIV{UL{LI{PRE{CODE{"  foo\n"}}}}})

-- example 8
assert same(fromMarkdown "    foo\n\tbar\n",
    DIV{PRE{CODE{"foo\nbar\n"}}})

-- example 9
assert same(fromMarkdown " - foo\n   - bar\n\t - baz\n",
    DIV{UL{LI{"foo",UL{LI{"bar",UL{LI{"baz"}}}}}}})

-- example 10
assert same(fromMarkdown "#\tFoo\n",
    DIV{HEADER1{"Foo"}})

-- example 11
assert same(fromMarkdown "*\t*\t*\t\n",
    DIV{HR{}})

-- example 12
assert same(md ///
- `one
- two`
///,
    DIV{UL{LI{"`one"},LI{"two`"}}})
