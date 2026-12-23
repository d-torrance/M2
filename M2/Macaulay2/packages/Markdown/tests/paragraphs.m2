-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 189
assert same(md ///
aaa

bbb
///,
    DIV{PARA{"aaa"},PARA{"bbb"}})

-- example 190
assert same(md ///
aaa
bbb

ccc
ddd
///,
    DIV{PARA{"aaa\nbbb"},PARA{"ccc\nddd"}})

-- example 191
assert same(md ///
aaa


bbb
///,
    DIV{PARA{"aaa"},PARA{"bbb"}})

-- example 192
assert same(md ///
  aaa
 bbb
///,
    DIV{PARA{"aaa\nbbb"}})

-- example 193
assert same(md ///
aaa
             bbb
                                       ccc
///,
    DIV{PARA{"aaa\nbbb\nccc"}})

-- example 194
assert same(md ///
   aaa
bbb
///,
    DIV{PARA{"aaa\nbbb"}})

-- example 195
assert same(md ///
    aaa
bbb
///,
    DIV{PRE{CODE{"aaa\n"}},PARA{"bbb"}})

-- example 196
assert same(fromMarkdown "aaa     \nbbb     \n",
    DIV{PARA{"aaa",BR{},"bbb"}})

-- example 197
assert same(fromMarkdown "  \n\naaa\n  \n\n# aaa\n\n  \n",
    DIV{PARA{"aaa"},HEADER1{"aaa"}})
