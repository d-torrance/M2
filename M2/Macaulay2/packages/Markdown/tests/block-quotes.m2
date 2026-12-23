-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 206
assert same(md ///
> # Foo
> bar
> baz
///,
    DIV{BLOCKQUOTE{HEADER1{"Foo"},PARA{"bar\nbaz"}}})

-- example 207
assert same(md ///
># Foo
>bar
> baz
///,
    DIV{BLOCKQUOTE{HEADER1{"Foo"},PARA{"bar\nbaz"}}})

-- example 208
assert same(md ///
   > # Foo
   > bar
 > baz
///,
    DIV{BLOCKQUOTE{HEADER1{"Foo"},PARA{"bar\nbaz"}}})

-- example 209
assert same(md ///
    > # Foo
    > bar
    > baz
///,
    DIV{PRE{CODE{"> # Foo\n> bar\n> baz\n"}}})

-- example 210
assert same(md ///
> # Foo
> bar
baz
///,
    DIV{BLOCKQUOTE{HEADER1{"Foo"},PARA{"bar\nbaz"}}})

-- example 211
assert same(md ///
> bar
baz
> foo
///,
    DIV{BLOCKQUOTE{PARA{"bar\nbaz\nfoo"}}})

-- example 212
assert same(md ///
> foo
---
///,
    DIV{BLOCKQUOTE{PARA{"foo"}},HR{}})

-- example 213
assert same(md ///
> - foo
- bar
///,
    DIV{BLOCKQUOTE{UL{LI{"foo"}}},UL{LI{"bar"}}})

-- example 214
assert same(md ///
>     foo
    bar
///,
    DIV{BLOCKQUOTE{PRE{CODE{"foo\n"}}},PRE{CODE{"bar\n"}}})

-- example 215
assert same(md ///
> ```
foo
```
///,
    DIV{BLOCKQUOTE{PRE{CODE{""}}},PARA{"foo"},PRE{CODE{""}}})

-- example 216
assert same(md ///
> foo
    - bar
///,
    DIV{BLOCKQUOTE{PARA{"foo\n- bar"}}})

-- example 217
assert same(md ///
>
///,
    DIV{BLOCKQUOTE{}})

-- example 218
assert same(fromMarkdown ">\n>  \n> \n",
    DIV{BLOCKQUOTE{}})

-- example 219
assert same(fromMarkdown ">\n> foo\n>  \n",
    DIV{BLOCKQUOTE{PARA{"foo"}}})

-- example 220
assert same(md ///
> foo

> bar
///,
    DIV{BLOCKQUOTE{PARA{"foo"}},BLOCKQUOTE{PARA{"bar"}}})

-- example 221
assert same(md ///
> foo
> bar
///,
    DIV{BLOCKQUOTE{PARA{"foo\nbar"}}})

-- example 222
assert same(md ///
> foo
>
> bar
///,
    DIV{BLOCKQUOTE{PARA{"foo"},PARA{"bar"}}})

-- example 223
assert same(md ///
foo
> bar
///,
    DIV{PARA{"foo"},BLOCKQUOTE{PARA{"bar"}}})

-- example 224
assert same(md ///
> aaa
***
> bbb
///,
    DIV{BLOCKQUOTE{PARA{"aaa"}},HR{},BLOCKQUOTE{PARA{"bbb"}}})

-- example 225
assert same(md ///
> bar
baz
///,
    DIV{BLOCKQUOTE{PARA{"bar\nbaz"}}})

-- example 226
assert same(md ///
> bar

baz
///,
    DIV{BLOCKQUOTE{PARA{"bar"}},PARA{"baz"}})

-- example 227
assert same(md ///
> bar
>
baz
///,
    DIV{BLOCKQUOTE{PARA{"bar"}},PARA{"baz"}})

-- example 228
assert same(md ///
> > > foo
bar
///,
    DIV{BLOCKQUOTE{BLOCKQUOTE{BLOCKQUOTE{PARA{"foo\nbar"}}}}})

-- example 229
assert same(md ///
>>> foo
> bar
>>baz
///,
    DIV{BLOCKQUOTE{BLOCKQUOTE{BLOCKQUOTE{PARA{"foo\nbar\nbaz"}}}}})

-- example 230
assert same(md ///
>     code

>    not code
///,
    DIV{BLOCKQUOTE{PRE{CODE{"code\n"}}},BLOCKQUOTE{PARA{"not code"}}})
