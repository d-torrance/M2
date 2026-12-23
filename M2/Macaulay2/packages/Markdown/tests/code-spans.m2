-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 338
assert same(md ///
`foo`
///,
    DIV{PARA{CODE{"foo"}}})

-- example 339
assert same(md ///
`` foo ` bar ``
///,
    DIV{PARA{CODE{"foo ` bar"}}})

-- example 340
assert same(md ///
` `` `
///,
    DIV{PARA{CODE{"``"}}})

-- example 341
assert same(md ///
`  ``  `
///,
    DIV{PARA{CODE{" `` "}}})

-- example 342
assert same(md ///
` a`
///,
    DIV{PARA{CODE{" a"}}})

-- example 343
assert same(md ///
` b `
///,
    DIV{PARA{CODE{" b "}}})

-- example 344
assert same(md ///
` `
`  `
///,
    DIV{PARA{CODE{" "},"\n",CODE{"  "}}})

-- example 345
assert same(fromMarkdown "``\nfoo\nbar  \nbaz\n``\n",
    DIV{PARA{CODE{"foo bar   baz"}}})

-- example 346
assert same(fromMarkdown "``\nfoo \n``\n",
    DIV{PARA{CODE{"foo "}}})

-- example 347
assert same(fromMarkdown "`foo   bar \nbaz`\n",
    DIV{PARA{CODE{"foo   bar  baz"}}})

-- example 348
assert same(md ///
`foo\`bar`
///,
    DIV{PARA{CODE{"foo\\"},"bar`"}})

-- example 349
assert same(md ///
``foo`bar``
///,
    DIV{PARA{CODE{"foo`bar"}}})

-- example 350
assert same(md ///
` foo `` bar `
///,
    DIV{PARA{CODE{"foo `` bar"}}})

-- example 351
assert same(md ///
*foo`*`
///,
    DIV{PARA{"*foo",CODE{"*"}}})

-- example 352
assert same(md ///
[not a `link](/foo`)
///,
    DIV{PARA{"[not a ",CODE{"link](/foo"},")"}})

-- example 353
assert same(md ///
`<a href="`">`
///,
    DIV{PARA{CODE{"<a href=\""},"\">`"}})

-- example 354
assert same(md ///
<a href="`">`
///,
    DIV{PARA{LITERAL{"<a href=\"`\">"},"`"}})

-- example 355
assert same(md ///
`<http://foo.bar.`baz>`
///,
    DIV{PARA{CODE{"<http://foo.bar."},"baz>`"}})

-- example 356
assert same(md ///
<http://foo.bar.`baz>`
///,
    DIV{
        PARA{
            ANCHOR{"href" => "http://foo.bar.%60baz","http://foo.bar.`baz"},
            "`"}})

-- example 357
assert same(md ///
```foo``
///,
    DIV{PARA{"```foo``"}})

-- example 358
assert same(md ///
`foo
///,
    DIV{PARA{"`foo"}})

-- example 359
assert same(md ///
`foo``bar``
///,
    DIV{PARA{"`foo",CODE{"bar"}}})
