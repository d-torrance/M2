-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 161
assert same(md ///
[foo]: /url "title"

[foo]
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","foo"}}})

-- example 162
assert same(fromMarkdown concatenate(
        "   [foo]: \n",
        "      /url  \n",
        "           'the title'  \n",
        "\n",
        "[foo]\n"),
    DIV{PARA{ANCHOR{"href" => "/url","title" => "the title","foo"}}})

-- example 163
assert same(md ///
[Foo*bar\]]:my_(url) 'title (with parens)'

[Foo*bar\]]
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "my_(url)",
                "title" => "title (with parens)",
                "Foo*bar]"}}})

-- example 164
assert same(md ///
[Foo bar]:
<my url>
'title'

[Foo bar]
///,
    DIV{PARA{ANCHOR{"href" => "my%20url","title" => "title","Foo bar"}}})

-- example 165
assert same(md ///
[foo]: /url '
title
line1
line2
'

[foo]
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "/url",
                "title" => "\ntitle\nline1\nline2\n",
                "foo"}}})

-- example 166
assert same(md ///
[foo]: /url 'title

with blank line'

[foo]
///,
    DIV{PARA{"[foo]: /url 'title"},PARA{"with blank line'"},PARA{"[foo]"}})

-- example 167
assert same(md ///
[foo]:
/url

[foo]
///,
    DIV{PARA{ANCHOR{"href" => "/url","foo"}}})

-- example 168
assert same(md ///
[foo]:

[foo]
///,
    DIV{PARA{"[foo]:"},PARA{"[foo]"}})

-- example 169
assert same(md ///
[foo]: <>

[foo]
///,
    DIV{PARA{ANCHOR{"href" => "","foo"}}})

-- example 170
assert same(md ///
[foo]: <bar>(baz)

[foo]
///,
    DIV{PARA{"[foo]: ",LITERAL{"<bar>"},"(baz)"},PARA{"[foo]"}})

-- example 171
assert same(md ///
[foo]: /url\bar\*baz "foo\"bar\baz"

[foo]
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "/url%5Cbar*baz",
                "title" => "foo\"bar\\baz",
                "foo"}}})

-- example 172
assert same(md ///
[foo]

[foo]: url
///,
    DIV{PARA{ANCHOR{"href" => "url","foo"}}})

-- example 173
assert same(md ///
[foo]

[foo]: first
[foo]: second
///,
    DIV{PARA{ANCHOR{"href" => "first","foo"}}})

-- example 174
assert same(md ///
[FOO]: /url

[Foo]
///,
    DIV{PARA{ANCHOR{"href" => "/url","Foo"}}})

-- example 175
assert same(md ///
[ΑΓΩ]: /φου

[αγω]
///,
    DIV{PARA{ANCHOR{"href" => "/%CF%86%CE%BF%CF%85","αγω"}}})

-- example 176
assert same(md ///
[foo]: /url
///,
    DIV{})

-- example 177
assert same(md ///
[
foo
]: /url
bar
///,
    DIV{PARA{"bar"}})

-- example 178
assert same(md ///
[foo]: /url "title" ok
///,
    DIV{PARA{"[foo]: /url \"title\" ok"}})

-- example 179
assert same(md ///
[foo]: /url
"title" ok
///,
    DIV{PARA{"\"title\" ok"}})

-- example 180
assert same(md ///
    [foo]: /url "title"

[foo]
///,
    DIV{PRE{CODE{"[foo]: /url \"title\"\n"}},PARA{"[foo]"}})

-- example 181
assert same(md ///
```
[foo]: /url
```

[foo]
///,
    DIV{PRE{CODE{"[foo]: /url\n"}},PARA{"[foo]"}})

-- example 182
assert same(md ///
Foo
[bar]: /baz

[bar]
///,
    DIV{PARA{"Foo\n[bar]: /baz"},PARA{"[bar]"}})

-- example 183
assert same(md ///
# [Foo]
[foo]: /url
> bar
///,
    DIV{HEADER1{ANCHOR{"href" => "/url","Foo"}},BLOCKQUOTE{PARA{"bar"}}})

-- example 184
assert same(md ///
[foo]: /url
bar
===
[foo]
///,
    DIV{HEADER1{"bar"},PARA{ANCHOR{"href" => "/url","foo"}}})

-- example 185
assert same(md ///
[foo]: /url
===
[foo]
///,
    DIV{PARA{"===\n",ANCHOR{"href" => "/url","foo"}}})

-- example 186
assert same(md ///
[foo]: /foo-url "foo"
[bar]: /bar-url
  "bar"
[baz]: /baz-url

[foo],
[bar],
[baz]
///,
    DIV{
        PARA{
            ANCHOR{"href" => "/foo-url","title" => "foo","foo"},
            ",\n",
            ANCHOR{"href" => "/bar-url","title" => "bar","bar"},
            ",\n",
            ANCHOR{"href" => "/baz-url","baz"}}})

-- example 187
assert same(md ///
[foo]

> [foo]: /url
///,
    DIV{PARA{ANCHOR{"href" => "/url","foo"}},BLOCKQUOTE{}})

-- example 188
assert same(md ///
[foo]: /url
///,
    DIV{})
