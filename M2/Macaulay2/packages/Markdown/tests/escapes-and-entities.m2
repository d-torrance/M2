-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 307
assert same(md ///
`hi`lo`
///,
    DIV{PARA{CODE{"hi"},"lo`"}})

-- example 308
assert same(md ///
\!\"\#\$\%\&\'\(\)\*\+\,\-\.\/\:\;\<\=\>\?\@\[\\\]\^\_\`\{\|\}\~
///,
    DIV{PARA{"!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"}})

-- example 309
assert same(fromMarkdown "\\\t\\A\\a\\ \\3\\φ\\«\n",
    DIV{PARA{"\\\t\\A\\a\\ \\3\\φ\\«"}})

-- example 310
assert same(md ///
\*not emphasized*
\<br/> not a tag
\[not a link](/foo)
\`not code`
1\. not a list
\* not a list
\# not a heading
\[foo]: /url "not a reference"
\&ouml; not a character entity
///,
    DIV{
        PARA{
            concatenate(
                "*not emphasized*\n",
                "<br/> not a tag\n",
                "[not a link](/foo)\n",
                "`not code`\n",
                "1. not a list\n",
                "* not a list\n",
                "# not a heading\n",
                "[foo]: /url \"not a reference\"\n",
                "&ouml; not a character entity")}})

-- example 311
assert same(md ///
\\*emphasis*
///,
    DIV{PARA{"\\",EM{"emphasis"}}})

-- example 312
assert same(md ///
foo\
bar
///,
    DIV{PARA{"foo",BR{},"bar"}})

-- example 313
assert same(md ///
`` \[\` ``
///,
    DIV{PARA{CODE{"\\[\\`"}}})

-- example 314
assert same(md ///
    \[\]
///,
    DIV{PRE{CODE{"\\[\\]\n"}}})

-- example 315
assert same(md ///
~~~
\[\]
~~~
///,
    DIV{PRE{CODE{"\\[\\]\n"}}})

-- example 316
assert same(md ///
<http://example.com?find=\*>
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://example.com?find=%5C*",
                "http://example.com?find=\\*"}}})

-- example 317
assert same(md ///
<a href="/bar\/)">
///,
    DIV{LITERAL{"<a href=\"/bar\\/)\">\n"}})

-- example 318
assert same(md ///
[foo](/bar\* "ti\*tle")
///,
    DIV{PARA{ANCHOR{"href" => "/bar*","title" => "ti*tle","foo"}}})

-- example 319
assert same(md ///
[foo]

[foo]: /bar\* "ti\*tle"
///,
    DIV{PARA{ANCHOR{"href" => "/bar*","title" => "ti*tle","foo"}}})

-- example 320
assert same(md ///
``` foo\+bar
foo
```
///,
    DIV{PRE{CODE{"class" => "language-foo+bar","foo\n"}}})

-- example 321
assert same(md ///
&nbsp; &amp; &copy; &AElig; &Dcaron;
&frac34; &HilbertSpace; &DifferentialD;
&ClockwiseContourIntegral; &ngE;
///,
    DIV{PARA{"  & © Æ Ď\n¾ ℋ ⅆ\n∲ ≧̸"}})

-- example 322
assert same(md ///
&#35; &#1234; &#992; &#0;
///,
    DIV{PARA{"# Ӓ Ϡ �"}})

-- example 323
assert same(md ///
&#X22; &#XD06; &#xcab;
///,
    DIV{PARA{"\" ആ ಫ"}})

-- example 324
assert same(md ///
&nbsp &x; &#; &#x;
&#987654321;
&#abcdef0;
&ThisIsNotDefined; &hi?;
///,
    DIV{
        PARA{
            concatenate(
                "&nbsp &x; &#; &#x;\n",
                "&#987654321;\n",
                "&#abcdef0;\n",
                "&ThisIsNotDefined; &hi?;")}})

-- example 325
assert same(md ///
&copy
///,
    DIV{PARA{"&copy"}})

-- example 326
assert same(md ///
&MadeUpEntity;
///,
    DIV{PARA{"&MadeUpEntity;"}})

-- example 327
assert same(md ///
<a href="&ouml;&ouml;.html">
///,
    DIV{LITERAL{"<a href=\"&ouml;&ouml;.html\">\n"}})

-- example 328
assert same(md ///
[foo](/f&ouml;&ouml; "f&ouml;&ouml;")
///,
    DIV{PARA{ANCHOR{"href" => "/f%C3%B6%C3%B6","title" => "föö","foo"}}})

-- example 329
assert same(md ///
[foo]

[foo]: /f&ouml;&ouml; "f&ouml;&ouml;"
///,
    DIV{PARA{ANCHOR{"href" => "/f%C3%B6%C3%B6","title" => "föö","foo"}}})

-- example 330
assert same(md ///
``` f&ouml;&ouml;
foo
```
///,
    DIV{PRE{CODE{"class" => "language-föö","foo\n"}}})

-- example 331
assert same(md ///
`f&ouml;&ouml;`
///,
    DIV{PARA{CODE{"f&ouml;&ouml;"}}})

-- example 332
assert same(md ///
    f&ouml;f&ouml;
///,
    DIV{PRE{CODE{"f&ouml;f&ouml;\n"}}})

-- example 333
assert same(md ///
&#42;foo&#42;
*foo*
///,
    DIV{PARA{"*foo*\n",EM{"foo"}}})

-- example 334
assert same(md ///
&#42; foo

* foo
///,
    DIV{PARA{"* foo"},UL{LI{"foo"}}})

-- example 335
assert same(md ///
foo&#10;&#10;bar
///,
    DIV{PARA{"foo\n\nbar"}})

-- example 336
assert same(md ///
&#9;foo
///,
    DIV{PARA{"\tfoo"}})

-- example 337
assert same(md ///
[a](url &quot;tit&quot;)
///,
    DIV{PARA{"[a](url \"tit\")"}})
