-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 632
assert same(md ///
<a><bab><c2c>
///,
    DIV{PARA{LITERAL{"<a>"},LITERAL{"<bab>"},LITERAL{"<c2c>"}}})

-- example 633
assert same(md ///
<a/><b2/>
///,
    DIV{PARA{LITERAL{"<a/>"},LITERAL{"<b2/>"}}})

-- example 634
assert same(md ///
<a  /><b2
data="foo" >
///,
    DIV{PARA{LITERAL{"<a  />"},LITERAL{"<b2\ndata=\"foo\" >"}}})

-- example 635
assert same(md ///
<a foo="bar" bam = 'baz <em>"</em>'
_boolean zoop:33=zoop:33 />
///,
    DIV{
        PARA{
            LITERAL{
                concatenate(
                    "<a foo=\"bar\" bam = 'baz <em>\"</em>'\n",
                    "_boolean zoop:33=zoop:33 />")}}})

-- example 636
assert same(md ///
Foo <responsive-image src="foo.jpg" />
///,
    DIV{PARA{"Foo ",LITERAL{"<responsive-image src=\"foo.jpg\" />"}}})

-- example 637
assert same(md ///
<33> <__>
///,
    DIV{PARA{"<33> <__>"}})

-- example 638
assert same(md ///
<a h*#ref="hi">
///,
    DIV{PARA{"<a h*#ref=\"hi\">"}})

-- example 639
assert same(md ///
<a href="hi'> <a href=hi'>
///,
    DIV{PARA{"<a href=\"hi'> <a href=hi'>"}})

-- example 640
assert same(md ///
< a><
foo><bar/ >
<foo bar=baz
bim!bop />
///,
    DIV{PARA{"< a><\nfoo><bar/ >\n<foo bar=baz\nbim!bop />"}})

-- example 641
assert same(md ///
<a href='bar'title=title>
///,
    DIV{PARA{"<a href='bar'title=title>"}})

-- example 642
assert same(md ///
</a></foo >
///,
    DIV{PARA{LITERAL{"</a>"},LITERAL{"</foo >"}}})

-- example 643
assert same(md ///
</a href="foo">
///,
    DIV{PARA{"</a href=\"foo\">"}})

-- example 644
assert same(md ///
foo <!-- this is a --
comment - with hyphens -->
///,
    DIV{
        PARA{"foo ",LITERAL{"<!-- this is a --\ncomment - with hyphens -->"}}})

-- example 645
assert same(md ///
foo <!--> foo -->

foo <!---> foo -->
///,
    DIV{
        PARA{"foo ",LITERAL{"<!-->"}," foo -->"},
        PARA{"foo ",LITERAL{"<!--->"}," foo -->"}})

-- example 646
assert same(md ///
foo <?php echo $a; ?>
///,
    DIV{PARA{"foo ",LITERAL{"<?php echo $a; ?>"}}})

-- example 647
assert same(md ///
foo <!ELEMENT br EMPTY>
///,
    DIV{PARA{"foo ",LITERAL{"<!ELEMENT br EMPTY>"}}})

-- example 648
assert same(md ///
foo <![CDATA[>&<]]>
///,
    DIV{PARA{"foo ",LITERAL{"<![CDATA[>&<]]>"}}})

-- example 649
assert same(md ///
foo <a href="&ouml;">
///,
    DIV{PARA{"foo ",LITERAL{"<a href=\"&ouml;\">"}}})

-- example 650
assert same(md ///
foo <a href="\*">
///,
    DIV{PARA{"foo ",LITERAL{"<a href=\"\\*\">"}}})

-- example 651
assert same(md ///
<a href="\"">
///,
    DIV{PARA{"<a href=\"\"\">"}})

-- example 652
assert same(md ///
<strong> <title> <style> <em>

<blockquote>
  <xmp> is disallowed.  <XMP> is also disallowed.
</blockquote>
///,
    DIV{
        PARA{
            LITERAL{"<strong>"},
            " ",
            LITERAL{"&lt;title>"},
            " ",
            LITERAL{"&lt;style>"},
            " ",
            LITERAL{"<em>"}},
        LITERAL{
            concatenate(
                "<blockquote>\n",
                "  &lt;xmp> is disallowed.  &lt;XMP> is also disallowed.\n",
                "</blockquote>\n")}})
