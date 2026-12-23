-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 118
assert same(md ///
<table><tr><td>
<pre>
**Hello**,

_world_.
</pre>
</td></tr></table>
///,
    DIV{
        LITERAL{"<table><tr><td>\n<pre>\n**Hello**,\n"},
        PARA{EM{"world"},".\n",LITERAL{"</pre>"}},
        LITERAL{"</td></tr></table>\n"}})

-- example 119
assert same(md ///
<table>
  <tr>
    <td>
           hi
    </td>
  </tr>
</table>

okay.
///,
    DIV{
        LITERAL{
            concatenate(
                "<table>\n",
                "  <tr>\n",
                "    <td>\n",
                "           hi\n",
                "    </td>\n",
                "  </tr>\n",
                "</table>\n")},
        PARA{"okay."}})

-- example 120
assert same(md ///
 <div>
  *hello*
         <foo><a>
///,
    DIV{LITERAL{" <div>\n  *hello*\n         <foo><a>\n"}})

-- example 121
assert same(md ///
</div>
*foo*
///,
    DIV{LITERAL{"</div>\n*foo*\n"}})

-- example 122
assert same(md ///
<DIV CLASS="foo">

*Markdown*

</DIV>
///,
    DIV{
        LITERAL{"<DIV CLASS=\"foo\">\n"},
        PARA{EM{"Markdown"}},
        LITERAL{"</DIV>\n"}})

-- example 123
assert same(md ///
<div id="foo"
  class="bar">
</div>
///,
    DIV{LITERAL{"<div id=\"foo\"\n  class=\"bar\">\n</div>\n"}})

-- example 124
assert same(md ///
<div id="foo" class="bar
  baz">
</div>
///,
    DIV{LITERAL{"<div id=\"foo\" class=\"bar\n  baz\">\n</div>\n"}})

-- example 125
assert same(md ///
<div>
*foo*

*bar*
///,
    DIV{LITERAL{"<div>\n*foo*\n"},PARA{EM{"bar"}}})

-- example 126
assert same(md ///
<div id="foo"
*hi*
///,
    DIV{LITERAL{"<div id=\"foo\"\n*hi*\n"}})

-- example 127
assert same(md ///
<div class
foo
///,
    DIV{LITERAL{"<div class\nfoo\n"}})

-- example 128
assert same(md ///
<div *???-&&&-<---
*foo*
///,
    DIV{LITERAL{"<div *???-&&&-<---\n*foo*\n"}})

-- example 129
assert same(md ///
<div><a href="bar">*foo*</a></div>
///,
    DIV{LITERAL{"<div><a href=\"bar\">*foo*</a></div>\n"}})

-- example 130
assert same(md ///
<table><tr><td>
foo
</td></tr></table>
///,
    DIV{LITERAL{"<table><tr><td>\nfoo\n</td></tr></table>\n"}})

-- example 131
assert same(md ///
<div></div>
``` c
int x = 33;
```
///,
    DIV{LITERAL{"<div></div>\n``` c\nint x = 33;\n```\n"}})

-- example 132
assert same(md ///
<a href="foo">
*bar*
</a>
///,
    DIV{LITERAL{"<a href=\"foo\">\n*bar*\n</a>\n"}})

-- example 133
assert same(md ///
<Warning>
*bar*
</Warning>
///,
    DIV{LITERAL{"<Warning>\n*bar*\n</Warning>\n"}})

-- example 134
assert same(md ///
<i class="foo">
*bar*
</i>
///,
    DIV{LITERAL{"<i class=\"foo\">\n*bar*\n</i>\n"}})

-- example 135
assert same(md ///
</ins>
*bar*
///,
    DIV{LITERAL{"</ins>\n*bar*\n"}})

-- example 136
assert same(md ///
<del>
*foo*
</del>
///,
    DIV{LITERAL{"<del>\n*foo*\n</del>\n"}})

-- example 137
assert same(md ///
<del>

*foo*

</del>
///,
    DIV{LITERAL{"<del>\n"},PARA{EM{"foo"}},LITERAL{"</del>\n"}})

-- example 138
assert same(md ///
<del>*foo*</del>
///,
    DIV{PARA{LITERAL{"<del>"},EM{"foo"},LITERAL{"</del>"}}})

-- example 139
assert same(md ///
<pre language="haskell"><code>
import Text.HTML.TagSoup

main :: IO ()
main = print $ parseTags tags
</code></pre>
okay
///,
    DIV{
        LITERAL{
            concatenate(
                "<pre language=\"haskell\"><code>\n",
                "import Text.HTML.TagSoup\n",
                "\n",
                "main :: IO ()\n",
                "main = print $ parseTags tags\n",
                "</code></pre>\n")},
        PARA{"okay"}})

-- GFM's tag filter extension applies here, unlike in the spec's
-- (CommonMark) expected output
-- example 140
assert same(md ///
<script type="text/javascript">
// JavaScript example

document.getElementById("demo").innerHTML = "Hello JavaScript!";
</script>
okay
///,
    DIV{
        LITERAL{
            concatenate(
                "&lt;script type=\"text/javascript\">\n",
                "// JavaScript example\n",
                "\n",
                "document.getElementById(\"demo\"",
                ").innerHTML = \"Hello JavaScrip",
                "t!\";\n",
                "&lt;/script>\n")},
        PARA{"okay"}})

-- GFM's tag filter extension applies here, unlike in the spec's
-- (CommonMark) expected output
-- example 141
assert same(md ///
<style
  type="text/css">
h1 {color:red;}

p {color:blue;}
</style>
okay
///,
    DIV{
        LITERAL{
            concatenate(
                "&lt;style\n",
                "  type=\"text/css\">\n",
                "h1 {color:red;}\n",
                "\n",
                "p {color:blue;}\n",
                "&lt;/style>\n")},
        PARA{"okay"}})

-- GFM's tag filter extension applies here, unlike in the spec's
-- (CommonMark) expected output
-- example 142
assert same(md ///
<style
  type="text/css">

foo
///,
    DIV{LITERAL{"&lt;style\n  type=\"text/css\">\n\nfoo\n"}})

-- example 143
assert same(md ///
> <div>
> foo

bar
///,
    DIV{BLOCKQUOTE{LITERAL{"<div>\nfoo\n"}},PARA{"bar"}})

-- example 144
assert same(md ///
- <div>
- foo
///,
    DIV{UL{LI{LITERAL{"<div>\n"}},LI{"foo"}}})

-- GFM's tag filter extension applies here, unlike in the spec's
-- (CommonMark) expected output
-- example 145
assert same(md ///
<style>p{color:red;}</style>
*foo*
///,
    DIV{LITERAL{"&lt;style>p{color:red;}&lt;/style>\n"},PARA{EM{"foo"}}})

-- example 146
assert same(md ///
<!-- foo -->*bar*
*baz*
///,
    DIV{LITERAL{"<!-- foo -->*bar*\n"},PARA{EM{"baz"}}})

-- GFM's tag filter extension applies here, unlike in the spec's
-- (CommonMark) expected output
-- example 147
assert same(md ///
<script>
foo
</script>1. *bar*
///,
    DIV{LITERAL{"&lt;script>\nfoo\n&lt;/script>1. *bar*\n"}})

-- example 148
assert same(md ///
<!-- Foo

bar
   baz -->
okay
///,
    DIV{LITERAL{"<!-- Foo\n\nbar\n   baz -->\n"},PARA{"okay"}})

-- example 149
assert same(md ///
<?php

  echo '>';

?>
okay
///,
    DIV{LITERAL{"<?php\n\n  echo '>';\n\n?>\n"},PARA{"okay"}})

-- example 150
assert same(md ///
<!DOCTYPE html>
///,
    DIV{LITERAL{"<!DOCTYPE html>\n"}})

-- example 151
assert same(md ///
<![CDATA[
function matchwo(a,b)
{
  if (a < b && a < 0) then {
    return 1;

  } else {

    return 0;
  }
}
]]>
okay
///,
    DIV{
        LITERAL{
            concatenate(
                "<![CDATA[\n",
                "function matchwo(a,b)\n",
                "{\n",
                "  if (a < b && a < 0) then {\n",
                "    return 1;\n",
                "\n",
                "  } else {\n",
                "\n",
                "    return 0;\n",
                "  }\n",
                "}\n",
                "]]>\n")},
        PARA{"okay"}})

-- example 152
assert same(md ///
  <!-- foo -->

    <!-- foo -->
///,
    DIV{LITERAL{"  <!-- foo -->\n"},PRE{CODE{"<!-- foo -->\n"}}})

-- example 153
assert same(md ///
  <div>

    <div>
///,
    DIV{LITERAL{"  <div>\n"},PRE{CODE{"<div>\n"}}})

-- example 154
assert same(md ///
Foo
<div>
bar
</div>
///,
    DIV{PARA{"Foo"},LITERAL{"<div>\nbar\n</div>\n"}})

-- example 155
assert same(md ///
<div>
bar
</div>
*foo*
///,
    DIV{LITERAL{"<div>\nbar\n</div>\n*foo*\n"}})

-- example 156
assert same(md ///
Foo
<a href="bar">
baz
///,
    DIV{PARA{"Foo\n",LITERAL{"<a href=\"bar\">"},"\nbaz"}})

-- example 157
assert same(md ///
<div>

*Emphasized* text.

</div>
///,
    DIV{
        LITERAL{"<div>\n"},
        PARA{EM{"Emphasized"}," text."},
        LITERAL{"</div>\n"}})

-- example 158
assert same(md ///
<div>
*Emphasized* text.
</div>
///,
    DIV{LITERAL{"<div>\n*Emphasized* text.\n</div>\n"}})

-- example 159
assert same(md ///
<table>

<tr>

<td>
Hi
</td>

</tr>

</table>
///,
    DIV{
        LITERAL{"<table>\n"},
        LITERAL{"<tr>\n"},
        LITERAL{"<td>\nHi\n</td>\n"},
        LITERAL{"</tr>\n"},
        LITERAL{"</table>\n"}})

-- example 160
assert same(md ///
<table>

  <tr>

    <td>
      Hi
    </td>

  </tr>

</table>
///,
    DIV{
        LITERAL{"<table>\n"},
        LITERAL{"  <tr>\n"},
        PRE{CODE{"<td>\n  Hi\n</td>\n"}},
        LITERAL{"  </tr>\n"},
        LITERAL{"</table>\n"}})
