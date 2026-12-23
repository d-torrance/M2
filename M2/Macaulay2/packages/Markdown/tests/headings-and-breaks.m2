-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 13
assert same(md ///
***
---
___
///,
    DIV{HR{},HR{},HR{}})

-- example 14
assert same(md ///
+++
///,
    DIV{PARA{"+++"}})

-- example 15
assert same(md ///
===
///,
    DIV{PARA{"==="}})

-- example 16
assert same(md ///
--
**
__
///,
    DIV{PARA{"--\n**\n__"}})

-- example 17
assert same(md ///
 ***
  ***
   ***
///,
    DIV{HR{},HR{},HR{}})

-- example 18
assert same(md ///
    ***
///,
    DIV{PRE{CODE{"***\n"}}})

-- example 19
assert same(md ///
Foo
    ***
///,
    DIV{PARA{"Foo\n***"}})

-- example 20
assert same(md ///
_____________________________________
///,
    DIV{HR{}})

-- example 21
assert same(md ///
 - - -
///,
    DIV{HR{}})

-- example 22
assert same(md ///
 **  * ** * ** * **
///,
    DIV{HR{}})

-- example 23
assert same(md ///
-     -      -      -
///,
    DIV{HR{}})

-- example 24
assert same(fromMarkdown "- - - -    \n",
    DIV{HR{}})

-- example 25
assert same(md ///
_ _ _ _ a

a------

---a---
///,
    DIV{PARA{"_ _ _ _ a"},PARA{"a------"},PARA{"---a---"}})

-- example 26
assert same(md ///
 *-*
///,
    DIV{PARA{EM{"-"}}})

-- example 27
assert same(md ///
- foo
***
- bar
///,
    DIV{UL{LI{"foo"}},HR{},UL{LI{"bar"}}})

-- example 28
assert same(md ///
Foo
***
bar
///,
    DIV{PARA{"Foo"},HR{},PARA{"bar"}})

-- example 29
assert same(md ///
Foo
---
bar
///,
    DIV{HEADER2{"Foo"},PARA{"bar"}})

-- example 30
assert same(md ///
* Foo
* * *
* Bar
///,
    DIV{UL{LI{"Foo"}},HR{},UL{LI{"Bar"}}})

-- example 31
assert same(md ///
- Foo
- * * *
///,
    DIV{UL{LI{"Foo"},LI{HR{}}}})

-- example 32
assert same(md ///
# foo
## foo
### foo
#### foo
##### foo
###### foo
///,
    DIV{
        HEADER1{"foo"},
        HEADER2{"foo"},
        HEADER3{"foo"},
        HEADER4{"foo"},
        HEADER5{"foo"},
        HEADER6{"foo"}})

-- example 33
assert same(md ///
####### foo
///,
    DIV{PARA{"####### foo"}})

-- example 34
assert same(md ///
#5 bolt

#hashtag
///,
    DIV{PARA{"#5 bolt"},PARA{"#hashtag"}})

-- example 35
assert same(md ///
\## foo
///,
    DIV{PARA{"## foo"}})

-- example 36
assert same(md ///
# foo *bar* \*baz\*
///,
    DIV{HEADER1{"foo ",EM{"bar"}," *baz*"}})

-- example 37
assert same(fromMarkdown "#                  foo                     \n",
    DIV{HEADER1{"foo"}})

-- example 38
assert same(md ///
 ### foo
  ## foo
   # foo
///,
    DIV{HEADER3{"foo"},HEADER2{"foo"},HEADER1{"foo"}})

-- example 39
assert same(md ///
    # foo
///,
    DIV{PRE{CODE{"# foo\n"}}})

-- example 40
assert same(md ///
foo
    # bar
///,
    DIV{PARA{"foo\n# bar"}})

-- example 41
assert same(md ///
## foo ##
  ###   bar    ###
///,
    DIV{HEADER2{"foo"},HEADER3{"bar"}})

-- example 42
assert same(md ///
# foo ##################################
##### foo ##
///,
    DIV{HEADER1{"foo"},HEADER5{"foo"}})

-- example 43
assert same(fromMarkdown "### foo ###     \n",
    DIV{HEADER3{"foo"}})

-- example 44
assert same(md ///
### foo ### b
///,
    DIV{HEADER3{"foo ### b"}})

-- example 45
assert same(md ///
# foo#
///,
    DIV{HEADER1{"foo#"}})

-- example 46
assert same(md ///
### foo \###
## foo #\##
# foo \#
///,
    DIV{HEADER3{"foo ###"},HEADER2{"foo ###"},HEADER1{"foo #"}})

-- example 47
assert same(md ///
****
## foo
****
///,
    DIV{HR{},HEADER2{"foo"},HR{}})

-- example 48
assert same(md ///
Foo bar
# baz
Bar foo
///,
    DIV{PARA{"Foo bar"},HEADER1{"baz"},PARA{"Bar foo"}})

-- example 49
assert same(fromMarkdown "## \n#\n### ###\n",
    DIV{HEADER2{},HEADER1{},HEADER3{}})

-- example 50
assert same(md ///
Foo *bar*
=========

Foo *bar*
---------
///,
    DIV{HEADER1{"Foo ",EM{"bar"}},HEADER2{"Foo ",EM{"bar"}}})

-- example 51
assert same(md ///
Foo *bar
baz*
====
///,
    DIV{HEADER1{"Foo ",EM{"bar\nbaz"}}})

-- example 52
assert same(fromMarkdown "  Foo *bar\nbaz*\t\n====\n",
    DIV{HEADER1{"Foo ",EM{"bar\nbaz"}}})

-- example 53
assert same(md ///
Foo
-------------------------

Foo
=
///,
    DIV{HEADER2{"Foo"},HEADER1{"Foo"}})

-- example 54
assert same(md ///
   Foo
---

  Foo
-----

  Foo
  ===
///,
    DIV{HEADER2{"Foo"},HEADER2{"Foo"},HEADER1{"Foo"}})

-- example 55
assert same(md ///
    Foo
    ---

    Foo
---
///,
    DIV{PRE{CODE{"Foo\n---\n\nFoo\n"}},HR{}})

-- example 56
assert same(fromMarkdown "Foo\n   ----      \n",
    DIV{HEADER2{"Foo"}})

-- example 57
assert same(md ///
Foo
    ---
///,
    DIV{PARA{"Foo\n---"}})

-- example 58
assert same(md ///
Foo
= =

Foo
--- -
///,
    DIV{PARA{"Foo\n= ="},PARA{"Foo"},HR{}})

-- example 59
assert same(fromMarkdown "Foo  \n-----\n",
    DIV{HEADER2{"Foo"}})

-- example 60
assert same(md ///
Foo\
----
///,
    DIV{HEADER2{"Foo\\"}})

-- example 61
assert same(md ///
`Foo
----
`

<a title="a lot
---
of dashes"/>
///,
    DIV{
        HEADER2{"`Foo"},
        PARA{"`"},
        HEADER2{"<a title=\"a lot"},
        PARA{"of dashes\"/>"}})

-- example 62
assert same(md ///
> Foo
---
///,
    DIV{BLOCKQUOTE{PARA{"Foo"}},HR{}})

-- example 63
assert same(md ///
> foo
bar
===
///,
    DIV{BLOCKQUOTE{PARA{"foo\nbar\n==="}}})

-- example 64
assert same(md ///
- Foo
---
///,
    DIV{UL{LI{"Foo"}},HR{}})

-- example 65
assert same(md ///
Foo
Bar
---
///,
    DIV{HEADER2{"Foo\nBar"}})

-- example 66
assert same(md ///
---
Foo
---
Bar
---
Baz
///,
    DIV{HR{},HEADER2{"Foo"},HEADER2{"Bar"},PARA{"Baz"}})

-- example 67
assert same(md ///

====
///,
    DIV{PARA{"===="}})

-- example 68
assert same(md ///
---
---
///,
    DIV{HR{},HR{}})

-- example 69
assert same(md ///
- foo
-----
///,
    DIV{UL{LI{"foo"}},HR{}})

-- example 70
assert same(md ///
    foo
---
///,
    DIV{PRE{CODE{"foo\n"}},HR{}})

-- example 71
assert same(md ///
> foo
-----
///,
    DIV{BLOCKQUOTE{PARA{"foo"}},HR{}})

-- example 72
assert same(md ///
\> foo
------
///,
    DIV{HEADER2{"> foo"}})

-- example 73
assert same(md ///
Foo

bar
---
baz
///,
    DIV{PARA{"Foo"},HEADER2{"bar"},PARA{"baz"}})

-- example 74
assert same(md ///
Foo
bar

---

baz
///,
    DIV{PARA{"Foo\nbar"},HR{},PARA{"baz"}})

-- example 75
assert same(md ///
Foo
bar
* * *
baz
///,
    DIV{PARA{"Foo\nbar"},HR{},PARA{"baz"}})

-- example 76
assert same(md ///
Foo
bar
\---
baz
///,
    DIV{PARA{"Foo\nbar\n---\nbaz"}})
