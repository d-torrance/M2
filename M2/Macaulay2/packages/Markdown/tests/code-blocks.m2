-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 77
assert same(md ///
    a simple
      indented code block
///,
    DIV{PRE{CODE{"a simple\n  indented code block\n"}}})

-- example 78
assert same(md ///
  - foo

    bar
///,
    DIV{UL{LI{PARA{"foo"},PARA{"bar"}}}})

-- example 79
assert same(md ///
1.  foo

    - bar
///,
    DIV{OL{"start" => 1,LI{PARA{"foo"},UL{LI{"bar"}}}}})

-- example 80
assert same(md ///
    <a/>
    *hi*

    - one
///,
    DIV{PRE{CODE{"<a/>\n*hi*\n\n- one\n"}}})

-- example 81
assert same(fromMarkdown "    chunk1\n\n    chunk2\n  \n \n \n    chunk3\n",
    DIV{PRE{CODE{"chunk1\n\nchunk2\n\n\n\nchunk3\n"}}})

-- example 82
assert same(fromMarkdown "    chunk1\n      \n      chunk2\n",
    DIV{PRE{CODE{"chunk1\n  \n  chunk2\n"}}})

-- example 83
assert same(md ///
Foo
    bar

///,
    DIV{PARA{"Foo\nbar"}})

-- example 84
assert same(md ///
    foo
bar
///,
    DIV{PRE{CODE{"foo\n"}},PARA{"bar"}})

-- example 85
assert same(md ///
# Heading
    foo
Heading
------
    foo
----
///,
    DIV{
        HEADER1{"Heading"},
        PRE{CODE{"foo\n"}},
        HEADER2{"Heading"},
        PRE{CODE{"foo\n"}},
        HR{}})

-- example 86
assert same(md ///
        foo
    bar
///,
    DIV{PRE{CODE{"    foo\nbar\n"}}})

-- example 87
assert same(fromMarkdown "\n    \n    foo\n    \n\n",
    DIV{PRE{CODE{"foo\n"}}})

-- example 88
assert same(fromMarkdown "    foo  \n",
    DIV{PRE{CODE{"foo  \n"}}})

-- example 89
assert same(md ///
```
<
 >
```
///,
    DIV{PRE{CODE{"<\n >\n"}}})

-- example 90
assert same(md ///
~~~
<
 >
~~~
///,
    DIV{PRE{CODE{"<\n >\n"}}})

-- example 91
assert same(md ///
``
foo
``
///,
    DIV{PARA{CODE{"foo"}}})

-- example 92
assert same(md ///
```
aaa
~~~
```
///,
    DIV{PRE{CODE{"aaa\n~~~\n"}}})

-- example 93
assert same(md ///
~~~
aaa
```
~~~
///,
    DIV{PRE{CODE{"aaa\n```\n"}}})

-- example 94
assert same(md ///
````
aaa
```
``````
///,
    DIV{PRE{CODE{"aaa\n```\n"}}})

-- example 95
assert same(md ///
~~~~
aaa
~~~
~~~~
///,
    DIV{PRE{CODE{"aaa\n~~~\n"}}})

-- example 96
assert same(md ///
```
///,
    DIV{PRE{CODE{""}}})

-- example 97
assert same(md ///
`````

```
aaa
///,
    DIV{PRE{CODE{"\n```\naaa\n"}}})

-- example 98
assert same(md ///
> ```
> aaa

bbb
///,
    DIV{BLOCKQUOTE{PRE{CODE{"aaa\n"}}},PARA{"bbb"}})

-- example 99
assert same(fromMarkdown "```\n\n  \n```\n",
    DIV{PRE{CODE{"\n  \n"}}})

-- example 100
assert same(md ///
```
```
///,
    DIV{PRE{CODE{""}}})

-- example 101
assert same(md ///
 ```
 aaa
aaa
```
///,
    DIV{PRE{CODE{"aaa\naaa\n"}}})

-- example 102
assert same(md ///
  ```
aaa
  aaa
aaa
  ```
///,
    DIV{PRE{CODE{"aaa\naaa\naaa\n"}}})

-- example 103
assert same(md ///
   ```
   aaa
    aaa
  aaa
   ```
///,
    DIV{PRE{CODE{"aaa\n aaa\naaa\n"}}})

-- example 104
assert same(md ///
    ```
    aaa
    ```
///,
    DIV{PRE{CODE{"```\naaa\n```\n"}}})

-- example 105
assert same(md ///
```
aaa
  ```
///,
    DIV{PRE{CODE{"aaa\n"}}})

-- example 106
assert same(md ///
   ```
aaa
  ```
///,
    DIV{PRE{CODE{"aaa\n"}}})

-- example 107
assert same(md ///
```
aaa
    ```
///,
    DIV{PRE{CODE{"aaa\n    ```\n"}}})

-- example 108
assert same(md ///
``` ```
aaa
///,
    DIV{PARA{CODE{" "},"\naaa"}})

-- example 109
assert same(md ///
~~~~~~
aaa
~~~ ~~
///,
    DIV{PRE{CODE{"aaa\n~~~ ~~\n"}}})

-- example 110
assert same(md ///
foo
```
bar
```
baz
///,
    DIV{PARA{"foo"},PRE{CODE{"bar\n"}},PARA{"baz"}})

-- example 111
assert same(md ///
foo
---
~~~
bar
~~~
# baz
///,
    DIV{HEADER2{"foo"},PRE{CODE{"bar\n"}},HEADER1{"baz"}})

-- example 112
assert same(md ///
```ruby
def foo(x)
  return 3
end
```
///,
    DIV{
        PRE{CODE{"class" => "language-ruby","def foo(x)\n  return 3\nend\n"}}})

-- example 113
assert same(md ///
~~~~    ruby startline=3 $%@#$
def foo(x)
  return 3
end
~~~~~~~
///,
    DIV{
        PRE{CODE{"class" => "language-ruby","def foo(x)\n  return 3\nend\n"}}})

-- example 114
assert same(md ///
````;
````
///,
    DIV{PRE{CODE{"class" => "language-;",""}}})

-- example 115
assert same(md ///
``` aa ```
foo
///,
    DIV{PARA{CODE{"aa"},"\nfoo"}})

-- example 116
assert same(md ///
~~~ aa ``` ~~~
foo
~~~
///,
    DIV{PRE{CODE{"class" => "language-aa","foo\n"}}})

-- example 117
assert same(md ///
```
``` aaa
```
///,
    DIV{PRE{CODE{"``` aaa\n"}}})
