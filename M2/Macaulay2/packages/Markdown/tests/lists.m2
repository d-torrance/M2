-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 231
assert same(md ///
A paragraph
with two lines.

    indented code

> A block quote.
///,
    DIV{
        PARA{"A paragraph\nwith two lines."},
        PRE{CODE{"indented code\n"}},
        BLOCKQUOTE{PARA{"A block quote."}}})

-- example 232
assert same(md ///
1.  A paragraph
    with two lines.

        indented code

    > A block quote.
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PARA{"A paragraph\nwith two lines."},
                PRE{CODE{"indented code\n"}},
                BLOCKQUOTE{PARA{"A block quote."}}}}})

-- example 233
assert same(md ///
- one

 two
///,
    DIV{UL{LI{"one"}},PARA{"two"}})

-- example 234
assert same(md ///
- one

  two
///,
    DIV{UL{LI{PARA{"one"},PARA{"two"}}}})

-- example 235
assert same(md ///
 -    one

     two
///,
    DIV{UL{LI{"one"}},PRE{CODE{" two\n"}}})

-- example 236
assert same(md ///
 -    one

      two
///,
    DIV{UL{LI{PARA{"one"},PARA{"two"}}}})

-- example 237
assert same(md ///
   > > 1.  one
>>
>>     two
///,
    DIV{BLOCKQUOTE{BLOCKQUOTE{OL{"start" => 1,LI{PARA{"one"},PARA{"two"}}}}}})

-- example 238
assert same(md ///
>>- one
>>
  >  > two
///,
    DIV{BLOCKQUOTE{BLOCKQUOTE{UL{LI{"one"}},PARA{"two"}}}})

-- example 239
assert same(md ///
-one

2.two
///,
    DIV{PARA{"-one"},PARA{"2.two"}})

-- example 240
assert same(md ///
- foo


  bar
///,
    DIV{UL{LI{PARA{"foo"},PARA{"bar"}}}})

-- example 241
assert same(md ///
1.  foo

    ```
    bar
    ```

    baz

    > bam
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PARA{"foo"},
                PRE{CODE{"bar\n"}},
                PARA{"baz"},
                BLOCKQUOTE{PARA{"bam"}}}}})

-- example 242
assert same(md ///
- Foo

      bar


      baz
///,
    DIV{UL{LI{PARA{"Foo"},PRE{CODE{"bar\n\n\nbaz\n"}}}}})

-- example 243
assert same(md ///
123456789. ok
///,
    DIV{OL{"start" => 123456789,LI{"ok"}}})

-- example 244
assert same(md ///
1234567890. not ok
///,
    DIV{PARA{"1234567890. not ok"}})

-- example 245
assert same(md ///
0. ok
///,
    DIV{OL{"start" => 0,LI{"ok"}}})

-- example 246
assert same(md ///
003. ok
///,
    DIV{OL{"start" => 3,LI{"ok"}}})

-- example 247
assert same(md ///
-1. not ok
///,
    DIV{PARA{"-1. not ok"}})

-- example 248
assert same(md ///
- foo

      bar
///,
    DIV{UL{LI{PARA{"foo"},PRE{CODE{"bar\n"}}}}})

-- example 249
assert same(md ///
  10.  foo

           bar
///,
    DIV{OL{"start" => 10,LI{PARA{"foo"},PRE{CODE{"bar\n"}}}}})

-- example 250
assert same(md ///
    indented code

paragraph

    more code
///,
    DIV{
        PRE{CODE{"indented code\n"}},
        PARA{"paragraph"},
        PRE{CODE{"more code\n"}}})

-- example 251
assert same(md ///
1.     indented code

   paragraph

       more code
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PRE{CODE{"indented code\n"}},
                PARA{"paragraph"},
                PRE{CODE{"more code\n"}}}}})

-- example 252
assert same(md ///
1.      indented code

   paragraph

       more code
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PRE{CODE{" indented code\n"}},
                PARA{"paragraph"},
                PRE{CODE{"more code\n"}}}}})

-- example 253
assert same(md ///
   foo

bar
///,
    DIV{PARA{"foo"},PARA{"bar"}})

-- example 254
assert same(md ///
-    foo

  bar
///,
    DIV{UL{LI{"foo"}},PARA{"bar"}})

-- example 255
assert same(md ///
-  foo

   bar
///,
    DIV{UL{LI{PARA{"foo"},PARA{"bar"}}}})

-- example 256
assert same(md ///
-
  foo
-
  ```
  bar
  ```
-
      baz
///,
    DIV{UL{LI{"foo"},LI{PRE{CODE{"bar\n"}}},LI{PRE{CODE{"baz\n"}}}}})

-- example 257
assert same(fromMarkdown "-   \n  foo\n",
    DIV{UL{LI{"foo"}}})

-- example 258
assert same(md ///
-

  foo
///,
    DIV{UL{LI{}},PARA{"foo"}})

-- example 259
assert same(md ///
- foo
-
- bar
///,
    DIV{UL{LI{"foo"},LI{},LI{"bar"}}})

-- example 260
assert same(fromMarkdown "- foo\n-   \n- bar\n",
    DIV{UL{LI{"foo"},LI{},LI{"bar"}}})

-- example 261
assert same(md ///
1. foo
2.
3. bar
///,
    DIV{OL{"start" => 1,LI{"foo"},LI{},LI{"bar"}}})

-- example 262
assert same(md ///
*
///,
    DIV{UL{LI{}}})

-- example 263
assert same(md ///
foo
*

foo
1.
///,
    DIV{PARA{"foo\n*"},PARA{"foo\n1."}})

-- example 264
assert same(md ///
 1.  A paragraph
     with two lines.

         indented code

     > A block quote.
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PARA{"A paragraph\nwith two lines."},
                PRE{CODE{"indented code\n"}},
                BLOCKQUOTE{PARA{"A block quote."}}}}})

-- example 265
assert same(md ///
  1.  A paragraph
      with two lines.

          indented code

      > A block quote.
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PARA{"A paragraph\nwith two lines."},
                PRE{CODE{"indented code\n"}},
                BLOCKQUOTE{PARA{"A block quote."}}}}})

-- example 266
assert same(md ///
   1.  A paragraph
       with two lines.

           indented code

       > A block quote.
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PARA{"A paragraph\nwith two lines."},
                PRE{CODE{"indented code\n"}},
                BLOCKQUOTE{PARA{"A block quote."}}}}})

-- example 267
assert same(md ///
    1.  A paragraph
        with two lines.

            indented code

        > A block quote.
///,
    DIV{
        PRE{
            CODE{
                concatenate(
                    "1.  A paragraph\n",
                    "    with two lines.\n",
                    "\n",
                    "        indented code\n",
                    "\n",
                    "    > A block quote.\n")}}})

-- example 268
assert same(md ///
  1.  A paragraph
with two lines.

          indented code

      > A block quote.
///,
    DIV{
        OL{
            "start" => 1,
            LI{
                PARA{"A paragraph\nwith two lines."},
                PRE{CODE{"indented code\n"}},
                BLOCKQUOTE{PARA{"A block quote."}}}}})

-- example 269
assert same(md ///
  1.  A paragraph
    with two lines.
///,
    DIV{OL{"start" => 1,LI{"A paragraph\nwith two lines."}}})

-- example 270
assert same(md ///
> 1. > Blockquote
continued here.
///,
    DIV{
        BLOCKQUOTE{
            OL{
                "start" => 1,
                LI{BLOCKQUOTE{PARA{"Blockquote\ncontinued here."}}}}}})

-- example 271
assert same(md ///
> 1. > Blockquote
> continued here.
///,
    DIV{
        BLOCKQUOTE{
            OL{
                "start" => 1,
                LI{BLOCKQUOTE{PARA{"Blockquote\ncontinued here."}}}}}})

-- example 272
assert same(md ///
- foo
  - bar
    - baz
      - boo
///,
    DIV{UL{LI{"foo",UL{LI{"bar",UL{LI{"baz",UL{LI{"boo"}}}}}}}}})

-- example 273
assert same(md ///
- foo
 - bar
  - baz
   - boo
///,
    DIV{UL{LI{"foo"},LI{"bar"},LI{"baz"},LI{"boo"}}})

-- example 274
assert same(md ///
10) foo
    - bar
///,
    DIV{OL{"start" => 10,LI{"foo",UL{LI{"bar"}}}}})

-- example 275
assert same(md ///
10) foo
   - bar
///,
    DIV{OL{"start" => 10,LI{"foo"}},UL{LI{"bar"}}})

-- example 276
assert same(md ///
- - foo
///,
    DIV{UL{LI{UL{LI{"foo"}}}}})

-- example 277
assert same(md ///
1. - 2. foo
///,
    DIV{OL{"start" => 1,LI{UL{LI{OL{"start" => 2,LI{"foo"}}}}}}})

-- example 278
assert same(md ///
- # Foo
- Bar
  ---
  baz
///,
    DIV{UL{LI{HEADER1{"Foo"}},LI{HEADER2{"Bar"},"baz"}}})

-- example 279
assert same(md ///
- [ ] foo
- [x] bar
///,
    DIV{
        UL{
            LI{INPUT{"type" => "checkbox","disabled" => ""}," ","foo"},
            LI{
                INPUT{"type" => "checkbox","disabled" => "","checked" => ""},
                " ",
                "bar"}}})

-- example 280
assert same(md ///
- [x] foo
  - [ ] bar
  - [x] baz
- [ ] bim
///,
    DIV{
        UL{
            LI{
                INPUT{"type" => "checkbox","disabled" => "","checked" => ""},
                " ",
                "foo",
                UL{
                    LI{
                        INPUT{"type" => "checkbox","disabled" => ""},
                        " ",
                        "bar"},
                    LI{
                        INPUT{
                            "type" => "checkbox",
                            "disabled" => "",
                            "checked" => ""},
                        " ",
                        "baz"}}},
            LI{INPUT{"type" => "checkbox","disabled" => ""}," ","bim"}}})

-- example 281
assert same(md ///
- foo
- bar
+ baz
///,
    DIV{UL{LI{"foo"},LI{"bar"}},UL{LI{"baz"}}})

-- example 282
assert same(md ///
1. foo
2. bar
3) baz
///,
    DIV{OL{"start" => 1,LI{"foo"},LI{"bar"}},OL{"start" => 3,LI{"baz"}}})

-- example 283
assert same(md ///
Foo
- bar
- baz
///,
    DIV{PARA{"Foo"},UL{LI{"bar"},LI{"baz"}}})

-- example 284
assert same(md ///
The number of windows in my house is
14.  The number of doors is 6.
///,
    DIV{
        PARA{
            concatenate(
                "The number of windows in my house is\n",
                "14.  The number of doors is 6.")}})

-- example 285
assert same(md ///
The number of windows in my house is
1.  The number of doors is 6.
///,
    DIV{
        PARA{"The number of windows in my house is"},
        OL{"start" => 1,LI{"The number of doors is 6."}}})

-- example 286
assert same(md ///
- foo

- bar


- baz
///,
    DIV{UL{LI{PARA{"foo"}},LI{PARA{"bar"}},LI{PARA{"baz"}}}})

-- example 287
assert same(md ///
- foo
  - bar
    - baz


      bim
///,
    DIV{UL{LI{"foo",UL{LI{"bar",UL{LI{PARA{"baz"},PARA{"bim"}}}}}}}})

-- example 288
assert same(md ///
- foo
- bar

<!-- -->

- baz
- bim
///,
    DIV{
        UL{LI{"foo"},LI{"bar"}},
        LITERAL{"<!-- -->\n"},
        UL{LI{"baz"},LI{"bim"}}})

-- example 289
assert same(md ///
-   foo

    notcode

-   foo

<!-- -->

    code
///,
    DIV{
        UL{LI{PARA{"foo"},PARA{"notcode"}},LI{PARA{"foo"}}},
        LITERAL{"<!-- -->\n"},
        PRE{CODE{"code\n"}}})

-- example 290
assert same(md ///
- a
 - b
  - c
   - d
  - e
 - f
- g
///,
    DIV{UL{LI{"a"},LI{"b"},LI{"c"},LI{"d"},LI{"e"},LI{"f"},LI{"g"}}})

-- example 291
assert same(md ///
1. a

  2. b

   3. c
///,
    DIV{OL{"start" => 1,LI{PARA{"a"}},LI{PARA{"b"}},LI{PARA{"c"}}}})

-- example 292
assert same(md ///
- a
 - b
  - c
   - d
    - e
///,
    DIV{UL{LI{"a"},LI{"b"},LI{"c"},LI{"d\n- e"}}})

-- example 293
assert same(md ///
1. a

  2. b

    3. c
///,
    DIV{OL{"start" => 1,LI{PARA{"a"}},LI{PARA{"b"}}},PRE{CODE{"3. c\n"}}})

-- example 294
assert same(md ///
- a
- b

- c
///,
    DIV{UL{LI{PARA{"a"}},LI{PARA{"b"}},LI{PARA{"c"}}}})

-- example 295
assert same(md ///
* a
*

* c
///,
    DIV{UL{LI{PARA{"a"}},LI{},LI{PARA{"c"}}}})

-- example 296
assert same(md ///
- a
- b

  c
- d
///,
    DIV{UL{LI{PARA{"a"}},LI{PARA{"b"},PARA{"c"}},LI{PARA{"d"}}}})

-- example 297
assert same(md ///
- a
- b

  [ref]: /url
- d
///,
    DIV{UL{LI{PARA{"a"}},LI{PARA{"b"}},LI{PARA{"d"}}}})

-- example 298
assert same(md ///
- a
- ```
  b


  ```
- c
///,
    DIV{UL{LI{"a"},LI{PRE{CODE{"b\n\n\n"}}},LI{"c"}}})

-- example 299
assert same(md ///
- a
  - b

    c
- d
///,
    DIV{UL{LI{"a",UL{LI{PARA{"b"},PARA{"c"}}}},LI{"d"}}})

-- example 300
assert same(md ///
* a
  > b
  >
* c
///,
    DIV{UL{LI{"a",BLOCKQUOTE{PARA{"b"}}},LI{"c"}}})

-- example 301
assert same(md ///
- a
  > b
  ```
  c
  ```
- d
///,
    DIV{UL{LI{"a",BLOCKQUOTE{PARA{"b"}},PRE{CODE{"c\n"}}},LI{"d"}}})

-- example 302
assert same(md ///
- a
///,
    DIV{UL{LI{"a"}}})

-- example 303
assert same(md ///
- a
  - b
///,
    DIV{UL{LI{"a",UL{LI{"b"}}}}})

-- example 304
assert same(md ///
1. ```
   foo
   ```

   bar
///,
    DIV{OL{"start" => 1,LI{PRE{CODE{"foo\n"}},PARA{"bar"}}}})

-- example 305
assert same(md ///
* foo
  * bar

  baz
///,
    DIV{UL{LI{PARA{"foo"},UL{LI{"bar"}},PARA{"baz"}}}})

-- example 306
assert same(md ///
- a
  - b
  - c

- d
  - e
  - f
///,
    DIV{
        UL{
            LI{PARA{"a"},UL{LI{"b"},LI{"c"}}},
            LI{PARA{"d"},UL{LI{"e"},LI{"f"}}}}})
