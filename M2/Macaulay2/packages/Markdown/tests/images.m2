-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 580
assert same(md ///
![foo](/url "title")
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "foo","title" => "title"}}})

-- example 581
assert same(md ///
![foo *bar*]

[foo *bar*]: train.jpg "train & tracks"
///,
    DIV{
        PARA{
            IMG{
                "src" => "train.jpg",
                "alt" => "foo bar",
                "title" => "train & tracks"}}})

-- example 582
assert same(md ///
![foo ![bar](/url)](/url2)
///,
    DIV{PARA{IMG{"src" => "/url2","alt" => "foo bar"}}})

-- example 583
assert same(md ///
![foo [bar](/url)](/url2)
///,
    DIV{PARA{IMG{"src" => "/url2","alt" => "foo bar"}}})

-- example 584
assert same(md ///
![foo *bar*][]

[foo *bar*]: train.jpg "train & tracks"
///,
    DIV{
        PARA{
            IMG{
                "src" => "train.jpg",
                "alt" => "foo bar",
                "title" => "train & tracks"}}})

-- example 585
assert same(md ///
![foo *bar*][foobar]

[FOOBAR]: train.jpg "train & tracks"
///,
    DIV{
        PARA{
            IMG{
                "src" => "train.jpg",
                "alt" => "foo bar",
                "title" => "train & tracks"}}})

-- example 586
assert same(md ///
![foo](train.jpg)
///,
    DIV{PARA{IMG{"src" => "train.jpg","alt" => "foo"}}})

-- example 587
assert same(md ///
My ![foo bar](/path/to/train.jpg  "title"   )
///,
    DIV{
        PARA{
            "My ",
            IMG{
                "src" => "/path/to/train.jpg",
                "alt" => "foo bar",
                "title" => "title"}}})

-- example 588
assert same(md ///
![foo](<url>)
///,
    DIV{PARA{IMG{"src" => "url","alt" => "foo"}}})

-- example 589
assert same(md ///
![](/url)
///,
    DIV{PARA{IMG{"src" => "/url","alt" => ""}}})

-- example 590
assert same(md ///
![foo][bar]

[bar]: /url
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "foo"}}})

-- example 591
assert same(md ///
![foo][bar]

[BAR]: /url
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "foo"}}})

-- example 592
assert same(md ///
![foo][]

[foo]: /url "title"
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "foo","title" => "title"}}})

-- example 593
assert same(md ///
![*foo* bar][]

[*foo* bar]: /url "title"
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "foo bar","title" => "title"}}})

-- example 594
assert same(md ///
![Foo][]

[foo]: /url "title"
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "Foo","title" => "title"}}})

-- example 595
assert same(fromMarkdown "![foo] \n[]\n\n[foo]: /url \"title\"\n",
    DIV{PARA{IMG{"src" => "/url","alt" => "foo","title" => "title"},"\n[]"}})

-- example 596
assert same(md ///
![foo]

[foo]: /url "title"
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "foo","title" => "title"}}})

-- example 597
assert same(md ///
![*foo* bar]

[*foo* bar]: /url "title"
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "foo bar","title" => "title"}}})

-- example 598
assert same(md ///
![[foo]]

[[foo]]: /url "title"
///,
    DIV{PARA{"![[foo]]"},PARA{"[[foo]]: /url \"title\""}})

-- example 599
assert same(md ///
![Foo]

[foo]: /url "title"
///,
    DIV{PARA{IMG{"src" => "/url","alt" => "Foo","title" => "title"}}})

-- example 600
assert same(md ///
!\[foo]

[foo]: /url "title"
///,
    DIV{PARA{"![foo]"}})

-- example 601
assert same(md ///
\![foo]

[foo]: /url "title"
///,
    DIV{PARA{"!",ANCHOR{"href" => "/url","title" => "title","foo"}}})
