-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 493
assert same(md ///
[link](/uri "title")
///,
    DIV{PARA{ANCHOR{"href" => "/uri","title" => "title","link"}}})

-- example 494
assert same(md ///
[link](/uri)
///,
    DIV{PARA{ANCHOR{"href" => "/uri","link"}}})

-- example 495
assert same(md ///
[link]()
///,
    DIV{PARA{ANCHOR{"href" => "","link"}}})

-- example 496
assert same(md ///
[link](<>)
///,
    DIV{PARA{ANCHOR{"href" => "","link"}}})

-- example 497
assert same(md ///
[link](/my uri)
///,
    DIV{PARA{"[link](/my uri)"}})

-- example 498
assert same(md ///
[link](</my uri>)
///,
    DIV{PARA{ANCHOR{"href" => "/my%20uri","link"}}})

-- example 499
assert same(md ///
[link](foo
bar)
///,
    DIV{PARA{"[link](foo\nbar)"}})

-- example 500
assert same(md ///
[link](<foo
bar>)
///,
    DIV{PARA{"[link](",LITERAL{"<foo\nbar>"},")"}})

-- example 501
assert same(md ///
[a](<b)c>)
///,
    DIV{PARA{ANCHOR{"href" => "b)c","a"}}})

-- example 502
assert same(md ///
[link](<foo\>)
///,
    DIV{PARA{"[link](<foo>)"}})

-- example 503
assert same(md ///
[a](<b)c
[a](<b)c>
[a](<b>c)
///,
    DIV{PARA{"[a](<b)c\n[a](<b)c>\n[a](",LITERAL{"<b>"},"c)"}})

-- example 504
assert same(md ///
[link](\(foo\))
///,
    DIV{PARA{ANCHOR{"href" => "(foo)","link"}}})

-- example 505
assert same(md ///
[link](foo(and(bar)))
///,
    DIV{PARA{ANCHOR{"href" => "foo(and(bar))","link"}}})

-- example 506
assert same(md ///
[link](foo\(and\(bar\))
///,
    DIV{PARA{ANCHOR{"href" => "foo(and(bar)","link"}}})

-- example 507
assert same(md ///
[link](<foo(and(bar)>)
///,
    DIV{PARA{ANCHOR{"href" => "foo(and(bar)","link"}}})

-- example 508
assert same(md ///
[link](foo\)\:)
///,
    DIV{PARA{ANCHOR{"href" => "foo):","link"}}})

-- example 509
assert same(md ///
[link](#fragment)

[link](http://example.com#fragment)

[link](http://example.com?foo=3#frag)
///,
    DIV{
        PARA{ANCHOR{"href" => "#fragment","link"}},
        PARA{ANCHOR{"href" => "http://example.com#fragment","link"}},
        PARA{ANCHOR{"href" => "http://example.com?foo=3#frag","link"}}})

-- example 510
assert same(md ///
[link](foo\bar)
///,
    DIV{PARA{ANCHOR{"href" => "foo%5Cbar","link"}}})

-- example 511
assert same(md ///
[link](foo%20b&auml;)
///,
    DIV{PARA{ANCHOR{"href" => "foo%20b%C3%A4","link"}}})

-- example 512
assert same(md ///
[link]("title")
///,
    DIV{PARA{ANCHOR{"href" => "%22title%22","link"}}})

-- example 513
assert same(md ///
[link](/url "title")
[link](/url 'title')
[link](/url (title))
///,
    DIV{
        PARA{
            ANCHOR{"href" => "/url","title" => "title","link"},
            "\n",
            ANCHOR{"href" => "/url","title" => "title","link"},
            "\n",
            ANCHOR{"href" => "/url","title" => "title","link"}}})

-- example 514
assert same(md ///
[link](/url "title \"&quot;")
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title \"\"","link"}}})

-- example 515
assert same(md ///
[link](/url "title")
///,
    DIV{PARA{ANCHOR{"href" => "/url%C2%A0%22title%22","link"}}})

-- example 516
assert same(md ///
[link](/url "title "and" title")
///,
    DIV{PARA{"[link](/url \"title \"and\" title\")"}})

-- example 517
assert same(md ///
[link](/url 'title "and" title')
///,
    DIV{
        PARA{
            ANCHOR{"href" => "/url","title" => "title \"and\" title","link"}}})

-- example 518
assert same(md ///
[link](   /uri
  "title"  )
///,
    DIV{PARA{ANCHOR{"href" => "/uri","title" => "title","link"}}})

-- example 519
assert same(md ///
[link] (/uri)
///,
    DIV{PARA{"[link] (/uri)"}})

-- example 520
assert same(md ///
[link [foo [bar]]](/uri)
///,
    DIV{PARA{ANCHOR{"href" => "/uri","link [foo [bar]]"}}})

-- example 521
assert same(md ///
[link] bar](/uri)
///,
    DIV{PARA{"[link] bar](/uri)"}})

-- example 522
assert same(md ///
[link [bar](/uri)
///,
    DIV{PARA{"[link ",ANCHOR{"href" => "/uri","bar"}}})

-- example 523
assert same(md ///
[link \[bar](/uri)
///,
    DIV{PARA{ANCHOR{"href" => "/uri","link [bar"}}})

-- example 524
assert same(md ///
[link *foo **bar** `#`*](/uri)
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "/uri",
                "link ",
                EM{"foo ",STRONG{"bar"}," ",CODE{"#"}}}}})

-- example 525
assert same(md ///
[![moon](moon.jpg)](/uri)
///,
    DIV{
        PARA{
            ANCHOR{"href" => "/uri",IMG{"src" => "moon.jpg","alt" => "moon"}}}})

-- example 526
assert same(md ///
[foo [bar](/uri)](/uri)
///,
    DIV{PARA{"[foo ",ANCHOR{"href" => "/uri","bar"},"](/uri)"}})

-- example 527
assert same(md ///
[foo *[bar [baz](/uri)](/uri)*](/uri)
///,
    DIV{
        PARA{
            "[foo ",
            EM{"[bar ",ANCHOR{"href" => "/uri","baz"},"](/uri)"},
            "](/uri)"}})

-- example 528
assert same(md ///
![[[foo](uri1)](uri2)](uri3)
///,
    DIV{PARA{IMG{"src" => "uri3","alt" => "[foo](uri2)"}}})

-- example 529
assert same(md ///
*[foo*](/uri)
///,
    DIV{PARA{"*",ANCHOR{"href" => "/uri","foo*"}}})

-- example 530
assert same(md ///
[foo *bar](baz*)
///,
    DIV{PARA{ANCHOR{"href" => "baz*","foo *bar"}}})

-- example 531
assert same(md ///
*foo [bar* baz]
///,
    DIV{PARA{EM{"foo [bar"}," baz]"}})

-- example 532
assert same(md ///
[foo <bar attr="](baz)">
///,
    DIV{PARA{"[foo ",LITERAL{"<bar attr=\"](baz)\">"}}})

-- example 533
assert same(md ///
[foo`](/uri)`
///,
    DIV{PARA{"[foo",CODE{"](/uri)"}}})

-- example 534
assert same(md ///
[foo<http://example.com/?search=](uri)>
///,
    DIV{
        PARA{
            "[foo",
            ANCHOR{
                "href" => "http://example.com/?search=%5D(uri)",
                "http://example.com/?search=](uri)"}}})

-- example 535
assert same(md ///
[foo][bar]

[bar]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","foo"}}})

-- example 536
assert same(md ///
[link [foo [bar]]][ref]

[ref]: /uri
///,
    DIV{PARA{ANCHOR{"href" => "/uri","link [foo [bar]]"}}})

-- example 537
assert same(md ///
[link \[bar][ref]

[ref]: /uri
///,
    DIV{PARA{ANCHOR{"href" => "/uri","link [bar"}}})

-- example 538
assert same(md ///
[link *foo **bar** `#`*][ref]

[ref]: /uri
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "/uri",
                "link ",
                EM{"foo ",STRONG{"bar"}," ",CODE{"#"}}}}})

-- example 539
assert same(md ///
[![moon](moon.jpg)][ref]

[ref]: /uri
///,
    DIV{
        PARA{
            ANCHOR{"href" => "/uri",IMG{"src" => "moon.jpg","alt" => "moon"}}}})

-- example 540
assert same(md ///
[foo [bar](/uri)][ref]

[ref]: /uri
///,
    DIV{
        PARA{
            "[foo ",
            ANCHOR{"href" => "/uri","bar"},
            "]",
            ANCHOR{"href" => "/uri","ref"}}})

-- example 541
assert same(md ///
[foo *bar [baz][ref]*][ref]

[ref]: /uri
///,
    DIV{
        PARA{
            "[foo ",
            EM{"bar ",ANCHOR{"href" => "/uri","baz"}},
            "]",
            ANCHOR{"href" => "/uri","ref"}}})

-- example 542
assert same(md ///
*[foo*][ref]

[ref]: /uri
///,
    DIV{PARA{"*",ANCHOR{"href" => "/uri","foo*"}}})

-- example 543
assert same(md ///
[foo *bar][ref]

[ref]: /uri
///,
    DIV{PARA{ANCHOR{"href" => "/uri","foo *bar"}}})

-- example 544
assert same(md ///
[foo <bar attr="][ref]">

[ref]: /uri
///,
    DIV{PARA{"[foo ",LITERAL{"<bar attr=\"][ref]\">"}}})

-- example 545
assert same(md ///
[foo`][ref]`

[ref]: /uri
///,
    DIV{PARA{"[foo",CODE{"][ref]"}}})

-- example 546
assert same(md ///
[foo<http://example.com/?search=][ref]>

[ref]: /uri
///,
    DIV{
        PARA{
            "[foo",
            ANCHOR{
                "href" => "http://example.com/?search=%5D%5Bref%5D",
                "http://example.com/?search=][ref]"}}})

-- example 547
assert same(md ///
[foo][BaR]

[bar]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","foo"}}})

-- example 548
assert same(md ///
[Толпой][Толпой] is a Russian word.

[ТОЛПОЙ]: /url
///,
    DIV{PARA{ANCHOR{"href" => "/url","Толпой"}," is a Russian word."}})

-- example 549
assert same(md ///
[Foo
  bar]: /url

[Baz][Foo bar]
///,
    DIV{PARA{ANCHOR{"href" => "/url","Baz"}}})

-- example 550
assert same(md ///
[foo] [bar]

[bar]: /url "title"
///,
    DIV{PARA{"[foo] ",ANCHOR{"href" => "/url","title" => "title","bar"}}})

-- example 551
assert same(md ///
[foo]
[bar]

[bar]: /url "title"
///,
    DIV{PARA{"[foo]\n",ANCHOR{"href" => "/url","title" => "title","bar"}}})

-- example 552
assert same(md ///
[foo]: /url1

[foo]: /url2

[bar][foo]
///,
    DIV{PARA{ANCHOR{"href" => "/url1","bar"}}})

-- example 553
assert same(md ///
[bar][foo\!]

[foo!]: /url
///,
    DIV{PARA{"[bar][foo!]"}})

-- example 554
assert same(md ///
[foo][ref[]

[ref[]: /uri
///,
    DIV{PARA{"[foo][ref[]"},PARA{"[ref[]: /uri"}})

-- example 555
assert same(md ///
[foo][ref[bar]]

[ref[bar]]: /uri
///,
    DIV{PARA{"[foo][ref[bar]]"},PARA{"[ref[bar]]: /uri"}})

-- example 556
assert same(md ///
[[[foo]]]

[[[foo]]]: /url
///,
    DIV{PARA{"[[[foo]]]"},PARA{"[[[foo]]]: /url"}})

-- example 557
assert same(md ///
[foo][ref\[]

[ref\[]: /uri
///,
    DIV{PARA{ANCHOR{"href" => "/uri","foo"}}})

-- example 558
assert same(md ///
[bar\\]: /uri

[bar\\]
///,
    DIV{PARA{ANCHOR{"href" => "/uri","bar\\"}}})

-- example 559
assert same(md ///
[]

[]: /uri
///,
    DIV{PARA{"[]"},PARA{"[]: /uri"}})

-- example 560
assert same(md ///
[
 ]

[
 ]: /uri
///,
    DIV{PARA{"[\n]"},PARA{"[\n]: /uri"}})

-- example 561
assert same(md ///
[foo][]

[foo]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","foo"}}})

-- example 562
assert same(md ///
[*foo* bar][]

[*foo* bar]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title",EM{"foo"}," bar"}}})

-- example 563
assert same(md ///
[Foo][]

[foo]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","Foo"}}})

-- example 564
assert same(fromMarkdown "[foo] \n[]\n\n[foo]: /url \"title\"\n",
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","foo"},"\n[]"}})

-- example 565
assert same(md ///
[foo]

[foo]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","foo"}}})

-- example 566
assert same(md ///
[*foo* bar]

[*foo* bar]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title",EM{"foo"}," bar"}}})

-- example 567
assert same(md ///
[[*foo* bar]]

[*foo* bar]: /url "title"
///,
    DIV{
        PARA{
            "[",
            ANCHOR{"href" => "/url","title" => "title",EM{"foo"}," bar"},
            "]"}})

-- example 568
assert same(md ///
[[bar [foo]

[foo]: /url
///,
    DIV{PARA{"[[bar ",ANCHOR{"href" => "/url","foo"}}})

-- example 569
assert same(md ///
[Foo]

[foo]: /url "title"
///,
    DIV{PARA{ANCHOR{"href" => "/url","title" => "title","Foo"}}})

-- example 570
assert same(md ///
[foo] bar

[foo]: /url
///,
    DIV{PARA{ANCHOR{"href" => "/url","foo"}," bar"}})

-- example 571
assert same(md ///
\[foo]

[foo]: /url "title"
///,
    DIV{PARA{"[foo]"}})

-- example 572
assert same(md ///
[foo*]: /url

*[foo*]
///,
    DIV{PARA{"*",ANCHOR{"href" => "/url","foo*"}}})

-- example 573
assert same(md ///
[foo][bar]

[foo]: /url1
[bar]: /url2
///,
    DIV{PARA{ANCHOR{"href" => "/url2","foo"}}})

-- example 574
assert same(md ///
[foo][]

[foo]: /url1
///,
    DIV{PARA{ANCHOR{"href" => "/url1","foo"}}})

-- example 575
assert same(md ///
[foo]()

[foo]: /url1
///,
    DIV{PARA{ANCHOR{"href" => "","foo"}}})

-- example 576
assert same(md ///
[foo](not a link)

[foo]: /url1
///,
    DIV{PARA{ANCHOR{"href" => "/url1","foo"},"(not a link)"}})

-- example 577
assert same(md ///
[foo][bar][baz]

[baz]: /url
///,
    DIV{PARA{"[foo]",ANCHOR{"href" => "/url","bar"}}})

-- example 578
assert same(md ///
[foo][bar][baz]

[baz]: /url1
[bar]: /url2
///,
    DIV{
        PARA{ANCHOR{"href" => "/url2","foo"},ANCHOR{"href" => "/url1","baz"}}})

-- example 579
assert same(md ///
[foo][bar][baz]

[baz]: /url1
[foo]: /url2
///,
    DIV{PARA{"[foo]",ANCHOR{"href" => "/url1","bar"}}})
