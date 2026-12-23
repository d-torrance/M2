-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 602
assert same(md ///
<http://foo.bar.baz>
///,
    DIV{PARA{ANCHOR{"href" => "http://foo.bar.baz","http://foo.bar.baz"}}})

-- example 603
assert same(md ///
<http://foo.bar.baz/test?q=hello&id=22&boolean>
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://foo.bar.baz/test?q=hello&id=22&boolean",
                "http://foo.bar.baz/test?q=hello&id=22&boolean"}}})

-- example 604
assert same(md ///
<irc://foo.bar:2233/baz>
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "irc://foo.bar:2233/baz",
                "irc://foo.bar:2233/baz"}}})

-- example 605
assert same(md ///
<MAILTO:FOO@BAR.BAZ>
///,
    DIV{PARA{ANCHOR{"href" => "MAILTO:FOO@BAR.BAZ","MAILTO:FOO@BAR.BAZ"}}})

-- example 606
assert same(md ///
<a+b+c:d>
///,
    DIV{PARA{ANCHOR{"href" => "a+b+c:d","a+b+c:d"}}})

-- example 607
assert same(md ///
<made-up-scheme://foo,bar>
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "made-up-scheme://foo,bar",
                "made-up-scheme://foo,bar"}}})

-- example 608
assert same(md ///
<http://../>
///,
    DIV{PARA{ANCHOR{"href" => "http://../","http://../"}}})

-- example 609
assert same(md ///
<localhost:5001/foo>
///,
    DIV{PARA{ANCHOR{"href" => "localhost:5001/foo","localhost:5001/foo"}}})

-- example 610
assert same(md ///
<http://foo.bar/baz bim>
///,
    DIV{PARA{"<http://foo.bar/baz bim>"}})

-- example 611
assert same(md ///
<http://example.com/\[\>
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://example.com/%5C%5B%5C",
                "http://example.com/\\[\\"}}})

-- example 612
assert same(md ///
<foo@bar.example.com>
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "mailto:foo@bar.example.com",
                "foo@bar.example.com"}}})

-- example 613
assert same(md ///
<foo+special@Bar.baz-bar0.com>
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "mailto:foo+special@Bar.baz-bar0.com",
                "foo+special@Bar.baz-bar0.com"}}})

-- example 614
assert same(md ///
<foo\+@bar.example.com>
///,
    DIV{PARA{"<foo+@bar.example.com>"}})

-- example 615
assert same(md ///
<>
///,
    DIV{PARA{"<>"}})

-- GFM's extended autolinks apply here, unlike in the spec's
-- (CommonMark) expected output
-- example 616
assert same(md ///
< http://foo.bar >
///,
    DIV{PARA{"< ",ANCHOR{"href" => "http://foo.bar","http://foo.bar"}," >"}})

-- example 617
assert same(md ///
<m:abc>
///,
    DIV{PARA{"<m:abc>"}})

-- example 618
assert same(md ///
<foo.bar.baz>
///,
    DIV{PARA{"<foo.bar.baz>"}})

-- GFM's extended autolinks apply here, unlike in the spec's
-- (CommonMark) expected output
-- example 619
assert same(md ///
http://example.com
///,
    DIV{PARA{ANCHOR{"href" => "http://example.com","http://example.com"}}})

-- GFM's extended autolinks apply here, unlike in the spec's
-- (CommonMark) expected output
-- example 620
assert same(md ///
foo@bar.example.com
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "mailto:foo@bar.example.com",
                "foo@bar.example.com"}}})

-- example 621
assert same(md ///
www.commonmark.org
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://www.commonmark.org",
                "www.commonmark.org"}}})

-- example 622
assert same(md ///
Visit www.commonmark.org/help for more information.
///,
    DIV{
        PARA{
            "Visit ",
            ANCHOR{
                "href" => "http://www.commonmark.org/help",
                "www.commonmark.org/help"},
            " for more information."}})

-- example 623
assert same(md ///
Visit www.commonmark.org.

Visit www.commonmark.org/a.b.
///,
    DIV{
        PARA{
            "Visit ",
            ANCHOR{
                "href" => "http://www.commonmark.org",
                "www.commonmark.org"},
            "."},
        PARA{
            "Visit ",
            ANCHOR{
                "href" => "http://www.commonmark.org/a.b",
                "www.commonmark.org/a.b"},
            "."}})

-- example 624
assert same(md ///
www.google.com/search?q=Markup+(business)

www.google.com/search?q=Markup+(business)))

(www.google.com/search?q=Markup+(business))

(www.google.com/search?q=Markup+(business)
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://www.google.com/search?q=Markup+(business)",
                "www.google.com/search?q=Markup+(business)"}},
        PARA{
            ANCHOR{
                "href" => "http://www.google.com/search?q=Markup+(business)",
                "www.google.com/search?q=Markup+(business)"},
            "))"},
        PARA{
            "(",
            ANCHOR{
                "href" => "http://www.google.com/search?q=Markup+(business)",
                "www.google.com/search?q=Markup+(business)"},
            ")"},
        PARA{
            "(",
            ANCHOR{
                "href" => "http://www.google.com/search?q=Markup+(business)",
                "www.google.com/search?q=Markup+(business)"}}})

-- example 625
assert same(md ///
www.google.com/search?q=(business))+ok
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://www.google.com/search?q=(business))+ok",
                "www.google.com/search?q=(business))+ok"}}})

-- example 626
assert same(md ///
www.google.com/search?q=commonmark&hl=en

www.google.com/search?q=commonmark&hl;
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://www.google.com/search?q=commonmark&hl=en",
                "www.google.com/search?q=commonmark&hl=en"}},
        PARA{
            ANCHOR{
                "href" => "http://www.google.com/search?q=commonmark",
                "www.google.com/search?q=commonmark"},
            "&hl;"}})

-- example 627
assert same(md ///
www.commonmark.org/he<lp
///,
    DIV{
        PARA{
            ANCHOR{
                "href" => "http://www.commonmark.org/he",
                "www.commonmark.org/he"},
            "<lp"}})

-- example 628
assert same(md ///
http://commonmark.org

(Visit https://encrypted.google.com/search?q=Markup+(business))

Anonymous FTP is available at ftp://foo.bar.baz.
///,
    DIV{
        PARA{
            ANCHOR{"href" => "http://commonmark.org","http://commonmark.org"}},
        PARA{
            "(Visit ",
            ANCHOR{
                "href" => concatenate(
                              "https://encrypted.google.com/s",
                              "earch?q=Markup+(business)"),
                "https://encrypted.google.com/search?q=Markup+(business)"},
            ")"},
        PARA{
            "Anonymous FTP is available at ",
            ANCHOR{"href" => "ftp://foo.bar.baz","ftp://foo.bar.baz"},
            "."}})

-- example 629
assert same(md ///
foo@bar.baz
///,
    DIV{PARA{ANCHOR{"href" => "mailto:foo@bar.baz","foo@bar.baz"}}})

-- example 630
assert same(md ///
hello@mail+xyz.example isn't valid, but hello+xyz@mail.example is.
///,
    DIV{
        PARA{
            "hello@mail+xyz.example isn't valid, but ",
            ANCHOR{
                "href" => "mailto:hello+xyz@mail.example",
                "hello+xyz@mail.example"},
            " is."}})

-- example 631
assert same(md ///
a.b-c_d@a.b

a.b-c_d@a.b.

a.b-c_d@a.b-

a.b-c_d@a.b_
///,
    DIV{
        PARA{ANCHOR{"href" => "mailto:a.b-c_d@a.b","a.b-c_d@a.b"}},
        PARA{ANCHOR{"href" => "mailto:a.b-c_d@a.b","a.b-c_d@a.b"},"."},
        PARA{"a.b-c_d@a.b-"},
        PARA{"a.b-c_d@a.b_"}})
