newPackage(
    "Markdown",
    Headline => "converting between Markdown and hypertext",
    Version => "0.1",
    Date => "December 23, 2026",
    Authors => {{
            Name => "Doug Torrance",
            Email => "dtorrance9@gatech.edu",
            HomePage => "https://d-torrance.github.io"}},
    Keywords => {"Documentation"},
    PackageExports => {"Text"},
    PackageImports => {"JSON"},
    AuxiliaryFiles => true)

exportFrom(Core, "markdown")
export {"fromMarkdown", "toMarkdown" => "markdown"}

-- Parsing follows the GitHub Flavored Markdown spec
-- (https://github.github.com/gfm/), using the two-phase strategy described
-- in its appendix and the reference
-- implementations (commonmark.js and cmark-gfm):
--   1. block structure: lines are consumed one at a time, building a tree of
--      blocks and collecting link reference definitions
--   2. inline structure: the text of each paragraph, heading, and table cell
--      is parsed using a delimiter stack for emphasis and links
-- The resulting tree is then converted to Hypertext.

-- keys used by the parser
protect \ {
    symbol active, symbol align, symbol allClosed, symbol blank,
    symbol bracketAfter, symbol bulletChar, symbol canClose, symbol canOpen,
    symbol cc, symbol children, symbol column, symbol content,
    symbol delimiter, symbol destination, symbol doc, symbol endLine,
    symbol fenceChar, symbol fenceLength, symbol fenceOffset, symbol fenced,
    symbol header, symbol htmlBlockType, symbol image, symbol indent,
    symbol indented, symbol index, symbol info, symbol lastMatchedContainer,
    symbol level, symbol line, symbol listType, symbol literal,
    symbol markerOffset, symbol nextNonspace, symbol nextNonspaceColumn,
    symbol node, symbol numdelims, symbol offset, symbol oldtip, symbol open,
    symbol origdelims, symbol padding, symbol partiallyConsumedTab,
    symbol prev, symbol previous, symbol previousDelimiter, symbol refmap,
    symbol rows, symbol start, symbol startLine, symbol tight, symbol tip,
    symbol title, symbol type}

-----------------------------------------------------------------------------
-- Local utilities
-----------------------------------------------------------------------------

appendTo := (L, x) -> L#(#L) = x

-- the character at position i of s, or "" if there isn't one
peek := (s, i) -> if i >= 0 and i < #s then s#i else ""

isSpaceOrTab := c -> c === " " or c === "\t"

-- the substring of s matching re at position i (and only there), or null
lookingAt := (re, s, i) -> (
    m := regex(re, i, 0, s);
    if m =!= null then substring(m#0, s))

trimSpace := s -> replace(///\A[ \t\n\r]+|[ \t\n\r]+\z///, "", s)

alnum := set characters concatenate(
    "0123456789", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz")
escapable := set characters ///!"#$%&'()*+,-./:;<=>?@[\]^_`{|}~///

-----------------------------------------------------------------------------
-- Unicode
-----------------------------------------------------------------------------

-- the code point whose encoding starts at byte i of s
codePointAt := (s, i) -> (
    b := first ascii s#i;
    len := (
        if b < 0xc0 then 1 else if b < 0xe0 then 2
        else if b < 0xf0 then 3 else 4);
    try first utf8 substring(s, i, len) else 0xfffd)

-- the code point whose encoding ends just before byte i of s
codePointBefore := (s, i) -> (
    j := i - 1;
    while j > 0 and (b := first ascii s#j; b >= 0x80 and b < 0xc0) do j = j - 1;
    codePointAt(s, j))

isUnicodeWhitespace := c -> (
    member(c, {9, 10, 12, 13, 32, 0xa0, 0x1680, 0x202f, 0x205f, 0x3000})
    or 0x2000 <= c and c <= 0x200a)

-- ASCII punctuation together with (an approximation of) the Unicode general
-- categories Pc, Pd, Pe, Pf, Pi, Po, and Ps
punctuationRanges := {
    (0x21, 0x2f), (0x3a, 0x40), (0x5b, 0x60), (0x7b, 0x7e),
    (0xa1, 0xa1), (0xa7, 0xa7), (0xab, 0xab), (0xb6, 0xb7), (0xbb, 0xbb),
    (0xbf, 0xbf), (0x37e, 0x37e), (0x387, 0x387), (0x55a, 0x55f),
    (0x589, 0x58a), (0x5be, 0x5be), (0x5c0, 0x5c0), (0x5c3, 0x5c3),
    (0x5c6, 0x5c6), (0x5f3, 0x5f4), (0x609, 0x60a), (0x60c, 0x60d),
    (0x61b, 0x61b), (0x61e, 0x61f), (0x66a, 0x66d), (0x6d4, 0x6d4),
    (0x2010, 0x2027), (0x2030, 0x2043), (0x2045, 0x2051), (0x2053, 0x205e),
    (0x207d, 0x207e), (0x208d, 0x208e), (0x2308, 0x230b), (0x2329, 0x232a),
    (0x2768, 0x2775), (0x27c5, 0x27c6), (0x27e6, 0x27ef), (0x2983, 0x2998),
    (0x29d8, 0x29db), (0x29fc, 0x29fd), (0x2cf9, 0x2cfc), (0x2cfe, 0x2cff),
    (0x2e00, 0x2e4f), (0x3001, 0x3003), (0x3008, 0x3011), (0x3014, 0x301f),
    (0x3030, 0x3030), (0x303d, 0x303d), (0x30a0, 0x30a0), (0x30fb, 0x30fb),
    (0xfe10, 0xfe19), (0xfe30, 0xfe52), (0xfe54, 0xfe61), (0xfe63, 0xfe63),
    (0xfe68, 0xfe68), (0xfe6a, 0xfe6b), (0xff01, 0xff03), (0xff05, 0xff0a),
    (0xff0c, 0xff0f), (0xff1a, 0xff1b), (0xff1f, 0xff20), (0xff3b, 0xff3d),
    (0xff3f, 0xff3f), (0xff5b, 0xff5b), (0xff5d, 0xff5d), (0xff5f, 0xff65)}
isPunctuation := c -> any(punctuationRanges, r -> r#0 <= c and c <= r#1)

-- an approximation of Unicode case folding, covering Latin, Greek, and Cyrillic
foldCodePoint := c -> (
    if 0x41 <= c and c <= 0x5a
    or 0xc0 <= c and c <= 0xde and c != 0xd7
    or 0x391 <= c and c <= 0x3a9
    or 0x410 <= c and c <= 0x42f then c + 32
    else if 0x400 <= c and c <= 0x40f then c + 80
    else if c == 0xdf or c == 0x1e9e then {0x73, 0x73}
    else if c == 0x178 then 0xff
    else if even c and (
        0x100 <= c and c < 0x138 or 0x14a <= c and c < 0x178
        or 0x1e00 <= c and c < 0x1e96) then c + 1
    else if odd c and (0x139 <= c and c < 0x149 or 0x179 <= c and c < 0x17f)
    then c + 1
    else c)
caseFold := s -> (
    if all(ascii s, b -> b < 0x80) then toLower s
    else utf8 flatten apply(utf8 s, foldCodePoint))

-----------------------------------------------------------------------------
-- Entities, escapes, and URLs
-----------------------------------------------------------------------------

-- https://html.spec.whatwg.org/entities.json
entitiesFile := currentPackage#"auxiliary files" | "entities.json"
entities := null
entityTable := () -> entities ??= fromJSON get entitiesFile

entityRe := concatenate(
    ///&(?:#[xX][0-9a-fA-F]{1,6}|#[0-9]{1,7}|///,
    ///[A-Za-z][A-Za-z0-9]{1,31});///)

-- the string corresponding to an entity or numeric character reference
-- (including the leading & and trailing ;), or null if there isn't one
decodeEntity := ent -> (
    name := substring(ent, 1, #ent - 2);
    if name#0 === "#" then (
        n := if name#1 === "x" or name#1 === "X"
        then changeBase(substring(name, 2), 16)
        else changeBase(substring(name, 1), 10);
        if n == 0 or n > 0x10ffff or 0xd800 <= n and n <= 0xdfff
        then n = 0xfffd;
        utf8 {n})
    else (t := entityTable(); if t#?ent then t#ent#"characters"))

-- replace backslash escapes and entities
unescapeString := s -> (
    if not match(///[\\&]///, s) then return s;
    re := ///\\[!"#$%&'()*+,./:;<=>?@[\\\]^_`{|}~-]|/// | entityRe;
    pieces := new MutableList;
    i := 0;
    while (m := regex(re, i, s)) =!= null do (
        t := substring(m#0, s);
        appendTo(pieces, substring(s, i, m#0#0 - i));
        appendTo(pieces, if t#0 === "\\" then t#1 else decodeEntity t ?? t);
        i = m#0#0 + m#0#1);
    appendTo(pieces, substring(s, i));
    concatenate toList pieces)

-- percent-encode the characters that may not appear in a URL
uriSafe := alnum + set characters ///;/?:@&=+$,-_.!~*'()#///
hexDigits := "0123456789ABCDEF"
normalizeURI := s -> concatenate apply(#s, i -> (
        c := s#i;
        if uriSafe#?c
        or c === "%" and match(///\A%[0-9A-Fa-f]{2}///, substring(s, i, 3))
        then c
        else (
            b := first ascii c;
            concatenate("%", hexDigits#(b // 16), hexDigits#(b % 16)))))

-- GFM's "disallowed raw HTML" extension
filteredTags := concatenate between("|", {"title", "textarea", "style",
        "xmp", "iframe", "noembed", "noframes", "script", "plaintext"})
tagFilter := s -> replace(
    "(?i)<(?=/?(?:" | filteredTags | ///)(?:\s|/?>))///, "&lt;", s)

-----------------------------------------------------------------------------
-- Links (shared by the block and inline parsers)
-----------------------------------------------------------------------------

-- skip spaces and tabs, with at most one newline
spnl := (s, i) -> (
    while isSpaceOrTab peek(s, i) do i = i + 1;
    if peek(s, i) === "\n" then (
        i = i + 1;
        while isSpaceOrTab peek(s, i) do i = i + 1);
    i)

-- the position just after the link label starting at i, or null
scanLinkLabel := (s, i) -> (
    if peek(s, i) =!= "[" then return null;
    j := i + 1;
    while j < #s and j - i <= 1000 do (
        c := s#j;
        if c === "\\" then j = j + 2
        else if c === "[" then return null
        else if c === "]" then return (if j - i <= 1000 then j + 1)
        else j = j + 1);
    null)

-- (destination, position after it) for the link destination starting at i,
-- or null
scanLinkDestination := (s, i) -> (
    j := i;
    c := "";
    if peek(s, i) === "<" then (
        j = i + 1;
        while j < #s do (
            c = s#j;
            if c === "\\" and j + 1 < #s and s#(j + 1) =!= "\n" then j = j + 2
            else if c === ">" then return (
                normalizeURI unescapeString substring(s, i + 1, j - i - 1),
                j + 1)
            else if c === "<" or c === "\n" then return null
            else j = j + 1);
        null)
    else (
        parens := 0;
        while j < #s do (
            c = s#j;
            if c === "\\" and escapable#?(peek(s, j + 1)) then j = j + 2
            else if c === "(" then (parens = parens + 1; j = j + 1)
            else if c === ")" then (
                if parens < 1 then break;
                parens = parens - 1;
                j = j + 1)
            else if first ascii c <= 0x20 then break
            else j = j + 1);
        if j == i and peek(s, j) =!= ")" or parens != 0 then null
        else (normalizeURI unescapeString substring(s, i, j - i), j)))

-- (title, position after it) for the link title starting at i, or null
scanLinkTitle := (s, i) -> (
    o := peek(s, i);
    c := (
        if o === "\"" or o === "'" then o
        else if o === "(" then ")"
        else return null);
    j := i + 1;
    while j < #s do (
        d := s#j;
        if d === "\\" and j + 1 < #s then j = j + 2
        else if d === c then return (
            unescapeString substring(s, i + 1, j - i - 1), j + 1)
        else if o === "(" and d === "(" then return null
        else j = j + 1);
    null)

normalizeLabel := s -> caseFold replace(///[ \t\r\n]+///, " ",
    trimSpace substring(s, 1, #s - 2))

-- try to parse a link reference definition at the start of s, adding it to
-- refmap; returns the number of characters consumed
parseReference := (s, refmap) -> (
    labelEnd := scanLinkLabel(s, 0);
    if labelEnd === null or peek(s, labelEnd) =!= ":" then return 0;
    d := scanLinkDestination(s, spnl(s, labelEnd + 1));
    if d === null then return 0;
    i := d#1;
    beforeTitle := i;
    i = spnl(s, i);
    title := null;
    if i != beforeTitle then (
        t := scanLinkTitle(s, i);
        if t =!= null then (title = t#0; i = t#1));
    if title === null then i = beforeTitle;
    lineEnd := ///[ \t]*(?:\n|\z)///;
    e := lookingAt(lineEnd, s, i);
    if e === null and title =!= null then (
        -- maybe it's a valid definition without the title
        title = null;
        i = beforeTitle;
        e = lookingAt(lineEnd, s, i));
    if e === null then return 0;
    label := normalizeLabel substring(s, 0, labelEnd);
    if label === "" then return 0;
    if not refmap#?label then refmap#label = (d#0, title ?? "");
    i + #e)

-----------------------------------------------------------------------------
-- Inline structure (phase 2)
-----------------------------------------------------------------------------

-- inline nodes form a tree using doubly linked lists of children
newNode := (type, literal) -> (
    x := new MutableHashTable;
    x.type = type;
    x.literal = literal;
    x.parent = x.prev = x.next = x.first = x.last = null;
    x)

unlinkNode := x -> (
    if x.prev =!= null then x.prev.next = x.next
    else if x.parent =!= null then x.parent.first = x.next;
    if x.next =!= null then x.next.prev = x.prev
    else if x.parent =!= null then x.parent.last = x.prev;
    x.parent = x.prev = x.next = null)

appendChild := (x, y) -> (
    unlinkNode y;
    y.parent = x;
    if x.last =!= null then (x.last.next = y; y.prev = x.last; x.last = y)
    else x.first = x.last = y)

insertAfter := (x, y) -> (
    unlinkNode y;
    y.next = x.next;
    if y.next =!= null then y.next.prev = y
    else if x.parent =!= null then x.parent.last = y;
    y.prev = x;
    y.parent = x.parent;
    x.next = y)

-- move the siblings strictly between x and y (or after x, if y is null)
-- to the end of z's children
moveBetween := (x, y, z) -> (
    tmp := x.next;
    while tmp =!= null and tmp =!= y do (
        nxt := tmp.next;
        appendChild(z, tmp);
        tmp = nxt))

newLink := (type, dest, title) -> (
    x := newNode(type, null);
    x.destination = dest;
    x.title = title;
    x)

mainText := ///[^\n`\[\]\\!<&*_~]+///
domainLabel := ///[a-zA-Z0-9](?:[a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?///
emailAutolink := concatenate(///<([a-zA-Z0-9.!#$%&'*+/=?^_`{|}~-]+@///,
    domainLabel, ///(?:\.///, domainLabel, ")*)>")
uriAutolink := ///<[A-Za-z][A-Za-z0-9.+-]{1,31}:[^<>\x00-\x20]*>///

-- raw HTML
tagName := ///[A-Za-z][A-Za-z0-9-]*///
attributeValue := ///(?:[^"'=<>`\x00-\x20]+|'[^']*'|"[^"]*")///
attribute := concatenate(///(?:\s+[a-zA-Z_:][a-zA-Z0-9:._-]*///,
    ///(?:\s*=\s*///, attributeValue, ")?)")
openTagRest := tagName | attribute | ///*\s*/?>///
openTag := "<" | openTagRest
closeTag := "</" | tagName | ///\s*>///
htmlTag := concatenate("(?:", openTag, "|", closeTag, "|",
    ///<!-->|<!--->|<!--[\s\S]*?-->|///,           -- comment
    ///<\?[\s\S]*?\?>|///,                          -- processing instruction
    ///<![A-Za-z]+\s[^>]*>|///,                     -- declaration
    ///<!\[CDATA\[[\s\S]*?\]\]>)///)                -- CDATA section

-- GFM's extended autolinks
autolinkBoundary := set {" ", "\t", "\n", "\r", "*", "_", "~", "("}
autolinkStart := ///[ \t\r(](?:www\.|https?://|ftp://)///

-- the end of the domain starting at position i of s, or null if it's invalid
checkDomain := (s, i, allowShort) -> (
    j := i;
    periods := 0;
    (u1, u2) := (0, 0); -- underscores in the last two segments
    while j < #s do (
        c := s#j;
        if c === "_" then u2 = u2 + 1
        else if c === "." then (u1 = u2; u2 = 0; periods = periods + 1)
        else if not (c === "-" or alnum#?c or first ascii c >= 0x80) then break;
        j = j + 1);
    if j > i and u1 == 0 and u2 == 0 and (allowShort or periods > 0) then j)

-- trim trailing punctuation from the autolink s_{i..e-1}, returning the new e
autolinkDelim := (s, i, e) -> (
    opening := #select("\\(", substring(s, i, e - i));
    closing := #select("\\)", substring(s, i, e - i));
    while e > i do (
        c := s#(e - 1);
        if c === ")" then (
            if closing <= opening then break;
            closing = closing - 1;
            e = e - 1)
        else if member(c, {"?", "!", ".", ",", ":", "*", "_", "~"})
        then e = e - 1
        else if c === ";" then (
            -- exclude things that look like entity references
            k := e - 2;
            while k > i and alnum#?(s#k) do k = k - 1;
            e = if k < e - 2 and s#k === "&" then k else e - 1)
        else break);
    e)

-- parse the inlines of s, returning the root of the resulting tree
parseInlines := (subject, refmap) -> (
    n := #subject;
    pos := 0;
    root := newNode("root", null);
    delimiters := null; -- top of the delimiter stack
    brackets := null;   -- top of the bracket stack
    appendText := s -> appendChild(root, newNode("text", s));
    matchHere := re -> (
        m := regex(re, pos, 0, subject);
        if m =!= null then (pos = pos + m#0#1; substring(m#0, subject)));

    parseNewline := () -> (
        pos = pos + 1;
        l := root.last;
        if l =!= null and l.type === "text" and match(" \\z", l.literal) then (
            hard := match("  \\z", l.literal);
            l.literal = replace(" +\\z", "", l.literal);
            appendChild(root,
                newNode(if hard then "linebreak" else "softbreak", null)))
        else appendChild(root, newNode("softbreak", null));
        while peek(subject, pos) === " " do pos = pos + 1);

    parseBackslash := () -> (
        pos = pos + 1;
        c := peek(subject, pos);
        if c === "\n" then (
            pos = pos + 1;
            appendChild(root, newNode("linebreak", null));
            while peek(subject, pos) === " " do pos = pos + 1)
        else if escapable#?c then (
            pos = pos + 1;
            appendChild(root, newNode("escaped", c)))
        else appendText "\\");

    parseBackticks := () -> (
        ticks := matchHere "`+";
        afterOpen := pos;
        while (m := regex("`+", pos, subject)) =!= null do (
            pos = m#0#0 + m#0#1;
            if m#0#1 == #ticks then (
                s := substring(subject, afterOpen, m#0#0 - afterOpen);
                s = replace("\n", " ", s);
                if match("[^ ]", s) and s#0 === " " and s#-1 === " "
                then s = substring(s, 1, #s - 2);
                appendChild(root, newNode("code", s));
                return));
        pos = afterOpen;
        appendText ticks);

    handleDelim := c -> (
        start := pos;
        while peek(subject, pos) === c do pos = pos + 1;
        k := pos - start;
        before := if start == 0 then 10 else codePointBefore(subject, start);
        after := if pos >= n then 10 else codePointAt(subject, pos);
        (bSpace, bPunct) := (isUnicodeWhitespace before, isPunctuation before);
        (aSpace, aPunct) := (isUnicodeWhitespace after, isPunctuation after);
        left := not aSpace and (not aPunct or bSpace or bPunct);
        right := not bSpace and (not bPunct or aSpace or aPunct);
        (canOpen, canClose) := (
            if c === "_"
            then (
                left and (not right or bPunct),
                right and (not left or aPunct))
            else (left, right));
        x := newNode("text", substring(subject, start, k));
        appendChild(root, x);
        if (canOpen or canClose) and (c =!= "~" or k <= 2) then (
            d := new MutableHashTable;
            d.cc = c;
            d.numdelims = d.origdelims = k;
            d.node = x;
            d.previous = delimiters;
            d.next = null;
            d.canOpen = canOpen;
            d.canClose = canClose;
            if delimiters =!= null then delimiters.next = d;
            delimiters = d));

    removeDelimiter := d -> (
        if d.previous =!= null then d.previous.next = d.next;
        if d.next =!= null then d.next.previous = d.previous
        else delimiters = d.previous);

    removeDelimitersBetween := (bottom, top) -> (
        if bottom.next =!= top then (bottom.next = top; top.previous = bottom));

    processEmphasis := stackBottom -> (
        openersBottom := new MutableHashTable;
        closer := delimiters;
        while closer =!= null and closer.previous =!= stackBottom
        do closer = closer.previous;
        (opener, oldCloser, nextCloser, found, idx, x) := 6:null;
        while closer =!= null do (
            if not closer.canClose then closer = closer.next
            else (
                -- look back for the first matching opener
                idx = (closer.cc, closer.canOpen, closer.origdelims % 3);
                opener = closer.previous;
                found = false;
                bottom := if openersBottom#?idx
                then openersBottom#idx else stackBottom;
                while opener =!= null and opener =!= stackBottom
                and opener =!= bottom do (
                    if opener.cc === closer.cc and opener.canOpen and not (
                        (closer.canOpen or opener.canClose)
                        and closer.origdelims % 3 != 0
                        and (opener.origdelims + closer.origdelims) % 3 == 0)
                    then (found = true; break);
                    opener = opener.previous);
                oldCloser = closer;
                if not found then closer = closer.next
                else if closer.cc === "~" then (
                    if opener.origdelims == closer.origdelims then (
                        x = newNode("del", null);
                        moveBetween(opener.node, closer.node, x);
                        insertAfter(opener.node, x);
                        unlinkNode opener.node;
                        unlinkNode closer.node);
                    removeDelimitersBetween(opener, closer);
                    nextCloser = closer.next;
                    removeDelimiter opener;
                    removeDelimiter closer;
                    closer = nextCloser)
                else (
                    k := if closer.numdelims >= 2 and opener.numdelims >= 2
                    then 2 else 1;
                    opener.numdelims = opener.numdelims - k;
                    closer.numdelims = closer.numdelims - k;
                    opener.node.literal = substring(opener.node.literal, k);
                    closer.node.literal = substring(closer.node.literal, k);
                    x = newNode(if k == 1 then "emph" else "strong", null);
                    moveBetween(opener.node, closer.node, x);
                    insertAfter(opener.node, x);
                    removeDelimitersBetween(opener, closer);
                    if opener.numdelims == 0 then (
                        unlinkNode opener.node;
                        removeDelimiter opener);
                    if closer.numdelims == 0 then (
                        unlinkNode closer.node;
                        nextCloser = closer.next;
                        removeDelimiter closer;
                        closer = nextCloser));
                if not found then (
                    -- there are no openers for this kind of closer below here
                    openersBottom#idx = oldCloser.previous;
                    if not oldCloser.canOpen then removeDelimiter oldCloser)));
        while delimiters =!= null and delimiters =!= stackBottom
        do removeDelimiter delimiters);

    addBracket := (x, index, image) -> (
        if brackets =!= null then brackets.bracketAfter = true;
        b := new MutableHashTable;
        b.node = x;
        b.previous = brackets;
        b.previousDelimiter = delimiters;
        b.index = index;
        b.image = image;
        b.active = true;
        b.bracketAfter = false;
        brackets = b);

    parseOpenBracket := () -> (
        x := newNode("text", "[");
        appendChild(root, x);
        addBracket(x, pos, false);
        pos = pos + 1);

    parseBang := () -> (
        if peek(subject, pos + 1) === "[" then (
            x := newNode("text", "![");
            appendChild(root, x);
            addBracket(x, pos + 1, true);
            pos = pos + 2)
        else (appendText "!"; pos = pos + 1));

    parseCloseBracket := () -> (
        pos = pos + 1;
        startpos := pos;
        opener := brackets;
        if opener === null then return appendText "]";
        if not opener.active then (
            brackets = opener.previous;
            return appendText "]");
        (dest, title, matched) := (null, "", false);
        -- inline link?
        if peek(subject, pos) === "(" then (
            i := spnl(subject, pos + 1);
            d := scanLinkDestination(subject, i);
            if d =!= null then (
                i = d#1;
                j := spnl(subject, i);
                -- a title must be separated from the destination by whitespace
                if j > i and (t := scanLinkTitle(subject, j)) =!= null
                then (title = t#0; j = t#1);
                j = spnl(subject, j);
                if peek(subject, j) === ")" then (
                    pos = j + 1;
                    dest = d#0;
                    matched = true)));
        -- reference link?
        if not matched then (
            labelEnd := scanLinkLabel(subject, pos);
            len := if labelEnd === null then 0 else labelEnd - pos;
            reflabel := (
                if len > 2 then substring(subject, pos, len)
                else if not opener.bracketAfter
                then substring(subject, opener.index, startpos - opener.index));
            pos = pos + len;
            key := if reflabel =!= null then normalizeLabel reflabel;
            if refmap#?key then (
                (dest, title) = refmap#key;
                matched = true));
        if matched then (
            x := newLink(if opener.image then "image" else "link", dest, title);
            moveBetween(opener.node, null, x);
            appendChild(root, x);
            processEmphasis opener.previousDelimiter;
            brackets = opener.previous;
            unlinkNode opener.node;
            -- no links in links
            if not opener.image then (
                b := brackets;
                while b =!= null do (
                    if not b.image then b.active = false;
                    b = b.previous)))
        else (
            brackets = opener.previous;
            pos = startpos;
            appendText "]"));

    parseAutolink := () -> (
        m := matchHere emailAutolink;
        if m =!= null then (
            s := substring(m, 1, #m - 2);
            x := newLink("link", normalizeURI("mailto:" | s), "");
            appendChild(x, newNode("text", s));
            appendChild(root, x);
            return true);
        m = matchHere uriAutolink;
        if m =!= null then (
            s = substring(m, 1, #m - 2);
            x = newLink("link", normalizeURI s, "");
            appendChild(x, newNode("text", s));
            appendChild(root, x);
            return true);
        false);

    parseHtmlTag := () -> (
        m := matchHere htmlTag;
        if m =!= null then (appendChild(root, newNode("html", m)); true)
        else false);

    parseEntity := () -> (
        m := matchHere entityRe;
        if m === null then (appendText "&"; pos = pos + 1)
        else appendChild(root, newNode("escaped", decodeEntity m ?? m)));

    parseExtendedAutolink := () -> (
        if brackets =!= null
        or pos > 0 and not autolinkBoundary#?(subject#(pos - 1))
        then return false;
        www := lookingAt(///www\.///, subject, pos) =!= null;
        scheme := if www then ""
        else lookingAt("(?:https?|ftp)://", subject, pos);
        if scheme === null then return false;
        e := checkDomain(subject, pos + #scheme, not www);
        if e === null then return false;
        while e < n and not match(///[\s<]///, subject#e) do e = e + 1;
        e = autolinkDelim(subject, pos, e);
        if e <= pos + #scheme then return false;
        s := substring(subject, pos, e - pos);
        x := newLink("link",
            normalizeURI((if www then "http://" else "") | s), "");
        appendChild(x, newNode("text", s));
        appendChild(root, x);
        pos = e;
        true);

    parseString := () -> (
        m := regex(mainText, pos, 0, subject);
        len := m#0#1;
        -- stop before a possible extended autolink
        a := if brackets === null
        then regex(autolinkStart, pos, len - 1, subject);
        if a =!= null then len = a#0#0 + 1 - pos;
        appendText substring(subject, pos, len);
        pos = pos + len);

    while pos < n do (
        c := subject#pos;
        if c === "\n" then parseNewline()
        else if c === "\\" then parseBackslash()
        else if c === "`" then parseBackticks()
        else if c === "*" or c === "_" or c === "~" then handleDelim c
        else if c === "[" then parseOpenBracket()
        else if c === "!" then parseBang()
        else if c === "]" then parseCloseBracket()
        else if c === "<" then (
            if not parseAutolink() and not parseHtmlTag()
            then (appendText "<"; pos = pos + 1))
        else if c === "&" then parseEntity()
        else if member(c, {"w", "h", "f"}) and parseExtendedAutolink()
        then null
        else parseString());
    processEmphasis null;
    root)

-----------------------------------------------------------------------------
-- Block structure (phase 1)
-----------------------------------------------------------------------------

newBlock := (type, lineNumber) -> (
    b := new MutableHashTable;
    b.type = type;
    b.parent = null;
    b.children = new MutableList;
    b.open = true;
    b.content = new MutableList;
    b.startLine = b.endLine = lineNumber;
    b)

contentString := b -> concatenate toList b.content
lastChild := b -> b.children#(#b.children - 1)
setContent := (b, s) -> b.content = new MutableList from {s}

removeBlock := b -> b.parent.children = new MutableList from select(
    toList b.parent.children, c -> c =!= b)

canContain := (parentType, childType) -> (
    if member(parentType, {"document", "blockquote", "item"})
    then childType =!= "item"
    else parentType === "list" and childType === "item")

acceptsLines := type -> member(type, {"paragraph", "codeBlock", "htmlBlock"})

-- the parser state p keeps track of where we are in the current line

findNextNonspace := p -> (
    s := p.line;
    i := p.offset;
    cols := p.column;
    while isSpaceOrTab peek(s, i) do (
        cols = if s#i === " " then cols + 1 else cols + 4 - cols % 4;
        i = i + 1);
    p.blank = i == #s;
    p.nextNonspace = i;
    p.nextNonspaceColumn = cols;
    p.indent = cols - p.column;
    p.indented = p.indent >= 4)

advanceNextNonspace := p -> (
    p.offset = p.nextNonspace;
    p.column = p.nextNonspaceColumn;
    p.partiallyConsumedTab = false)

-- advance by count characters, or by count columns if columns is true
advanceOffset := (p, count, columns) -> (
    s := p.line;
    while count > 0 and p.offset < #s do (
        if s#(p.offset) === "\t" then (
            charsToTab := 4 - p.column % 4;
            if columns then (
                p.partiallyConsumedTab = charsToTab > count;
                charsToAdvance := min(charsToTab, count);
                p.column = p.column + charsToAdvance;
                if not p.partiallyConsumedTab then p.offset = p.offset + 1;
                count = count - charsToAdvance)
            else (
                p.partiallyConsumedTab = false;
                p.column = p.column + charsToTab;
                p.offset = p.offset + 1;
                count = count - 1))
        else (
            p.partiallyConsumedTab = false;
            p.offset = p.offset + 1;
            p.column = p.column + 1;
            count = count - 1)))

addLine := p -> (
    if p.partiallyConsumedTab then (
        -- add the rest of the tab as spaces
        p.offset = p.offset + 1;
        appendTo(p.tip.content, concatenate((4 - p.column % 4):" ")));
    appendTo(p.tip.content, substring(p.line, p.offset) | "\n"))

-- GFM tables
delimiterRow := ///\|?[ \t]*:?-+:?[ \t]*(?:\|[ \t]*:?-+:?[ \t]*)*\|?[ \t]*$///

splitRow := l -> (
    s := trimSpace l;
    if peek(s, 0) === "|" then s = substring(s, 1);
    cells := new MutableList;
    (start, i) := (0, 0);
    while i < #s do (
        if s#i === "\\" then i = i + 2
        else if s#i === "|" then (
            appendTo(cells, substring(s, start, i - start));
            i = start = i + 1)
        else i = i + 1);
    if start < #s then appendTo(cells, substring(s, start));
    apply(toList cells, c -> replace(///\\\|///, "|", trimSpace c)))

finalizers := new HashTable from {
    "paragraph" => (p, b) -> (
        s := contentString b;
        found := false;
        while peek(s, 0) === "[" and (k := parseReference(s, p.refmap)) > 0 do (
            s = substring(s, k);
            found = true);
        setContent(b, s);
        if found and match(///\A\s*\z///, s) then removeBlock b),
    "codeBlock" => (p, b) -> (
        s := contentString b;
        if b.fenced then (
            -- the first line is the info string
            k := (regex("\n", s))#0#0;
            b.info = unescapeString trimSpace substring(s, 0, k);
            b.literal = substring(s, k + 1))
        else (
            ls := lines s;
            while match(///\A[ \t]*\z///, last ls) do ls = drop(ls, -1);
            b.literal = concatenate apply(ls, l -> l | "\n");
            b.endLine = b.startLine + #ls - 1)),
    "htmlBlock" => (p, b) -> (
        b.literal = replace(///(\n *)+\z///, "", contentString b)),
    "item" => (p, b) -> (
        if #b.children > 0 then b.endLine = (lastChild b).endLine
        else b.endLine = b.startLine),
    "list" => (p, b) -> (
        -- a list is loose if any of its items, or any of their children,
        -- are separated by blank lines
        separated := L -> any(0 ..< #L - 1,
            i -> (L#i).endLine != (L#(i + 1)).startLine - 1);
        items := toList b.children;
        b.tight = not separated items
        and not any(items, item -> separated toList item.children);
        b.endLine = (last items).endLine),
    "table" => (p, b) -> (
        k := #b.align;
        b.rows = apply(toList b.content, l -> (
                cells := splitRow l;
                take(cells, k) | toList(max(0, k - #cells):""))))}

finalize := (p, b, lineNumber) -> (
    above := b.parent;
    b.open = false;
    b.endLine = lineNumber;
    if finalizers#?(b.type) then finalizers#(b.type)(p, b);
    p.tip = above)

closeUnmatchedBlocks := p -> (
    if not p.allClosed then (
        while p.oldtip =!= p.lastMatchedContainer do (
            above := p.oldtip.parent;
            finalize(p, p.oldtip, p.lineNumber - 1);
            p.oldtip = above);
        p.allClosed = true))

addChild := (p, type, offset) -> (
    while not canContain(p.tip.type, type)
    do finalize(p, p.tip, p.lineNumber - 1);
    b := newBlock(type, p.lineNumber);
    b.parent = p.tip;
    appendTo(p.tip.children, b);
    p.tip = b)

closingFence := ///(?:`{3,}|~{3,})(?=[ \t]*$)///

-- whether the current line continues an open block:
-- 0 = yes, 1 = no, 2 = yes, and we're done with this line
continuations := new HashTable from {
    "document" => (p, b) -> 0,
    "list" => (p, b) -> 0,
    "blockquote" => (p, b) -> (
        if not p.indented and peek(p.line, p.nextNonspace) === ">" then (
            advanceNextNonspace p;
            advanceOffset(p, 1, false);
            if isSpaceOrTab peek(p.line, p.offset)
            then advanceOffset(p, 1, true);
            0)
        else 1),
    "item" => (p, b) -> (
        if p.blank then (
            if #b.children == 0 then 1 -- blank line after empty list item
            else (advanceNextNonspace p; 0))
        else if p.indent >= b.markerOffset + b.padding then (
            advanceOffset(p, b.markerOffset + b.padding, true);
            0)
        else 1),
    "heading" => (p, b) -> 1,
    "thematicBreak" => (p, b) -> 1,
    "codeBlock" => (p, b) -> (
        if b.fenced then (
            m := if p.indent <= 3
            and peek(p.line, p.nextNonspace) === b.fenceChar
            then lookingAt(closingFence, p.line, p.nextNonspace);
            if m =!= null and #m >= b.fenceLength then (
                finalize(p, b, p.lineNumber);
                return 2);
            -- skip optional spaces of fence offset
            i := b.fenceOffset;
            while i > 0 and isSpaceOrTab peek(p.line, p.offset) do (
                advanceOffset(p, 1, true);
                i = i - 1);
            0)
        else if p.indent >= 4 then (advanceOffset(p, 4, true); 0)
        else if p.blank then (advanceNextNonspace p; 0)
        else 1),
    "htmlBlock" => (p, b) -> if p.blank and b.htmlBlockType >= 6 then 1 else 0,
    "paragraph" => (p, b) -> if p.blank then 1 else 0,
    "table" => (p, b) -> if p.blank then 1 else 0}

atxMarker := ///#{1,6}(?:[ \t]+|$)///
codeFence := ///`{3,}(?!.*`)|~{3,}///
setextLine := ///(?:=+|-+)[ \t]*$///
thematicBreak := ///(?:(?:\*[ \t]*){3,}|(?:_[ \t]*){3,}|(?:-[ \t]*){3,})$///
maybeSpecial := ///[#`~*+_=<>0-9|:-]///

blockTags := concatenate between("|", {
        "address", "article", "aside", "base", "basefont", "blockquote",
        "body", "caption", "center", "col", "colgroup", "dd", "details",
        "dialog", "dir", "div", "dl", "dt", "fieldset", "figcaption",
        "figure", "footer", "form", "frame", "frameset", "h[1-6]", "head",
        "header", "hr", "html", "iframe", "legend", "li", "link", "main",
        "menu", "menuitem", "nav", "noframes", "ol", "optgroup", "option",
        "p", "param", "section", "summary", "table", "tbody", "td", "tfoot",
        "th", "thead", "title", "tr", "track", "ul"})
htmlBlockOpen := {
    null,
    ///(?i)<(?:script|pre|style)(?:\s|>|$)///,
    ///<!--///,
    ///<\?///,
    ///<![A-Z]///,
    ///<!\[CDATA\[///,
    "(?i)</?(?:" | blockTags | ///)(?:\s|/?>|$)///,
    concatenate("(?i)(?:<(?!(?:script|style|pre)[\\s/>])", openTagRest,
        "|", closeTag, ///)\s*$///)}
htmlBlockClose := {
    null,
    ///(?i)</(?:script|pre|style)>///,
    ///-->///,
    ///\?>///,
    ///>///,
    ///\]\]>///}

parseListMarker := (p, container) -> (
    if p.indent >= 4 then return null;
    s := p.line;
    i := p.nextNonspace;
    data := new MutableHashTable;
    data.bulletChar = data.start = data.delimiter = null;
    data.markerOffset = p.indent;
    len := 1;
    c := peek(s, i);
    if member(c, {"*", "+", "-"}) then (
        data.listType = "bullet";
        data.bulletChar = c)
    else (
        m := regex(///(\d{1,9})([.)])///, i, 0, s);
        if m === null then return null;
        data.listType = "ordered";
        data.start = changeBase(substring(m#1, s), 10);
        data.delimiter = substring(m#2, s);
        len = m#0#1;
        -- only lists starting with 1 can interrupt a paragraph
        if container.type === "paragraph" and data.start != 1 then return null);
    -- make sure we have spaces after
    if not member(peek(s, i + len), {"", " ", "\t"}) then return null;
    -- if it interrupts a paragraph, make sure the first line isn't blank
    if container.type === "paragraph"
    and not match("[^ \t]", substring(s, i + len)) then return null;
    advanceNextNonspace p;
    advanceOffset(p, len, true);
    (startColumn, startOffset) := (p.column, p.offset);
    while (
        advanceOffset(p, 1, true);
        p.column - startColumn < 5 and isSpaceOrTab peek(s, p.offset)) do null;
    spaces := p.column - startColumn;
    if spaces >= 5 or spaces < 1 or peek(s, p.offset) === "" then (
        -- the item starts with indented code or is blank
        data.padding = len + 1;
        p.column = startColumn;
        p.offset = startOffset;
        if isSpaceOrTab peek(s, p.offset) then advanceOffset(p, 1, true))
    else data.padding = len + spaces;
    data)

-- each of these checks whether a new block starts on the current line:
-- 0 = no, 1 = yes, a container block, 2 = yes, a leaf block
blockStarts := {
    -- block quote
    (p, container) -> (
        if p.indented or peek(p.line, p.nextNonspace) =!= ">" then return 0;
        advanceNextNonspace p;
        advanceOffset(p, 1, false);
        if isSpaceOrTab peek(p.line, p.offset) then advanceOffset(p, 1, true);
        closeUnmatchedBlocks p;
        addChild(p, "blockquote", p.nextNonspace);
        1),
    -- ATX heading
    (p, container) -> (
        m := if not p.indented
        then lookingAt(atxMarker, p.line, p.nextNonspace);
        if m === null then return 0;
        advanceNextNonspace p;
        advanceOffset(p, #m, false);
        closeUnmatchedBlocks p;
        b := addChild(p, "heading", p.nextNonspace);
        b.level = #select("#", m);
        -- remove the optional closing sequence
        s := substring(p.line, p.offset);
        s = replace(///^[ \t]*#+[ \t]*$///, "", s);
        s = replace(///[ \t]+#+[ \t]*$///, "", s);
        setContent(b, s);
        advanceOffset(p, #p.line - p.offset, false);
        2),
    -- fenced code block
    (p, container) -> (
        m := if not p.indented
        then lookingAt(codeFence, p.line, p.nextNonspace);
        if m === null then return 0;
        closeUnmatchedBlocks p;
        b := addChild(p, "codeBlock", p.nextNonspace);
        b.fenced = true;
        b.fenceLength = #m;
        b.fenceChar = m#0;
        b.fenceOffset = p.indent;
        advanceNextNonspace p;
        advanceOffset(p, #m, false);
        2),
    -- HTML block
    (p, container) -> (
        if p.indented or peek(p.line, p.nextNonspace) =!= "<" then return 0;
        for t from 1 to 7 do (
            if lookingAt(htmlBlockOpen#t, p.line, p.nextNonspace) =!= null
            -- type 7 can't interrupt a paragraph
            -- (or be a lazy continuation line)
            and (t < 7 or container.type =!= "paragraph" and (
                    p.allClosed or p.blank or p.tip.type =!= "paragraph"))
            then (
                closeUnmatchedBlocks p;
                -- leading spaces are part of the HTML block
                b := addChild(p, "htmlBlock", p.offset);
                b.htmlBlockType = t;
                return 2));
        0),
    -- setext heading
    (p, container) -> (
        if p.indented or container.type =!= "paragraph" then return 0;
        m := lookingAt(setextLine, p.line, p.nextNonspace);
        if m === null then return 0;
        closeUnmatchedBlocks p;
        -- resolve reference link definitions
        s := contentString container;
        while peek(s, 0) === "[" and (k := parseReference(s, p.refmap)) > 0
        do s = substring(s, k);
        setContent(container, s);
        if s === "" then return 0;
        container.type = "heading";
        container.level = if m#0 === "=" then 1 else 2;
        advanceOffset(p, #p.line - p.offset, false);
        2),
    -- thematic break
    (p, container) -> (
        if p.indented
        or lookingAt(thematicBreak, p.line, p.nextNonspace) === null
        then return 0;
        closeUnmatchedBlocks p;
        addChild(p, "thematicBreak", p.nextNonspace);
        advanceOffset(p, #p.line - p.offset, false);
        2),
    -- list item
    (p, container) -> (
        if p.indented and container.type =!= "list" then return 0;
        data := parseListMarker(p, container);
        if data === null then return 0;
        closeUnmatchedBlocks p;
        -- add the list if needed
        if p.tip.type =!= "list"
        or p.tip.listType =!= data.listType
        or p.tip.delimiter =!= data.delimiter
        or p.tip.bulletChar =!= data.bulletChar then (
            l := addChild(p, "list", p.nextNonspace);
            scan(keys data, k -> l#k = data#k));
        item := addChild(p, "item", p.nextNonspace);
        scan(keys data, k -> item#k = data#k);
        1),
    -- indented code block
    (p, container) -> (
        if not p.indented or p.tip.type === "paragraph" or p.blank
        then return 0;
        advanceOffset(p, 4, true);
        closeUnmatchedBlocks p;
        b := addChild(p, "codeBlock", p.offset);
        b.fenced = false;
        2),
    -- table (the last line of the paragraph is the header row)
    (p, container) -> (
        if p.indented or container.type =!= "paragraph"
        or lookingAt(delimiterRow, p.line, p.nextNonspace) === null
        then return 0;
        paraLines := lines contentString container;
        header := splitRow last paraLines;
        align := apply(splitRow substring(p.line, p.nextNonspace), c -> (
                (l, r) := (c#0 === ":", c#-1 === ":");
                if l and r then "center"
                else if r then "right"
                else if l then "left"));
        if #header != #align then return 0;
        closeUnmatchedBlocks p;
        if #paraLines > 1 then (
            setContent(container,
                concatenate apply(drop(paraLines, -1), l -> l | "\n"));
            finalize(p, container, p.lineNumber - 1))
        else (
            removeBlock container;
            p.tip = container.parent);
        b := addChild(p, "table", p.nextNonspace);
        b.startLine = p.lineNumber - 1;
        b.header = header;
        b.align = align;
        advanceOffset(p, #p.line - p.offset, false);
        2)}

incorporateLine := (p, ln) -> (
    container := p.doc;
    p.oldtip = p.tip;
    p.offset = p.column = 0;
    p.blank = p.partiallyConsumedTab = false;
    p.lineNumber = p.lineNumber + 1;
    p.line = ln;
    -- descend through the open blocks, checking whether each continues
    while #container.children > 0 and (lastChild container).open do (
        container = lastChild container;
        findNextNonspace p;
        r := continuations#(container.type)(p, container);
        if r == 2 then return;
        if r == 1 then (container = container.parent; break));
    p.allClosed = container === p.oldtip;
    p.lastMatchedContainer = container;
    -- look for new block starts
    matchedLeaf := (
        container.type =!= "paragraph" and acceptsLines container.type);
    while not matchedLeaf do (
        findNextNonspace p;
        if not p.indented
        and not match(maybeSpecial, peek(ln, p.nextNonspace)) then (
            advanceNextNonspace p;
            break);
        s := 0;
        for f in blockStarts do if (s = f(p, container)) > 0 then break;
        if s == 0 then (advanceNextNonspace p; break);
        container = p.tip;
        if s == 2 then matchedLeaf = true);
    -- what remains of the line is text
    if not p.allClosed and not p.blank and p.tip.type === "paragraph"
    then addLine p -- lazy paragraph continuation
    else (
        closeUnmatchedBlocks p;
        t := container.type;
        if acceptsLines t then (
            addLine p;
            if t === "htmlBlock" and container.htmlBlockType <= 5
            and regex(htmlBlockClose#(container.htmlBlockType),
                p.offset, ln) =!= null
            then finalize(p, container, p.lineNumber))
        else if p.offset < #ln and not p.blank then (
            if t === "table"
            then appendTo(container.content, substring(ln, p.offset))
            else (
                addChild(p, "paragraph", p.offset);
                advanceNextNonspace p;
                addLine p))))

-----------------------------------------------------------------------------
-- Conversion to Hypertext
-----------------------------------------------------------------------------

emailRe := ///[A-Za-z0-9.+_-]+@[A-Za-z0-9_-]+(?:\.[A-Za-z0-9][A-Za-z0-9_-]*)+///

-- GFM's extended email autolinks
autolinkEmails := s -> (
    out := {};
    (last', i) := (0, 0);
    while (m := regex(emailRe, i, s)) =!= null do (
        e := substring(m#0, s);
        if match("[A-Za-z]\\z", e) then (
            out = out | {
                substring(s, last', m#0#0 - last'),
                ANCHOR {"href" => "mailto:" | normalizeURI e, e}};
            last' = m#0#0 + m#0#1);
        i = m#0#0 + m#0#1);
    select(append(out, substring(s, last')), x -> x =!= ""))

-- the text of an image description, used as its alt attribute
plainText := null
plainText = x -> concatenate (
    c := x.first;
    while c =!= null list (
        r := if member(c.type, {"text", "escaped", "code", "html"})
        then c.literal
        else if member(c.type, {"softbreak", "linebreak"}) then "\n"
        else plainText c;
        c = c.next;
        r))

convertInlines := null
mergeStrings := L -> (
    r := new MutableList;
    scan(L, y -> (
            if instance(y, String) and #r > 0 and instance(r#(#r - 1), String)
            then r#(#r - 1) = r#(#r - 1) | y
            else appendTo(r, y)));
    toList r)

convertInlines = (x, inLink) -> (
    out := new MutableList;
    text := new MutableList;
    flush := () -> if #text > 0 then (
        s := concatenate toList text;
        text = new MutableList;
        scan(if inLink then {s} else autolinkEmails s, y -> appendTo(out, y)));
    c := x.first;
    while c =!= null do (
        t := c.type;
        if t === "text" then appendTo(text, c.literal)
        else if t === "softbreak" then appendTo(text, "\n")
        -- email autolinks can't contain escaped characters or entities
        else if t === "escaped" then (flush(); appendTo(out, c.literal))
        -- like cmark-gfm, don't nest strong emphasis
        else if t === "strong" and x.type === "strong" then (
            flush();
            scan(convertInlines(c, inLink), y -> appendTo(out, y)))
        else (
            flush();
            title := if c.?title and c.title =!= ""
            then {"title" => c.title} else {};
            appendTo(out,
                if t === "linebreak" then BR{}
                else if t === "code" then CODE {c.literal}
                else if t === "html" then LITERAL {tagFilter c.literal}
                else if t === "emph"
                then new EM from convertInlines(c, inLink)
                else if t === "strong"
                then new STRONG from convertInlines(c, inLink)
                else if t === "del"
                then new DEL from convertInlines(c, inLink)
                else if t === "link" then new ANCHOR from join(
                    {"href" => c.destination}, title, convertInlines(c, true))
                -- TODO: c.destination is a URL, but html and markdown pass
                -- IMG's "src" through toURL, which treats it as a file path,
                -- so e.g. "/img.png" becomes "file:///img.png"
                else if t === "image" then new IMG from join(
                    {"src" => c.destination, "alt" => plainText c}, title)));
        c = c.next);
    flush();
    mergeStrings toList out)

inlines := (s, refmap) -> (
    convertInlines(parseInlines(trimSpace s, refmap), false))

headers := {HEADER1, HEADER2, HEADER3, HEADER4, HEADER5, HEADER6}

-- returns a list, so that paragraphs in tight lists can be spliced in
convertBlock := null
convertBlocks := (L, refmap, tight) -> (
    flatten apply(toList L, b -> convertBlock(b, refmap, tight)))

convertItem := (b, refmap, tight) -> (
    task := null;
    if #b.children > 0 and (b.children#0).type === "paragraph" then (
        s := contentString b.children#0;
        m := regex(///\A[ \t]*\[([ \txX])\](?=[ \t\n])///, s);
        if m =!= null then (
            task = member(substring(m#1, s), {"x", "X"});
            setContent(b.children#0, substring(s, m#0#1))));
    contents := convertBlocks(b.children, refmap, tight);
    if task =!= null then (
        box := {new INPUT from join(
                {"type" => "checkbox", "disabled" => ""},
                if task then {"checked" => ""} else {}), " "};
        contents = if tight then box | contents
        else prepend(
            new PARA from (box | toList contents#0), drop(contents, 1)));
    new LI from contents)

convertTable := (b, refmap) -> (
    cell := (T, s, a) -> new T from join(
        if a =!= null then {"style" => "text-align: " | a} else {},
        inlines(s, refmap));
    row := (T, cells) -> (
        new TR from apply(cells, b.align, (s, a) -> cell(T, s, a)));
    new TABLE from prepend(row(TH, b.header), apply(b.rows, r -> row(TD, r))))

convertBlock = (b, refmap, tight) -> (
    t := b.type;
    if t === "paragraph" then (
        if tight then inlines(contentString b, refmap)
        else {new PARA from inlines(contentString b, refmap)})
    else if t === "heading" then {
        new (headers#(b.level - 1)) from inlines(contentString b, refmap)}
    else if t === "thematicBreak" then {HR{}}
    else if t === "codeBlock" then (
        lang := if b.fenced then first separate(///[ \t]+///, b.info) else "";
        {PRE {new CODE from join(
                    if lang =!= "" then {"class" => "language-" | lang} else {},
                    {b.literal})}})
    else if t === "htmlBlock" then {LITERAL {tagFilter b.literal | "\n"}}
    else if t === "blockquote" then {
        new BLOCKQUOTE from convertBlocks(b.children, refmap, false)}
    else if t === "list" then {
        if b.listType === "bullet"
        then new UL from apply(toList b.children,
            c -> convertItem(c, refmap, b.tight))
        else new OL from prepend("start" => b.start,
            apply(toList b.children, c -> convertItem(c, refmap, b.tight)))}
    else if t === "table" then {convertTable(b, refmap)})

-----------------------------------------------------------------------------
-- fromMarkdown
-----------------------------------------------------------------------------

-- TODO: add options to turn off GFM's tag filter and extended autolinks
-- (e.g., TagFilter => false and ExtendedAutolinks => false) for strict
-- CommonMark.  The examples in the spec's CommonMark sections expect them
-- off, while those in its extension sections expect them on, so with these
-- options, all of its examples could pass (cmark-gfm's test suite enables
-- each extension only for its own examples).  See the notes on examples
-- 140-142, 145, 147, 616, 619, and 620 in Markdown/tests.
fromMarkdown = method()
fromMarkdown String := s -> (
    p := new MutableHashTable;
    p.doc = p.tip = newBlock("document", 1);
    p.refmap = new MutableHashTable;
    p.lineNumber = 0;
    p.allClosed = true;
    p.lastMatchedContainer = p.doc;
    L := separate("\r\n|\n|\r", replace("\\x00", utf8 {0xfffd}, s));
    if last L === "" then L = drop(L, -1);
    scan(L, ln -> incorporateLine(p, ln));
    while p.tip =!= null do finalize(p, p.tip, #L);
    new DIV from convertBlocks(p.doc.children, p.refmap, false))

-----------------------------------------------------------------------------
-- Documentation
-----------------------------------------------------------------------------

beginDocumentation()

doc ///
  Key
    Markdown
  Headline
    converting between Markdown and hypertext
  Description
    Text
      @HREF{"https://commonmark.org/", "Markdown"}@ is a lightweight markup
      language for formatted text.  This package provides two methods for
      converting between Markdown and Macaulay2's
      @TO2{"Text::Hypertext", "hypertext"}@: @TO fromMarkdown@, which parses
      @HREF{"https://github.github.com/gfm/", "GitHub Flavored Markdown"}@
      (GFM), and @TO markdown@ (also available using its synonym
      @CODE "toMarkdown"@), which goes the other way.
    Example
      x = fromMarkdown(
          "# Hello\n\nSome *emphasis* and a [link](https://macaulay2.com).")
      html x
      toMarkdown x
  Subnodes
    fromMarkdown
    markdown
///

doc ///
  Key
    fromMarkdown
    (fromMarkdown, String)
  Headline
    parse Markdown into hypertext
  Usage
    fromMarkdown s
  Inputs
    s:String -- containing GitHub Flavored Markdown
  Outputs
    :DIV -- containing the corresponding hypertext
  Description
    Text
      This method parses a string containing
      @HREF{"https://github.github.com/gfm/", "GitHub Flavored Markdown"}@
      (GFM), which is @HREF{"https://commonmark.org/", "CommonMark"}@
      together with a few extensions (tables, task lists, strikethrough,
      extended autolinks, and disallowed raw HTML).  It returns a @TO DIV@
      containing the corresponding hypertext.
    Example
      fromMarkdown "Some *emphasis*, **strong emphasis**, and ~~strikethrough~~"
      fromMarkdown "- [x] parse Markdown\n- [ ] write documentation"
      fromMarkdown "| a | b |\n| - | :-: |\n| 1 | 2 |"
    Text
      Markdown elements correspond to hypertext as follows.
    Code
      UL {
          LI {"paragraphs: ", TO PARA, ", except in tight lists, whose ",
              "items contain the paragraphs' contents directly"},
          LI {"headings: ", TO HEADER1, " through ", TO HEADER6},
          LI {"emphasis, strong emphasis, and strikethrough: ", TO EM, ", ",
              TO STRONG, ", and ", TO DEL},
          LI {"code spans: ", TO CODE},
          LI {"code blocks: ", TO PRE, " containing a ", TO CODE, ", with ",
              "class ", CODE "language-foo", " if the info string begins ",
              "with ", CODE "foo"},
          LI {"links and autolinks: ", TO ANCHOR},
          LI {"images: ", TO IMG},
          LI {"lists: ", TO UL, " or ", TO OL, " (with a ", CODE "start",
              " attribute) containing ", TO LI, "; task list items start ",
              "with a checkbox ", CODE "INPUT"},
          LI {"block quotes: ", TO BLOCKQUOTE},
          LI {"thematic breaks: ", TO HR},
          LI {"hard line breaks: ", TO BR, "; soft line breaks are kept as ",
              "newlines in strings"},
          LI {"tables: ", TO TABLE, " containing ", TO TR, ", ", TO TH,
              ", and ", TO TD, ", with alignment given by a ",
              CODE "text-align", " style"},
          LI {"raw HTML: ", TO LITERAL}}
    Text
      The GFM extensions are always enabled.  In particular, bare URLs and
      email addresses become links, and the tags @CODE "<script>"@,
      @CODE "<style>"@, @CODE "<title>"@, @CODE "<textarea>"@, @CODE "<xmp>"@,
      @CODE "<iframe>"@, @CODE "<noembed>"@, @CODE "<noframes>"@, and
      @CODE "<plaintext>"@ in raw HTML are escaped.
    Example
      fromMarkdown "See www.macaulay2.com <script>alert(1)</script>"
    Text
      The parser follows the strategy described in the appendix of the GFM
      spec and passes all of the examples in the spec, except for eight in
      its CommonMark sections whose expected output assumes that the
      extensions above are disabled.  The Unicode punctuation and case
      folding used for emphasis and link labels are approximations covering
      the most common scripts.

      Named character references (e.g., @CODE "&eacute;"@) are decoded using
      @HREF{"https://html.spec.whatwg.org/entities.json", "entities.json"}@
      from the @HREF{"https://html.spec.whatwg.org/", "HTML Standard"}@
      (copyright WHATWG, licensed under
      @HREF{"https://creativecommons.org/licenses/by/4.0/", "CC BY 4.0"}@).
  SeeAlso
    markdown
    html
///

doc ///
  Key
    markdown
  Headline
    convert hypertext to Markdown
  Usage
    markdown x
    toMarkdown x
  Inputs
    x:Hypertext
  Outputs
    :String -- containing Markdown
  Description
    Text
      This method (which is also available using its synonym
      @CODE "toMarkdown"@, for symmetry with @TO fromMarkdown@) returns a
      string containing Markdown corresponding to the given hypertext.
    Example
      toMarkdown PARA {
          "Some ", EM "emphasis", " and ", DEL "strikethrough", "."}
      toMarkdown UL {
          LI "first",
          LI {"second, with a ",
              ANCHOR {"href" => "https://macaulay2.com", "link"}}}
    Text
      Converting Markdown to hypertext and back gives equivalent Markdown
      for many, but not yet all, elements.
    Example
      s = "## A heading\n\n> A block quote with *emphasis*.\n"
      toMarkdown fromMarkdown s
      fromMarkdown oo === fromMarkdown s
    Text
      The behavior for particular types may be customized by installing new
      methods, e.g., to adjust the output for a different Markdown processor.
  SeeAlso
    fromMarkdown
///
