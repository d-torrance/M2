-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 198
assert same(md ///
| foo | bar |
| --- | --- |
| baz | bim |
///,
    DIV{TABLE{TR{TH{"foo"},TH{"bar"}},TR{TD{"baz"},TD{"bim"}}}})

-- example 199
assert same(md ///
| abc | defghi |
:-: | -----------:
bar | baz
///,
    DIV{
        TABLE{
            TR{
                TH{"style" => "text-align: center","abc"},
                TH{"style" => "text-align: right","defghi"}},
            TR{
                TD{"style" => "text-align: center","bar"},
                TD{"style" => "text-align: right","baz"}}}})

-- example 200
assert same(md ///
| f\|oo  |
| ------ |
| b `\|` az |
| b **\|** im |
///,
    DIV{
        TABLE{
            TR{TH{"f|oo"}},
            TR{TD{"b ",CODE{"|"}," az"}},
            TR{TD{"b ",STRONG{"|"}," im"}}}})

-- example 201
assert same(md ///
| abc | def |
| --- | --- |
| bar | baz |
> bar
///,
    DIV{
        TABLE{TR{TH{"abc"},TH{"def"}},TR{TD{"bar"},TD{"baz"}}},
        BLOCKQUOTE{PARA{"bar"}}})

-- example 202
assert same(md ///
| abc | def |
| --- | --- |
| bar | baz |
bar

bar
///,
    DIV{
        TABLE{
            TR{TH{"abc"},TH{"def"}},
            TR{TD{"bar"},TD{"baz"}},
            TR{TD{"bar"},TD{}}},
        PARA{"bar"}})

-- example 203
assert same(md ///
| abc | def |
| --- |
| bar |
///,
    DIV{PARA{"| abc | def |\n| --- |\n| bar |"}})

-- example 204
assert same(md ///
| abc | def |
| --- | --- |
| bar |
| bar | baz | boo |
///,
    DIV{
        TABLE{
            TR{TH{"abc"},TH{"def"}},
            TR{TD{"bar"},TD{}},
            TR{TD{"bar"},TD{"baz"}}}})

-- example 205
assert same(md ///
| abc | def |
| --- | --- |
///,
    DIV{TABLE{TR{TH{"abc"},TH{"def"}}}})
