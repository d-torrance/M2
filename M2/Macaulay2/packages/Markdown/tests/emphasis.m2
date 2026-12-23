-- Examples from the GitHub Flavored Markdown spec, version 0.29-gfm
-- (https://github.github.com/gfm/), which is licensed under CC BY-SA 4.0
-- (https://creativecommons.org/licenses/by-sa/4.0/).

-- the input starts on the line after the opening ///
md := s -> fromMarkdown substring(s, 1)
-- Hypertext has no == method
same := (x, y) -> BinaryOperation(symbol ===, x, y)

-- example 360
assert same(md ///
*foo bar*
///,
    DIV{PARA{EM{"foo bar"}}})

-- example 361
assert same(md ///
a * foo bar*
///,
    DIV{PARA{"a * foo bar*"}})

-- example 362
assert same(md ///
a*"foo"*
///,
    DIV{PARA{"a*\"foo\"*"}})

-- example 363
assert same(md ///
* a *
///,
    DIV{PARA{"* a *"}})

-- example 364
assert same(md ///
foo*bar*
///,
    DIV{PARA{"foo",EM{"bar"}}})

-- example 365
assert same(md ///
5*6*78
///,
    DIV{PARA{"5",EM{"6"},"78"}})

-- example 366
assert same(md ///
_foo bar_
///,
    DIV{PARA{EM{"foo bar"}}})

-- example 367
assert same(md ///
_ foo bar_
///,
    DIV{PARA{"_ foo bar_"}})

-- example 368
assert same(md ///
a_"foo"_
///,
    DIV{PARA{"a_\"foo\"_"}})

-- example 369
assert same(md ///
foo_bar_
///,
    DIV{PARA{"foo_bar_"}})

-- example 370
assert same(md ///
5_6_78
///,
    DIV{PARA{"5_6_78"}})

-- example 371
assert same(md ///
пристаням_стремятся_
///,
    DIV{PARA{"пристаням_стремятся_"}})

-- example 372
assert same(md ///
aa_"bb"_cc
///,
    DIV{PARA{"aa_\"bb\"_cc"}})

-- example 373
assert same(md ///
foo-_(bar)_
///,
    DIV{PARA{"foo-",EM{"(bar)"}}})

-- example 374
assert same(md ///
_foo*
///,
    DIV{PARA{"_foo*"}})

-- example 375
assert same(md ///
*foo bar *
///,
    DIV{PARA{"*foo bar *"}})

-- example 376
assert same(md ///
*foo bar
*
///,
    DIV{PARA{"*foo bar\n*"}})

-- example 377
assert same(md ///
*(*foo)
///,
    DIV{PARA{"*(*foo)"}})

-- example 378
assert same(md ///
*(*foo*)*
///,
    DIV{PARA{EM{"(",EM{"foo"},")"}}})

-- example 379
assert same(md ///
*foo*bar
///,
    DIV{PARA{EM{"foo"},"bar"}})

-- example 380
assert same(md ///
_foo bar _
///,
    DIV{PARA{"_foo bar _"}})

-- example 381
assert same(md ///
_(_foo)
///,
    DIV{PARA{"_(_foo)"}})

-- example 382
assert same(md ///
_(_foo_)_
///,
    DIV{PARA{EM{"(",EM{"foo"},")"}}})

-- example 383
assert same(md ///
_foo_bar
///,
    DIV{PARA{"_foo_bar"}})

-- example 384
assert same(md ///
_пристаням_стремятся
///,
    DIV{PARA{"_пристаням_стремятся"}})

-- example 385
assert same(md ///
_foo_bar_baz_
///,
    DIV{PARA{EM{"foo_bar_baz"}}})

-- example 386
assert same(md ///
_(bar)_.
///,
    DIV{PARA{EM{"(bar)"},"."}})

-- example 387
assert same(md ///
**foo bar**
///,
    DIV{PARA{STRONG{"foo bar"}}})

-- example 388
assert same(md ///
** foo bar**
///,
    DIV{PARA{"** foo bar**"}})

-- example 389
assert same(md ///
a**"foo"**
///,
    DIV{PARA{"a**\"foo\"**"}})

-- example 390
assert same(md ///
foo**bar**
///,
    DIV{PARA{"foo",STRONG{"bar"}}})

-- example 391
assert same(md ///
__foo bar__
///,
    DIV{PARA{STRONG{"foo bar"}}})

-- example 392
assert same(md ///
__ foo bar__
///,
    DIV{PARA{"__ foo bar__"}})

-- example 393
assert same(md ///
__
foo bar__
///,
    DIV{PARA{"__\nfoo bar__"}})

-- example 394
assert same(md ///
a__"foo"__
///,
    DIV{PARA{"a__\"foo\"__"}})

-- example 395
assert same(md ///
foo__bar__
///,
    DIV{PARA{"foo__bar__"}})

-- example 396
assert same(md ///
5__6__78
///,
    DIV{PARA{"5__6__78"}})

-- example 397
assert same(md ///
пристаням__стремятся__
///,
    DIV{PARA{"пристаням__стремятся__"}})

-- example 398
assert same(md ///
__foo, __bar__, baz__
///,
    DIV{PARA{STRONG{"foo, bar, baz"}}})

-- example 399
assert same(md ///
foo-__(bar)__
///,
    DIV{PARA{"foo-",STRONG{"(bar)"}}})

-- example 400
assert same(md ///
**foo bar **
///,
    DIV{PARA{"**foo bar **"}})

-- example 401
assert same(md ///
**(**foo)
///,
    DIV{PARA{"**(**foo)"}})

-- example 402
assert same(md ///
*(**foo**)*
///,
    DIV{PARA{EM{"(",STRONG{"foo"},")"}}})

-- example 403
assert same(md ///
**Gomphocarpus (*Gomphocarpus physocarpus*, syn.
*Asclepias physocarpa*)**
///,
    DIV{
        PARA{
            STRONG{
                "Gomphocarpus (",
                EM{"Gomphocarpus physocarpus"},
                ", syn.\n",
                EM{"Asclepias physocarpa"},
                ")"}}})

-- example 404
assert same(md ///
**foo "*bar*" foo**
///,
    DIV{PARA{STRONG{"foo \"",EM{"bar"},"\" foo"}}})

-- example 405
assert same(md ///
**foo**bar
///,
    DIV{PARA{STRONG{"foo"},"bar"}})

-- example 406
assert same(md ///
__foo bar __
///,
    DIV{PARA{"__foo bar __"}})

-- example 407
assert same(md ///
__(__foo)
///,
    DIV{PARA{"__(__foo)"}})

-- example 408
assert same(md ///
_(__foo__)_
///,
    DIV{PARA{EM{"(",STRONG{"foo"},")"}}})

-- example 409
assert same(md ///
__foo__bar
///,
    DIV{PARA{"__foo__bar"}})

-- example 410
assert same(md ///
__пристаням__стремятся
///,
    DIV{PARA{"__пристаням__стремятся"}})

-- example 411
assert same(md ///
__foo__bar__baz__
///,
    DIV{PARA{STRONG{"foo__bar__baz"}}})

-- example 412
assert same(md ///
__(bar)__.
///,
    DIV{PARA{STRONG{"(bar)"},"."}})

-- example 413
assert same(md ///
*foo [bar](/url)*
///,
    DIV{PARA{EM{"foo ",ANCHOR{"href" => "/url","bar"}}}})

-- example 414
assert same(md ///
*foo
bar*
///,
    DIV{PARA{EM{"foo\nbar"}}})

-- example 415
assert same(md ///
_foo __bar__ baz_
///,
    DIV{PARA{EM{"foo ",STRONG{"bar"}," baz"}}})

-- example 416
assert same(md ///
_foo _bar_ baz_
///,
    DIV{PARA{EM{"foo ",EM{"bar"}," baz"}}})

-- example 417
assert same(md ///
__foo_ bar_
///,
    DIV{PARA{EM{EM{"foo"}," bar"}}})

-- example 418
assert same(md ///
*foo *bar**
///,
    DIV{PARA{EM{"foo ",EM{"bar"}}}})

-- example 419
assert same(md ///
*foo **bar** baz*
///,
    DIV{PARA{EM{"foo ",STRONG{"bar"}," baz"}}})

-- example 420
assert same(md ///
*foo**bar**baz*
///,
    DIV{PARA{EM{"foo",STRONG{"bar"},"baz"}}})

-- example 421
assert same(md ///
*foo**bar*
///,
    DIV{PARA{EM{"foo**bar"}}})

-- example 422
assert same(md ///
***foo** bar*
///,
    DIV{PARA{EM{STRONG{"foo"}," bar"}}})

-- example 423
assert same(md ///
*foo **bar***
///,
    DIV{PARA{EM{"foo ",STRONG{"bar"}}}})

-- example 424
assert same(md ///
*foo**bar***
///,
    DIV{PARA{EM{"foo",STRONG{"bar"}}}})

-- example 425
assert same(md ///
foo***bar***baz
///,
    DIV{PARA{"foo",EM{STRONG{"bar"}},"baz"}})

-- example 426
assert same(md ///
foo******bar*********baz
///,
    DIV{PARA{"foo",STRONG{"bar"},"***baz"}})

-- example 427
assert same(md ///
*foo **bar *baz* bim** bop*
///,
    DIV{PARA{EM{"foo ",STRONG{"bar ",EM{"baz"}," bim"}," bop"}}})

-- example 428
assert same(md ///
*foo [*bar*](/url)*
///,
    DIV{PARA{EM{"foo ",ANCHOR{"href" => "/url",EM{"bar"}}}}})

-- example 429
assert same(md ///
** is not an empty emphasis
///,
    DIV{PARA{"** is not an empty emphasis"}})

-- example 430
assert same(md ///
**** is not an empty strong emphasis
///,
    DIV{PARA{"**** is not an empty strong emphasis"}})

-- example 431
assert same(md ///
**foo [bar](/url)**
///,
    DIV{PARA{STRONG{"foo ",ANCHOR{"href" => "/url","bar"}}}})

-- example 432
assert same(md ///
**foo
bar**
///,
    DIV{PARA{STRONG{"foo\nbar"}}})

-- example 433
assert same(md ///
__foo _bar_ baz__
///,
    DIV{PARA{STRONG{"foo ",EM{"bar"}," baz"}}})

-- example 434
assert same(md ///
__foo __bar__ baz__
///,
    DIV{PARA{STRONG{"foo bar baz"}}})

-- example 435
assert same(md ///
____foo__ bar__
///,
    DIV{PARA{STRONG{"foo bar"}}})

-- example 436
assert same(md ///
**foo **bar****
///,
    DIV{PARA{STRONG{"foo bar"}}})

-- example 437
assert same(md ///
**foo *bar* baz**
///,
    DIV{PARA{STRONG{"foo ",EM{"bar"}," baz"}}})

-- example 438
assert same(md ///
**foo*bar*baz**
///,
    DIV{PARA{STRONG{"foo",EM{"bar"},"baz"}}})

-- example 439
assert same(md ///
***foo* bar**
///,
    DIV{PARA{STRONG{EM{"foo"}," bar"}}})

-- example 440
assert same(md ///
**foo *bar***
///,
    DIV{PARA{STRONG{"foo ",EM{"bar"}}}})

-- example 441
assert same(md ///
**foo *bar **baz**
bim* bop**
///,
    DIV{PARA{STRONG{"foo ",EM{"bar ",STRONG{"baz"},"\nbim"}," bop"}}})

-- example 442
assert same(md ///
**foo [*bar*](/url)**
///,
    DIV{PARA{STRONG{"foo ",ANCHOR{"href" => "/url",EM{"bar"}}}}})

-- example 443
assert same(md ///
__ is not an empty emphasis
///,
    DIV{PARA{"__ is not an empty emphasis"}})

-- example 444
assert same(md ///
____ is not an empty strong emphasis
///,
    DIV{PARA{"____ is not an empty strong emphasis"}})

-- example 445
assert same(md ///
foo ***
///,
    DIV{PARA{"foo ***"}})

-- example 446
assert same(md ///
foo *\**
///,
    DIV{PARA{"foo ",EM{"*"}}})

-- example 447
assert same(md ///
foo *_*
///,
    DIV{PARA{"foo ",EM{"_"}}})

-- example 448
assert same(md ///
foo *****
///,
    DIV{PARA{"foo *****"}})

-- example 449
assert same(md ///
foo **\***
///,
    DIV{PARA{"foo ",STRONG{"*"}}})

-- example 450
assert same(md ///
foo **_**
///,
    DIV{PARA{"foo ",STRONG{"_"}}})

-- example 451
assert same(md ///
**foo*
///,
    DIV{PARA{"*",EM{"foo"}}})

-- example 452
assert same(md ///
*foo**
///,
    DIV{PARA{EM{"foo"},"*"}})

-- example 453
assert same(md ///
***foo**
///,
    DIV{PARA{"*",STRONG{"foo"}}})

-- example 454
assert same(md ///
****foo*
///,
    DIV{PARA{"***",EM{"foo"}}})

-- example 455
assert same(md ///
**foo***
///,
    DIV{PARA{STRONG{"foo"},"*"}})

-- example 456
assert same(md ///
*foo****
///,
    DIV{PARA{EM{"foo"},"***"}})

-- example 457
assert same(md ///
foo ___
///,
    DIV{PARA{"foo ___"}})

-- example 458
assert same(md ///
foo _\__
///,
    DIV{PARA{"foo ",EM{"_"}}})

-- example 459
assert same(md ///
foo _*_
///,
    DIV{PARA{"foo ",EM{"*"}}})

-- example 460
assert same(md ///
foo _____
///,
    DIV{PARA{"foo _____"}})

-- example 461
assert same(md ///
foo __\___
///,
    DIV{PARA{"foo ",STRONG{"_"}}})

-- example 462
assert same(md ///
foo __*__
///,
    DIV{PARA{"foo ",STRONG{"*"}}})

-- example 463
assert same(md ///
__foo_
///,
    DIV{PARA{"_",EM{"foo"}}})

-- example 464
assert same(md ///
_foo__
///,
    DIV{PARA{EM{"foo"},"_"}})

-- example 465
assert same(md ///
___foo__
///,
    DIV{PARA{"_",STRONG{"foo"}}})

-- example 466
assert same(md ///
____foo_
///,
    DIV{PARA{"___",EM{"foo"}}})

-- example 467
assert same(md ///
__foo___
///,
    DIV{PARA{STRONG{"foo"},"_"}})

-- example 468
assert same(md ///
_foo____
///,
    DIV{PARA{EM{"foo"},"___"}})

-- example 469
assert same(md ///
**foo**
///,
    DIV{PARA{STRONG{"foo"}}})

-- example 470
assert same(md ///
*_foo_*
///,
    DIV{PARA{EM{EM{"foo"}}}})

-- example 471
assert same(md ///
__foo__
///,
    DIV{PARA{STRONG{"foo"}}})

-- example 472
assert same(md ///
_*foo*_
///,
    DIV{PARA{EM{EM{"foo"}}}})

-- example 473
assert same(md ///
****foo****
///,
    DIV{PARA{STRONG{"foo"}}})

-- example 474
assert same(md ///
____foo____
///,
    DIV{PARA{STRONG{"foo"}}})

-- example 475
assert same(md ///
******foo******
///,
    DIV{PARA{STRONG{"foo"}}})

-- example 476
assert same(md ///
***foo***
///,
    DIV{PARA{EM{STRONG{"foo"}}}})

-- example 477
assert same(md ///
_____foo_____
///,
    DIV{PARA{EM{STRONG{"foo"}}}})

-- example 478
assert same(md ///
*foo _bar* baz_
///,
    DIV{PARA{EM{"foo _bar"}," baz_"}})

-- example 479
assert same(md ///
*foo __bar *baz bim__ bam*
///,
    DIV{PARA{EM{"foo ",STRONG{"bar *baz bim"}," bam"}}})

-- example 480
assert same(md ///
**foo **bar baz**
///,
    DIV{PARA{"**foo ",STRONG{"bar baz"}}})

-- example 481
assert same(md ///
*foo *bar baz*
///,
    DIV{PARA{"*foo ",EM{"bar baz"}}})

-- example 482
assert same(md ///
*[bar*](/url)
///,
    DIV{PARA{"*",ANCHOR{"href" => "/url","bar*"}}})

-- example 483
assert same(md ///
_foo [bar_](/url)
///,
    DIV{PARA{"_foo ",ANCHOR{"href" => "/url","bar_"}}})

-- example 484
assert same(md ///
*<img src="foo" title="*"/>
///,
    DIV{PARA{"*",LITERAL{"<img src=\"foo\" title=\"*\"/>"}}})

-- example 485
assert same(md ///
**<a href="**">
///,
    DIV{PARA{"**",LITERAL{"<a href=\"**\">"}}})

-- example 486
assert same(md ///
__<a href="__">
///,
    DIV{PARA{"__",LITERAL{"<a href=\"__\">"}}})

-- example 487
assert same(md ///
*a `*`*
///,
    DIV{PARA{EM{"a ",CODE{"*"}}}})

-- example 488
assert same(md ///
_a `_`_
///,
    DIV{PARA{EM{"a ",CODE{"_"}}}})

-- example 489
assert same(md ///
**a<http://foo.bar/?q=**>
///,
    DIV{
        PARA{
            "**a",
            ANCHOR{"href" => "http://foo.bar/?q=**","http://foo.bar/?q=**"}}})

-- example 490
assert same(md ///
__a<http://foo.bar/?q=__>
///,
    DIV{
        PARA{
            "__a",
            ANCHOR{"href" => "http://foo.bar/?q=__","http://foo.bar/?q=__"}}})

-- example 491
assert same(md ///
~~Hi~~ Hello, world!
///,
    DIV{PARA{DEL{"Hi"}," Hello, world!"}})

-- example 492
assert same(md ///
This ~~has a

new paragraph~~.
///,
    DIV{PARA{"This ~~has a"},PARA{"new paragraph~~."}})
