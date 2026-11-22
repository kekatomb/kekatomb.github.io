import Site.Html
import Site.Post
import Site.Markdown.ToHtml
import Site.Pages
import Site.Art
import Site.LastFm
import Site.Env
import Site.GitHub

/-!
# Tests

Each `#guard` is evaluated when this module compiles, so a failing check
makes `lake build` fail.
-/

namespace Site.Tests
open Site Markdown

/-! ## Blocks -/
#guard render "# Hello *world* #" == "<h1>Hello <em>world</em></h1>\n"
#guard render "###### six" == "<h6>six</h6>\n"
-- margin notes: `^[…]`, parsed like any inline text, links included
#guard render "a^[see *this* and [that](/x)] b" ==
  "<p>a<span class=\"note-anchor\"><span class=\"note-ref\" aria-hidden=\"true\"></span><small class=\"sidenote\"><span class=\"note-cover\" aria-hidden=\"true\"></span><span class=\"sidenote-text\">see <em>this</em> and <a href=\"/x\">that</a></span></small><small class=\"note-room\" aria-hidden=\"true\">see this and that</small></span> b</p>\n"
#guard render "2^[unclosed" == "<p>2^[unclosed</p>\n"
#guard render "x^2 and [y](/z)" == "<p>x^2 and <a href=\"/z\">y</a></p>\n"
-- footnotes: bracketed links, numbered by first reference, listed at the end
-- with links back; the first reference to each carries the back link's target
#guard render "b[^z] a[^y] c[^z]\n\n[^y]: Why.\n[^z]: Zed\n  continued." ==
  "<p>b<a href=\"#fn-z\" class=\"footnote-ref\" aria-label=\"Footnote 1\" id=\"fnref-z\">[1]</a> " ++
  "a<a href=\"#fn-y\" class=\"footnote-ref\" aria-label=\"Footnote 2\" id=\"fnref-y\">[2]</a> " ++
  "c<a href=\"#fn-z\" class=\"footnote-ref\" aria-label=\"Footnote 1\">[1]</a></p>\n" ++
  "<section class=\"footnotes\" id=\"footnotes\" aria-label=\"Footnotes\"><ol><li id=\"fn-z\">Zed\ncontinued. " ++
  "<a href=\"#fnref-z\" class=\"footnote-back\" aria-label=\"Back to the text of footnote 1\">↩</a></li>\n" ++
  "<li id=\"fn-y\">Why. " ++
  "<a href=\"#fnref-y\" class=\"footnote-back\" aria-label=\"Back to the text of footnote 2\">↩</a></li>\n" ++
  "</ol>\n</section>\n"
-- undefined: left as written; unreferenced: left out; no footnotes, no list
#guard render "a[^nope]\n\n[^unused]: x" == "<p>a[^nope]</p>\n"
#guard render "[^ x] and [^]" == "<p>[^ x] and [^]</p>\n"
-- an image in a note: shown in the note, and taking up room in its copy
#guard render "a^[![A cat](/c.png)]" ==
  "<p>a<span class=\"note-anchor\"><span class=\"note-ref\" aria-hidden=\"true\"></span><small class=\"sidenote\"><span class=\"note-cover\" aria-hidden=\"true\"></span><span class=\"sidenote-text\"><img src=\"/c.png\" alt=\"A cat\"></span></small><small class=\"note-room\" aria-hidden=\"true\"><img src=\"/c.png\" alt=\"\"></small></span></p>\n"
-- a note in a heading stays out of its id and the table of contents
#guard (toHtmlWithToc (parse "## One^[n]")).2.map (·.id) == ["one"]
#guard render "####### seven" == "<p>####### seven</p>\n"
#guard render "one\ntwo\n\nthree" == "<p>one\ntwo</p>\n<p>three</p>\n"
#guard render "```lean\ndef x := 1 < 2\n```" ==
  "<div class=\"codeblock\"><div class=\"codeblock-bar\">lean</div>\n<pre><code class=\"language-lean\"><span class=\"tok-k\">def</span> x := <span class=\"tok-n\">1</span> &lt; <span class=\"tok-n\">2</span></code></pre>\n</div>\n"
-- syntax highlighting: comments, strings (escapes and all), numbers, keywords
-- and capitalised names; names with digits in them stay names
def hl (lang code : String) : String := String.join ((Highlight.toHtml (some lang) code).map Html.render)
#guard hl "lean" "-- hi\nx1 : Nat" ==
  "<span class=\"tok-c\">-- hi</span>\nx1 : <span class=\"tok-t\">Nat</span>"
#guard hl "lean" "/- a\nb -/ rfl" == "<span class=\"tok-c\">/- a\nb -/</span> <span class=\"tok-k\">rfl</span>"
#guard hl "js" "const s = \"a\\\"b\"; // c" ==
  "<span class=\"tok-k\">const</span> s = <span class=\"tok-s\">&quot;a\\&quot;b&quot;</span>; <span class=\"tok-c\">// c</span>"
#guard hl "py" "x = 0x1F" == "x = <span class=\"tok-n\">0x1F</span>"
#guard hl "lean" "foo? bar!" == "foo? bar!"
-- a language it doesn't know, or none: plain
#guard hl "brainfuck" "+[-]" == "+[-]"
#guard String.join ((Highlight.toHtml none "def x").map Html.render) == "def x"
#guard render "```\n# not a heading\n\n*raw*\n```" ==
  "<div class=\"codeblock\"><pre><code># not a heading\n\n*raw*</code></pre>\n</div>\n"
#guard render "> quote\n> # head" == "<blockquote><p>quote</p>\n<h1>head</h1>\n</blockquote>\n"
#guard render "- a\n- b\n  more\n\n- c" == "<ul><li>a</li>\n<li>b\nmore</li>\n<li>c</li>\n</ul>\n"
#guard render "3. x\n4. y" == "<ol start=\"3\"><li>x</li>\n<li>y</li>\n</ol>\n"
#guard render "1. x" == "<ol><li>x</li>\n</ol>\n"
#guard render "---" == "<hr>\n"
#guard render "* * *\n* item" == "<hr>\n<ul><li>item</li>\n</ul>\n"
#guard render "para\n# heading" == "<p>para</p>\n<h1>heading</h1>\n"

/-! ## Inlines -/
#guard render "*a **b** c*" == "<p><em>a <strong>b</strong> c</em></p>\n"
#guard render "_x_ and __y__" == "<p><em>x</em> and <strong>y</strong></p>\n"
#guard render "a ***b*** c" == "<p>a <strong><em>b</em></strong> c</p>\n"
#guard render "***b*** then **c *d* e**" ==
  "<p><strong><em>b</em></strong> then <strong>c <em>d</em> e</strong></p>\n"
#guard render "snake_case_name" == "<p>snake_case_name</p>\n"
#guard render "a * b * c" == "<p>a * b * c</p>\n"
#guard render "unclosed *star and [bracket" == "<p>unclosed *star and [bracket</p>\n"
#guard render "\\*not em\\*" == "<p>*not em*</p>\n"
#guard render "`a < b` and `` x`y ``" == "<p><code>a &lt; b</code> and <code>x`y</code></p>\n"
#guard render "`*no em*`" == "<p><code>*no em*</code></p>\n"
#guard render "a  \nb" == "<p>a<br>b</p>\n"
#guard render "a\\\nb" == "<p>a<br>b</p>\n"
#guard render "[x *y*](https://e.org \"title\")" == "<p><a href=\"https://e.org\">x <em>y</em></a></p>\n"
#guard render "[w](https://en.wikipedia.org/wiki/Lean_(proof_assistant))" ==
  "<p><a href=\"https://en.wikipedia.org/wiki/Lean_(proof_assistant)\">w</a></p>\n"
#guard render "![alt text](/img.png)" == "<p><img src=\"/img.png\" alt=\"alt text\"></p>\n"

/-! ## No JavaScript from content: only the scripts the templates name -/
#guard render "<script>alert(1)</script>" == "<p>&lt;script&gt;alert(1)&lt;/script&gt;</p>\n"
#guard render "<img src=x onerror=alert(1)>" == "<p>&lt;img src=x onerror=alert(1)&gt;</p>\n"
#guard render "[a](javascript:alert(1))" == "<p><a href=\"#\">a</a></p>\n"
#guard render "[a](JaVaScRiPt:alert(1))" == "<p><a href=\"#\">a</a></p>\n"
#guard render "[a](data:text/html,hi)" == "<p><a href=\"#\">a</a></p>\n"
#guard render "![a](vbscript:x)" == "<p><img src=\"#\" alt=\"a\"></p>\n"
#guard render "[a](\"onmouseover=\"x)" == "<p><a href=\"&quot;onmouseover=&quot;x\">a</a></p>\n"
#guard render "[m](mailto:me@example.org) [r](../up)" ==
  "<p><a href=\"mailto:me@example.org\">m</a> <a href=\"../up\">r</a></p>\n"
#guard Html.render (.elem "script" [] [.text "alert(1)"]) == "alert(1)"
-- scripts: only the allowed ones, and only with `data-` settings; the site's
-- own deferred, others without cookies
#guard Html.render (.script "https://evil.example/x.js" [("data-a", "b")]) == ""
#guard Html.render (.script "/evil.js" []) == ""
#guard Html.render (.script "/site.js" [("data-lastfm-key", "k"), ("onload", "y")]) ==
  "<script src=\"/site.js\" data-lastfm-key=\"k\" defer></script>\n"
#guard Html.render (.script "https://giscus.app/client.js" [("data-a", "\"x"), ("onload", "y")]) ==
  "<script src=\"https://giscus.app/client.js\" data-a=\"&quot;x\" crossorigin=\"anonymous\" async></script>\n"
#guard Html.render (.elem "p" [("onclick", "x"), ("style", "y"), ("id", "z")] []) ==
  "<p id=\"z\"></p>\n"
#guard Html.sanitizeUrl " java\tscript:x" == "#"

/-! ## Posts -/
#guard (Date.parse "2024-02-29").toOption == some ⟨2024, 2, 29⟩
#guard (Date.parse "2023-02-29").toOption.isNone
#guard (Date.parse "2023-13-01").toOption.isNone
#guard (Date.parse "23-1-1").toOption.isNone
#guard (Date.parse "2026-11-14").toOption.map Date.iso == some "2026-11-14"

def samplePost := "---\ntitle: \"Hi: there\"\ndate: 2026-11-14\n---\n# Body"
#guard (Post.parse "hello" samplePost).toOption.map (·.title) == some "Hi: there"
#guard (Post.parse "hello" samplePost).toOption.map (·.draft) == some false
#guard (Post.parse "Bad Slug" samplePost).toOption.isNone
#guard (Post.parse "x" "no front matter").toOption.isNone
#guard (Post.parse "x" "---\ntitle: t\n---\n").toOption.isNone  -- missing date
#guard (Post.parse "x" "---\ntitle: t\ndate: 2026-01-01\ntitel: typo\n---\n").toOption.isNone

#guard Date.long ⟨2026, 8, 23⟩ == "August 23rd, 2026"
#guard [1, 2, 3, 4, 11, 12, 13, 21, 22, 31].map (fun d => Date.long ⟨2026, 1, d⟩) ==
  [ "January 1st, 2026", "January 2nd, 2026", "January 3rd, 2026", "January 4th, 2026"
  , "January 11th, 2026", "January 12th, 2026", "January 13th, 2026"
  , "January 21st, 2026", "January 22nd, 2026", "January 31st, 2026" ]

/-! ## Layout -/
def samplePostValue : Post :=
  { slug := "x", title := "X", date := ⟨2026, 1, 1⟩, summary := none, draft := false, body := [] }
def sampleArticle : Post := { samplePostValue with slug := "y", title := "Y", kind := "articles", date := ⟨2025, 11, 3⟩ }
def sampleCtx : Pages.Ctx :=
  { blog := { Pages.blog with entries := [samplePostValue] },
    articles := { Pages.articles with entries := [sampleArticle] } }
def blogPage := Pages.collectionPage sampleCtx sampleCtx.blog
def homePage := Pages.home sampleCtx
def postPage := Pages.post sampleCtx samplePostValue
def notFound : String := Pages.notFoundPage sampleCtx
def allPages := [homePage, blogPage, postPage, notFound]
#guard allPages.all fun pg => (pg.splitOn "<link rel=\"stylesheet\" href=\"/style.css\">").length == 2
#guard allPages.all fun pg => ["GeistMono-Thin", "GeistPixel-Square"].all fun f =>
  (pg.splitOn s!"<link rel=\"preload\" href=\"/fonts/{f}.woff2\" as=\"font\" type=\"font/woff2\" crossorigin=\"\">").length == 2
#guard allPages.all fun pg => (pg.splitOn "<meta name=\"description\" content=\"").length == 2
#guard ((Pages.post sampleCtx { samplePostValue with summary := some "s" }).splitOn
  "<meta name=\"description\" content=\"s\">").length == 2
-- no RSS anywhere, and nothing left of the old mascot
#guard allPages.all fun pg => (pg.splitOn "feed.xml").length == 1 && (pg.splitOn "domo").length == 1

/-! ## The menu -/
def menuOf (pg : String) : String :=
  (((pg.splitOn "<nav class=\"menu\" aria-label=\"Site\">").getD 1 "").splitOn "</nav>").headD ""
-- the site's name, linking home, then every entry by year, newest first
#guard allPages.all fun pg => ((menuOf pg).splitOn "<a href=\"/\" class=\"logo\" aria-label=\"lindg.re\"").length == 2
-- the name, a span per letter, hidden from screen readers (they get the label)
def logoSpans : String := String.join ("lindg.re".toList.map fun c =>
  s!"<span class=\"ch\" aria-hidden=\"true\">{c}</span>")
#guard allPages.all fun pg => ((menuOf pg).splitOn (logoSpans ++ "</a>")).length == 2
#guard ((menuOf blogPage).splitOn ("<div class=\"timeline-menu\"><div class=\"menu-year\">2026</div>\n" ++
  "<a href=\"/blog/x/\" class=\"item\"><span class=\"item-month\">01</span><span class=\"item-title\">X</span><span class=\"item-no\">L001</span></a>" ++
  "<div class=\"menu-year\">2025</div>\n" ++
  "<a href=\"/articles/y/\" class=\"item\"><span class=\"item-month\">11</span><span class=\"item-title\">Y</span><span class=\"item-no\">D001</span></a></div>")).length == 2
-- the entry you're on is selected; home marks the logo
#guard (postPage.splitOn "<a href=\"/blog/x/\" class=\"item selected\" aria-current=\"page\">").length == 2
#guard ((Pages.post sampleCtx sampleArticle).splitOn
  "<a href=\"/articles/y/\" class=\"item selected\" aria-current=\"page\">").length == 2
#guard (homePage.splitOn "<a href=\"/\" class=\"logo\" aria-label=\"lindg.re\" aria-current=\"page\">").length == 2
#guard [homePage, postPage].all fun pg => (pg.splitOn "aria-current").length == 2
#guard (blogPage.splitOn "aria-current").length == 1
-- years group the entries in them, even several to a year
def threeCtx : Pages.Ctx :=
  { blog := { Pages.blog with entries := [samplePostValue, { samplePostValue with slug := "z", date := ⟨2026, 3, 1⟩ }] },
    articles := { Pages.articles with entries := [sampleArticle] } }
#guard ((menuOf (Pages.home threeCtx)).splitOn "menu-year").length == 3
#guard (threeCtx.timeline.map (·.slug)) == ["z", "x", "y"]
#guard ((menuOf (Pages.home {})).splitOn "menu-year").length == 1
-- no links elsewhere
#guard allPages.all fun pg => (pg.splitOn "<footer").length == 1 && (pg.splitOn "linkedin").length == 1
#guard allPages.all fun pg => (pg.splitOn "guestbook").length == 1

/-! ## Collections and posts -/
#guard (blogPage.splitOn "<p class=\"label\">blog:</p>").length == 2
#guard (blogPage.splitOn ("<ul class=\"lines\"><li><span class=\"catno\">LOG–001</span> <time datetime=\"2026-01-01\" class=\"gray\">01.01.26</time> " ++
  "<a href=\"/blog/x/\">X</a></li>")).length == 2
#guard ((Pages.collectionPage {} Pages.blog).splitOn "<p class=\"gray\">no posts yet.</p>").length == 2
-- a post's title in bold, with its date as a code
#guard (postPage.splitOn ("<h1 class=\"post-title\"><span class=\"bold\">X</span> " ++
  "<time datetime=\"2026-01-01\" class=\"gray\" title=\"January 1st, 2026\">/0126</time>" ++
  "<span class=\"gray\"> · </span><span class=\"catno\">LOG–001</span></h1>")).length == 2
-- an article is formal: its title alone, then its number, full date and
-- reading time, and its summary as an abstract
def articlePage := Pages.post sampleCtx { sampleArticle with summary := some "In short." }
#guard (articlePage.splitOn "<article class=\"formal\"><h1 class=\"post-title\"><span class=\"bold\">Y</span></h1>").length == 2
#guard (articlePage.splitOn ("<p class=\"gray post-meta\"><span class=\"catno\">DOC–001</span> · " ++
  "<time datetime=\"2025-11-03\">November 3rd, 2025</time> · 1 min read</p>")).length == 2
#guard (articlePage.splitOn "<div class=\"abstract\"><p class=\"label\">abstract:</p>\n<p>In short.</p>").length == 2
#guard (postPage.splitOn "<article class=\"informal\">").length == 2
-- catalogue numbers: every entry, oldest first, from 1
-- each collection its own series
#guard sampleCtx.catalogueNo sampleArticle == 1 && sampleCtx.catalogueNo samplePostValue == 1
#guard ((Pages.home threeCtx).splitOn "<span class=\"item-no\">L002</span>").length == 2
#guard Pages.pad3 7 == "007" && Pages.pad3 42 == "042" && Pages.pad3 1234 == "1234"
#guard ((Pages.post sampleCtx { samplePostValue with summary := some "s" }).splitOn
  "<p class=\"gray summary\">s</p>").length == 2
-- posts have giscus comments
#guard (postPage.splitOn "<script src=\"https://giscus.app/client.js\" data-repo=\"kekatomb/kekatomb.github.io\"").length == 2
#guard (postPage.splitOn "data-theme=\"https://lindg.re/giscus.css\"").length == 2
#guard (postPage.splitOn "<p class=\"label\">comments:</p>").length == 2
-- while giscus loads, a skeleton (only with JavaScript; screen readers get
-- words instead); without, a status says why there's nothing
#guard (postPage.splitOn ("<div class=\"giscus-wait script-only\"><div class=\"skeleton script-only\">" ++
  "<span class=\"sr-only\">loading the comments…</span><div aria-hidden=\"true\"><span class=\"shimmer\">")).length == 2
#guard (postPage.splitOn ("<noscript><div class=\"status status-noscript\"><img src=\"/img/status-noscript.svg\" alt=\"\" " ++
  "width=\"24\" height=\"24\"><p>turn on javascript to read and write comments.</p>")).length == 2
-- every page has the site's own script, last in the body; only posts
-- have another (the comments)
def siteScript := "<script src=\"/site.js\" defer></script>\n</body>"
#guard allPages.all fun pg => (pg.splitOn siteScript).length == 2
#guard [homePage, blogPage].all fun pg => (pg.splitOn "<script").length == 2
#guard (postPage.splitOn "<script").length == 3
-- the home page's also has the Last.fm key, when there is one
#guard ((Pages.home sampleCtx { lastfmKey := some "k" }).splitOn
  "<script src=\"/site.js\" data-lastfm-key=\"k\" defer></script>").length == 2

/-! ## Buttons -/
#guard Html.render (Pages.button "open" "/x") == "<a href=\"/x\" class=\"button\">open</a>"
#guard Html.render (Pages.button "order" "/x" (some "olive")) == "<a href=\"/x\" class=\"button olive\">order</a>"
def toggleHtml : String :=
  String.join ((Pages.toggles "t" [("care", [Html.txt "wash"]), ("content", [])] [Pages.button "open" "/x"]).map Html.render)
-- the row: leading buttons, then a toggle per panel, each naming its panel
#guard (toggleHtml.splitOn ("<div class=\"button-row\"><a href=\"/x\" class=\"button\">open</a>" ++
  "<button type=\"button\" class=\"toggle script-only\" aria-expanded=\"false\" aria-controls=\"t-1\">care</button>" ++
  "<button type=\"button\" class=\"toggle script-only\" aria-expanded=\"false\" aria-controls=\"t-2\">content</button></div>")).length == 2
-- the panels: shown in the page (site.js hides them), each under its label
#guard (toggleHtml.splitOn ("<section class=\"toggle-panel\" id=\"t-1\" aria-label=\"care\">" ++
  "<p class=\"label toggle-label\">care:</p>\nwash</section>")).length == 2
-- a button's attributes still go through the allowlist
#guard Html.render (.elem "button" [("onclick", "x"), ("type", "button")] [Html.txt "b"]) == "<button type=\"button\">b</button>"

/-! ## Pixel art -/
#guard Pixel.runs '#' "..##.###.".toList == [(2, 2), (5, 3)]
#guard Pixel.runs 'r' "r.rr".toList == [(0, 1), (2, 2)]
#guard Pixel.runs '#' "...".toList == []
-- every icon is 12×12
#guard Pixel.statusIcons.all fun (_, rows) => rows.length == 12 && rows.all (·.length == 12)
#guard (Pixel.svg Pixel.lockIcon).startsWith
  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 24 24\" width=\"24\" height=\"24\" shape-rendering=\"crispEdges\">"
-- the lock has no accent pixels; the broken one has some
#guard ((Pixel.svg Pixel.lockIcon).splitOn "class=\"a\"").length == 1
#guard ((Pixel.svg Pixel.brokenIcon).splitOn "<g class=\"a\" fill=\"#ff0000\"><rect").length == 2

/-! ## Art -/
def artSrc : String :=
  "---\ntitle: \"Melencolia I\"\nartist: Albrecht Dürer\nyear: 1514\n" ++
  "source: https://www.artic.edu/artworks/28260\nalt: \"A winged figure broods.\"\nwidth: 240\nheight: 309\n---\n"
def melencolia : Art := (Art.parse "durer-melencolia" artSrc).toOption.get!
#guard melencolia.title == "Melencolia I" && melencolia.year == some "1514" && melencolia.pool
#guard (melencolia.width, melencolia.height) == (240, 309)
#guard melencolia.credit == "Albrecht Dürer — Melencolia I, 1514"
-- strict: unknown keys, missing or bad fields, and plain-http sources fail
#guard (Art.parse "x" (artSrc.replace "year: 1514" "yaer: 1514")).toOption.isNone
#guard (Art.parse "x" (artSrc.replace "width: 240" "width: wide")).toOption.isNone
#guard (Art.parse "x" (artSrc.replace "width: 240" "width: 0")).toOption.isNone
-- portrait only
#guard (Art.parse "x" (artSrc.replace "width: 240" "width: 400")).toOption.isNone
#guard (Art.parse "x" (artSrc.replace "https://" "http://")).toOption.isNone
#guard (Art.parse "x" (artSrc.replace "alt: \"A winged figure broods.\"\n" "")).toOption.isNone
#guard (Art.parse "Bad Slug" artSrc).toOption.isNone
-- no year, no ", year" in the credit; out of the pool when it says so
def goya : Art :=
  (Art.parse "goya" ((artSrc.replace "year: 1514\n" "").replace "height: 309\n" "height: 309\npool: false\n")).toOption.get!
#guard goya.year.isNone && !goya.pool && goya.credit == "Albrecht Dürer — Melencolia I"
-- FNV-1a, against the published test vectors
#guard Art.fnv1a "" == 0x811c9dc5 && Art.fnv1a "a" == 0xe40c292c && Art.fnv1a "foobar" == 0xbf9cf968
-- picks come from the pool only, and the same key always gets the same one
def catalog : List Art := [melencolia, goya, { melencolia with slug := "b" }, { melencolia with slug := "c" }]
#guard (List.range 50).all fun i => ((Art.pick catalog s!"post-{i}").map (·.slug)) != some "goya"
#guard (Art.pick catalog "x").map (·.slug) == (Art.pick catalog "x").map (·.slug)
#guard Art.pick [goya] "x" |>.isNone
#guard ((List.range 20).map fun i => (Art.pick catalog s!"p{i}").map (·.slug)).eraseDups.length == 3
-- a post's `art:` line
#guard (Post.parse "x" "---\ntitle: t\ndate: 2026-01-01\nart: goya\n---\n").toOption.bind (·.art) == some "goya"
-- the plate: the dither (with the alt text) in a link to the museum's
-- page, and the credit; site.js adds the scan when it's pointed at
#guard Html.render (Pages.plate melencolia) ==
  "<figure class=\"plate\"><a class=\"plate-frame\" href=\"https://www.artic.edu/artworks/28260\">" ++
  "<img class=\"plate-dither\" src=\"/art/durer-melencolia-dither.png\" alt=\"A winged figure broods.\" width=\"240\" height=\"309\" fetchpriority=\"high\">" ++
  "</a><figcaption class=\"plate-credit\">Albrecht Dürer — Melencolia I, 1514</figcaption>\n</figure>\n"
-- on posts (picked, or named), first in the body; on home, beside the
-- intro; on 404, Goya
def artCtx : Pages.Ctx := { sampleCtx with art := catalog }
#guard ((Pages.post artCtx samplePostValue).splitOn ("<div class=\"post-body\"><figure class=\"plate\">")).length == 2
#guard ((Pages.post artCtx { samplePostValue with art := some "c" }).splitOn "src=\"/art/c-dither.png\"").length == 2
#guard ((Pages.post sampleCtx samplePostValue).splitOn "class=\"plate\"").length == 1
#guard ((Pages.home artCtx { plate := some melencolia }).splitOn
  "<p class=\"label\">about:</p>\n<figure class=\"plate\">").length == 2
#guard ((Pages.notFoundPage { sampleCtx with art := [{ goya with slug := Pages.notFoundArt }] }).splitOn
  "src=\"/art/goya-sleep-of-reason-dither.png\"").length == 2

/-! ## Contents -/
def contentsOf (pg : String) : String :=
  (((pg.splitOn "<nav class=\"contents\" aria-label=\"On this page\">").getD 1 "").splitOn "</nav>").headD ""
-- home: each block, numbered, linking to it
def homeAll : String := Pages.home sampleCtx {
  news := [{ date := ⟨2026, 11, 14⟩, body := Markdown.parse "Hi." }], lastfmKey := some "k" }
#guard ((contentsOf homeAll).splitOn ("<li><a href=\"#about\" class=\"item d0\"><span class=\"item-month\">01</span>" ++
  "<span class=\"item-title\">about</span></a></li>")).length == 2
#guard ((contentsOf homeAll).splitOn "href=\"#news\"").length == 2 && ((contentsOf homeAll).splitOn "href=\"#listening\"").length == 2
-- a post: its sections (deeper ones marked), its footnotes, then the comments
def tocPost : Post := { samplePostValue with body := Markdown.parse "## One\n\n### Two\n\nA note[^a].\n\n[^a]: Hi." }
#guard ((contentsOf (Pages.post sampleCtx tocPost)).splitOn "class=\"item d").length == 5
#guard ((contentsOf (Pages.post sampleCtx tocPost)).splitOn "<a href=\"#two\" class=\"item d1\">").length == 2
#guard ((contentsOf (Pages.post sampleCtx tocPost)).splitOn "<a href=\"#footnotes\" class=\"item d0\"><span class=\"item-month\">03</span>").length == 2
#guard ((contentsOf postPage).splitOn "href=\"#footnotes\"").length == 1
#guard ((contentsOf postPage).splitOn "<a href=\"#comments\" class=\"item d0\"><span class=\"item-month\">01</span>").length == 2
-- what it links to is there
#guard (postPage.splitOn "<section class=\"comments\" id=\"comments\"").length == 2
-- pages without sections have none
#guard [blogPage, notFound].all fun pg => (pg.splitOn "class=\"contents\"").length == 1

/-! ## 404 -/
-- the page for a missing address: absolute links only, since GitHub Pages
-- serves it at whatever address was asked for
#guard (notFound.splitOn "<span class=\"bold\">nothing here</span>").length == 2
#guard (notFound.splitOn "<div class=\"status status-failed\"><img src=\"/img/status-failed.svg\"").length == 2
#guard ((notFound.splitOn "href=\"").drop 1).all fun s => s.startsWith "/" || s.startsWith "#" || s.startsWith "http"
#guard ((notFound.splitOn "src=\"").drop 1).all fun s => s.startsWith "/" || s.startsWith "http"

/-! ## Headings' ids -/
#guard Markdown.slugify "Links, code & images" == "links-code-images"
#guard Markdown.slugify "  --Hello--World--  " == "hello-world"
#guard Markdown.slugify "!!!" == "section"
#guard Markdown.uniqueId "a" [] == "a"
#guard Markdown.uniqueId "a" ["a", "a-2"] == "a-3"
def tocDoc := Markdown.parse "# Title\n\n## One\n\n### One *a*\n\n## Two\n\n## One\n\n> ## Quoted\n"
#guard (Markdown.toHtmlWithToc tocDoc).2.map (fun e => (e.level, e.title, e.id)) ==
  [(2, "One", "one"), (3, "One a", "one-a"), (2, "Two", "two"), (2, "One", "one-2")]
#guard Markdown.searchText (Markdown.parse "# Hi\n\nSome *very*   plain^[a note] text.\n\n- one\n- two\n") ==
  "Hi Some very plain a note text. one two"

/-! ## Home -/
-- about, with the intro
#guard (homePage.splitOn ("<main class=\"content\"><section class=\"block b-about\" id=\"about\" aria-label=\"about\">" ++
  "<p class=\"label\">about:</p>\n<section class=\"intro\">")).length == 2
-- news and recently played
def homeFull : String :=
  Pages.home sampleCtx {
    news := [{ date := ⟨2026, 11, 14⟩, body := Markdown.parse "Hello *news*." }],
    lastfmKey := some "k" }
#guard (homeFull.splitOn "<section class=\"block b-news\" id=\"news\" aria-label=\"news\"><p class=\"label\">news:</p>").length == 2
#guard (homeFull.splitOn "<p>Hello <em>news</em>.</p>").length == 2
-- recently played: a skeleton the shape of the list for site.js to fill in
-- (five tracks, the first with a larger cover), and without JavaScript a
-- status says why it's empty
#guard (homeFull.splitOn "<ul class=\"lines tracks skeleton script-only\" aria-hidden=\"true\">").length == 2
#guard (homeFull.splitOn "<li class=\"track\">").length == 6
#guard (homeFull.splitOn "<span class=\"cover large\">").length == 2
#guard (homeFull.splitOn ("<span class=\"shimmer\">" ++ String.ofList (List.replicate 18 '░') ++ "</span>")).length == 2
#guard (homeFull.splitOn ("<noscript><div class=\"status status-noscript\"><img src=\"/img/status-noscript.svg\"")).length == 2
#guard (homeFull.splitOn "<p>turn on javascript to see what I&#39;ve been listening to.</p>").length == 2
#guard (homeFull.splitOn "<a href=\"https://www.last.fm/user/kekatomb\">last.fm</a>").length == 2
-- no news, and no Last.fm key: neither appears
#guard (homePage.splitOn "b-news").length == 1 && (homePage.splitOn "b-listening").length == 1

/-! ## .env files -/
#guard Env.parse "# comment\n\nLASTFM_API_KEY=abc123\n" == [("LASTFM_API_KEY", "abc123")]
#guard Env.parse "export A = \"x y\"\r\nB='z'\nnot a pair\n=nothing\n" == [("A", "x y"), ("B", "z")]
#guard Env.parse "URL=https://x?a=b" == [("URL", "https://x?a=b")]

/-! ## Home: GitHub -/
def restJson : String :=
  "[{\"name\":\"lean\",\"html_url\":\"https://github.com/kekatomb/lean\",\"owner\":{\"login\":\"kekatomb\"}," ++
  "\"fork\":false,\"archived\":false,\"pushed_at\":\"2026-09-06T14:29:13Z\",\"description\":\"d\",\"language\":\"Lean\",\"stargazers_count\":2}," ++
  "{\"name\":\"forked\",\"html_url\":\"u\",\"owner\":{\"login\":\"kekatomb\"},\"fork\":true,\"pushed_at\":\"2026-12-01T00:00:00Z\"}," ++
  "{\"name\":\"kekatomb.github.io\",\"html_url\":\"https://github.com/kekatomb/kekatomb.github.io\",\"owner\":{\"login\":\"kekatomb\"}," ++
  "\"fork\":false,\"archived\":false,\"pushed_at\":\"2026-10-31T06:22:10Z\",\"description\":null,\"language\":null}]"
def orgJson : String :=
  "[{\"name\":\"fpil\",\"html_url\":\"https://github.com/kekalutions/fpil\",\"owner\":{\"login\":\"kekalutions\"}," ++
  "\"fork\":false,\"archived\":false,\"pushed_at\":\"2026-10-31T08:06:59Z\"}," ++
  "{\"name\":\"old\",\"html_url\":\"u\",\"owner\":{\"login\":\"kekalutions\"},\"fork\":false,\"archived\":false,\"pushed_at\":\"2020-01-01T00:00:00Z\"}]"
-- forks are left out; the most recent three across both accounts, newest first
def recentRepos : List GitHub.Repo :=
  GitHub.byRecency [(GitHub.parseRestRepos restJson).toOption.getD [], (GitHub.parseRestRepos orgJson).toOption.getD []]
#guard recentRepos.map (·.name) == ["fpil", "kekatomb.github.io", "lean", "old"]
-- split into projects and solutions, newest first
#guard (GitHub.nowParts recentRepos).1.map GitHub.nowLabel == ["this site", "lean"]
#guard (GitHub.nowParts recentRepos).2.map (·.name) == ["fpil", "old"]
-- at most three of each
def manyRepos (owner : String) : List GitHub.Repo :=
  (List.range 5).map fun i => { owner, name := s!"r{i}", url := "u", pushedAt := s!"2026-0{9 - i}" }
#guard (GitHub.nowParts (manyRepos "kekatomb" ++ manyRepos "kekalutions")).1.length == 3
#guard (GitHub.nowParts (manyRepos "kekatomb" ++ manyRepos "kekalutions")).2.length == 3
-- the Oxford comma
#guard GitHub.joinAnd ["a"] ", " " and " ", and " == ["a"]
#guard GitHub.joinAnd ["a", "b"] ", " " and " ", and " == ["a", " and ", "b"]
#guard GitHub.joinAnd ["a", "b", "c"] ", " " and " ", and " == ["a", ", ", "b", ", and ", "c"]
#guard GitHub.joinAnd ["a", "b", "c", "d"] ", " " and " ", and " == ["a", ", ", "b", ", ", "c", ", and ", "d"]
def pinnedJson : String :=
  "{\"data\":{\"user\":{\"pinnedItems\":{\"nodes\":[{\"name\":\"lean\",\"owner\":{\"login\":\"kekatomb\"}," ++
  "\"description\":\"d\",\"url\":\"https://github.com/kekatomb/lean\",\"stargazerCount\":3,\"primaryLanguage\":{\"name\":\"Lean\"}}]}}}}"
#guard (GitHub.parsePinned pinnedJson).toOption.map (·.map (·.language)) == some [some "Lean"]
#guard (GitHub.parsePinned "{\"errors\":[{\"message\":\"Bad credentials\"}]}").toOption.isNone
def homeData : Pages.Home where
  intro := Markdown.parse "# Hi\n\nAbout me."
  recent := recentRepos
  pinned := Pages.Fetched.ofExcept (GitHub.parsePinned pinnedJson)
def homeGitHub : String := Pages.home sampleCtx homeData
#guard (homeGitHub.splitOn "<h1>Hi</h1>").length == 2
#guard (homeGitHub.splitOn ("<p class=\"now\">Lately I&#39;ve been working on " ++
  "<a href=\"https://github.com/kekatomb/kekatomb.github.io\">this site</a> and " ++
  "<a href=\"https://github.com/kekatomb/lean\">lean</a>, and writing up solutions to " ++
  "<a href=\"https://github.com/kekalutions/fpil\">fpil</a> and <a href=\"u\">old</a>.</p>")).length == 2
-- only one kind: the other half of the sentence is left out
def nowText (rs : List GitHub.Repo) : String := String.join ((Pages.nowLine rs).map Html.render)
#guard ((nowText ((manyRepos "kekalutions").take 1)).splitOn "Lately I&#39;ve been writing up solutions to ").length == 2
#guard ((nowText ((manyRepos "kekatomb").take 3)).splitOn ", and <a href=\"u\">r2</a>.</p>").length == 2
#guard (Pages.nowLine []).isEmpty
#guard (homeGitHub.splitOn ("<li><a href=\"https://github.com/kekatomb/lean\">lean</a> " ++
  "<span class=\"gray\">/Lean, 3 stars</span><br><span class=\"gray\">d</span></li>")).length == 2
#guard ((Pages.home sampleCtx { pinned := .ok [] }).splitOn "nothing pinned yet.").length == 2
-- when fetching them failed, projects and activity say so; without a token
-- they're left out
def homeFailed : String := Pages.home sampleCtx { pinned := .failed, contributions := .failed }
#guard (homeFailed.splitOn "<section class=\"block b-projects\"").length == 2
#guard (homeFailed.splitOn "<section class=\"block b-activity\"").length == 2
#guard (homeFailed.splitOn "<p>couldn&#39;t reach github").length == 3
#guard (homePage.splitOn "b-projects").length == 1 && (homePage.splitOn "status-failed").length == 1

/-! ## Home: activity -/
#guard Date.weekday ⟨2026, 11, 16⟩ == 1
#guard Date.weekday ⟨2000, 1, 1⟩ == 6
#guard Date.weekday ⟨2024, 2, 29⟩ == 4
def contribJson : String :=
  "{\"data\":{\"user\":{\"contributionsCollection\":{\"contributionCalendar\":{\"totalContributions\":4,\"weeks\":[" ++
  "{\"contributionDays\":[{\"date\":\"2026-11-12\",\"contributionCount\":0,\"contributionLevel\":\"NONE\"}," ++
  "{\"date\":\"2026-11-13\",\"contributionCount\":1,\"contributionLevel\":\"FIRST_QUARTILE\"}," ++
  "{\"date\":\"2026-11-14\",\"contributionCount\":3,\"contributionLevel\":\"FOURTH_QUARTILE\"}]}," ++
  "{\"contributionDays\":[{\"date\":\"2026-11-15\",\"contributionCount\":0,\"contributionLevel\":\"NONE\"}]}]}}}}}"
def contrib : Option GitHub.Calendar := (GitHub.parseContributions contribJson).toOption
#guard contrib.map (·.total) == some 4
#guard contrib.map (·.weeks.map (·.map (·.level))) == some [[0, 1, 4], [0]]
#guard (GitHub.parseContributions "{\"errors\":[{\"message\":\"Bad credentials\"}]}").toOption.isNone
def homeActivity : String :=
  Pages.home sampleCtx { contributions := Pages.Fetched.ofExcept (GitHub.parseContributions contribJson) }
-- the first week starts on a Thursday: four empty dots before it
#guard (homeActivity.splitOn ("<span class=\"week\">" ++ String.join (List.replicate 4 "<span class=\"dot pad\"></span>") ++
  "<span class=\"dot l0\" title=\"0 contributions on November 12th, 2026\"></span>" ++
  "<span class=\"dot l1\" title=\"1 contribution on November 13th, 2026\"></span>")).length == 2
#guard (homeActivity.splitOn "4 contributions in the last year.").length == 2
#guard (homePage.splitOn "b-activity").length == 1

end Site.Tests
