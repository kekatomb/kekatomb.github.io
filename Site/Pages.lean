import Site.Html
import Site.Post
import Site.Markdown.ToHtml
import Site.LastFm
import Site.GitHub
import Site.Pixel
import Site.Art

/-! # Page templates

Every page has the same two parts:

* **The menu** (`.menu`, fixed on the left): the site's name in Geist Pixel
  (linking home), a blank line, then every entry of every collection as a
  timeline, grouped by year, newest first, each as `MM title` in two
  columns. The page you're on is marked
  with a `>` (see `.item` in style.css).
* **The content** (`.content`, on the right): the page itself, in small
  lowercase monospace, with labels (`about:`) in grey.


Every page loads the site's own script, `static/site.js`, last: the live
parts of the home page (recently played and the "now" line) and the
comments' loading state.

Styling lives in `static/style.css`. -/

namespace Site.Pages
open Site Html

def siteName : String := "lindg.re"

/-- What the site is, for search engines and link previews; a post gives
its summary instead, when it has one. -/
def siteDescription : String := "lindgren's personal site: writing, projects and what I'm listening to."

def postUrl (p : Post) : String := s!"/{p.kind}/{p.slug}/"

/-- A collection of dated entries: the blog (personal thoughts) or the
articles (formal engineering and research pieces). `key` is its URL segment
and `dir` its folder under `content/`. -/
structure Collection where
  key : String
  title : String
  dir : String
  /-- Shown when the collection is empty. -/
  empty : String
  entries : List Post := []

def blog : Collection :=
  { key := "blog", title := "blog", dir := "posts", empty := "no posts yet." }
def articles : Collection :=
  { key := "articles", title := "articles", dir := "articles", empty := "no articles yet." }

/-- Site-wide data every page needs: the collections, with their entries. -/
structure Ctx where
  blog : Collection := Pages.blog
  articles : Collection := Pages.articles
  /-- The plates (see `Site/Art.lean`). -/
  art : List Art := []

def Ctx.collections (ctx : Ctx) : List Collection := [ctx.blog, ctx.articles]

/-- Every entry of every collection, newest first (ties by slug). -/
def Ctx.timeline (ctx : Ctx) : List Post :=
  (ctx.collections.flatMap (·.entries)).mergeSort fun a b =>
    a.date.key > b.date.key || (a.date.key == b.date.key && a.slug ≤ b.slug)

/-- An entry's catalogue number: its place in its collection, oldest first
(ties by slug), from 1. Each collection is its own series (see `series`).
Backdating an entry renumbers the ones after it. -/
def Ctx.catalogueNo (ctx : Ctx) (p : Post) : Nat :=
  let oldestFirst := ctx.timeline.reverse.filter (·.kind == p.kind)
  (oldestFirst.findIdx? fun q => q.slug == p.slug).map (· + 1) |>.getD 0

/-- A collection's catalogue series: the blog's posts are a log (informal),
the articles documents (formal). -/
def series (kind : String) : String := if kind == "articles" then "DOC" else "LOG"

/-- A catalogue number as shown: three digits, `001`. -/
def pad3 (n : Nat) : String :=
  if n < 10 then s!"00{n}" else if n < 100 then s!"0{n}" else toString n

/-- An entry's catalogue number in full: `LOG–001` or `DOC–001` (shown in
capitals). -/
def Ctx.catno (ctx : Ctx) (p : Post) : Html :=
  el "span" [("class", "catno")] [txt s!"{series p.kind}–{pad3 (ctx.catalogueNo p)}"]

/-- About how long an entry takes to read, at 200 words a minute: `4 min`. -/
def readingTime (p : Post) : String :=
  let words := ((Markdown.searchText p.body).splitOn " ").filter (!·.isEmpty) |>.length
  s!"{max 1 ((words + 100) / 200)} min read"

/-- Something the build fetches from elsewhere (GitHub): not asked for (no
key to ask with), fetched, or failed. A part of the page that's skipped is
left out; one that failed says so (see `status`). -/
inductive Fetched (α : Type) where
  | skipped
  | failed
  | ok (value : α)
  deriving Inhabited

/-- A parse result as fetched: an error is a failure. -/
def Fetched.ofExcept {ε α : Type} : Except ε α → Fetched α
  | .ok a => .ok a
  | .error _ => .failed

def pad2 (n : Nat) : String := if n < 10 then s!"0{n}" else toString n

def dateTag (d : Date) : Html :=
  el "time" [("datetime", d.iso)] [txt d.long]

/-- A date as a code after a title, e.g. `/1126` for November 2026. -/
def dateCode (d : Date) : Html :=
  el "time" [("datetime", d.iso), ("class", "gray"), ("title", d.long)]
    [txt s!"/{pad2 d.month}{pad2 (d.year % 100)}"]

/-- A grey label above a block, e.g. `about:`. -/
def label (s : String) : Html := el "p" [("class", "label")] [txt s!"{s}:"]

/-! ## Buttons

The site's two buttons (see "buttons" in style.css): a solid one that goes somewhere, and toggles that open a panel
under their row. Put them in a `buttonRow`. -/

/-- A solid button: a light grey pill with grey
text, black when pointed at, with a slow shine across it. `variant` adds a
colour (`olive`). -/
def button (label href : String) (variant : Option String := none) : Html :=
  el "a" [("href", href), ("class", "button" ++ (variant.map (" " ++ ·)).getD "")] [txt label]

/-- A row of buttons, 6px apart. -/
def buttonRow (buttons : List Html) : Html := el "div" [("class", "button-row")] buttons

/-- Toggles: after `leading` buttons in the row,
one toggle per panel, as `(label, body)`, and the panels under the row. A
toggle opens its panel and closes the row's others; it's black while open.
`key` makes the panels' ids (`<key>-<n>`). Without JavaScript there's
nothing to toggle with: the toggles are hidden and every panel shows, each
under its label. -/
def toggles (key : String) (panels : List (String × List Html)) (leading : List Html := []) : List Html :=
  let ids := panels.zipIdx.map fun ((l, b), i) => (s!"{key}-{i + 1}", l, b)
  [ buttonRow (leading ++ ids.map fun (id, l, _) =>
      el "button" [("type", "button"), ("class", "toggle script-only"), ("aria-expanded", "false"),
        ("aria-controls", id)] [txt l]),
    el "div" [("class", "toggle-panels")] (ids.map fun (id, l, b) =>
      el "section" [("class", "toggle-panel"), ("id", id), ("aria-label", l)]
        (el "p" [("class", "label toggle-label")] [txt s!"{l}:"] :: b)) ]

/-- The menu, for the page at `here`: the site's name, then every entry by
year, as `MM title`; the one at `here` is selected. On phones it's a bar
with the name and an "index" button, which opens the entries (and the
page's contents) as a panel. -/
def menu (ctx : Ctx) (here : String) : Html :=
  let item (p : Post) : Html :=
    let href := postUrl p
    let attrs := [("href", href)] ++
      (if href == here then [("class", "item selected"), ("aria-current", "page")]
       else [("class", "item")])
    el "a" attrs [el "span" [("class", "item-month")] [txt (pad2 p.date.month)],
      el "span" [("class", "item-title")] [txt p.title],
      -- the series' first letter and the number: L001, D001
      el "span" [("class", "item-no")] [txt s!"{(series p.kind).take 1}{pad3 (ctx.catalogueNo p)}"]]
  let years := ctx.timeline.foldr (init := ([] : List (Nat × List Post))) fun p acc =>
    match acc with
    | (y, ps) :: rest => if y == p.date.year then (y, p :: ps) :: rest else (p.date.year, [p]) :: acc
    | [] => [(p.date.year, [p])]
  el "nav" [("class", "menu"), ("aria-label", "Site")] [
    -- the name in Geist Pixel, a span per letter for the wave (see
    -- `.logo` in style.css and `startWordmark` in site.js); screen readers
    -- get it whole
    el "a" ([("href", "/"), ("class", "logo"), ("aria-label", siteName)] ++
      (if here == "/" then [("aria-current", "page")] else []))
      (siteName.toList.map fun c => el "span" [("class", "ch"), ("aria-hidden", "true")] [txt c.toString]),
    -- on phones the menu is a bar: the name, and this button, which opens
    -- the panel below (site.js; without it, the panel just shows)
    el "button" [("type", "button"), ("class", "menu-toggle script-only"), ("aria-controls", "menu-panel"),
      ("aria-expanded", "false")] [txt "index"],
    el "div" [("class", "menu-panel"), ("id", "menu-panel")] [
      el "div" [("class", "zero"), ("aria-hidden", "true")] [],
      el "div" [("class", "timeline-menu")] <| years.flatMap fun (y, ps) =>
        el "div" [("class", "menu-year")] [txt (toString y)] :: ps.map item
    ]
  ]

/-- A status, in place of something that can't be shown: a pixel-art icon
(see `Site/Pixel.lean`) beside a grey line. `kind` is `failed` (it didn't
load: a cracked padlock) or `noscript` (it needs JavaScript, which is off: a
closed one). `site.js` builds the same markup (its `status`) for what fails
in the browser. What's still on its way gets a `skeleton` instead. -/
def status (kind : String) (message : String) : Html :=
  let s := 12 * Pixel.statusScale
  el "div" [("class", s!"status status-{kind}")] [
    el "img" [("src", s!"/img/status-{kind}.svg"), ("alt", ""),
      ("width", toString s), ("height", toString s)],
    el "p" [] [txt message]
  ]

/-- A skeleton, for what's on its way: lines of `░`, `widths` characters
long, with a darker wave running through them (see `.shimmer` in
style.css). Hidden from screen readers; give it a `label` to say what's
loading instead, which only they get. Only shown with JavaScript, which is
what fills it in. -/
def skeleton (widths : List Nat) (label : Option String := none) (cls : String := "") : Html :=
  el "div" [("class", "skeleton script-only" ++ (if cls.isEmpty then "" else s!" {cls}"))] <|
    (label.toList.map fun l => el "span" [("class", "sr-only")] [txt l]) ++
    [el "div" [("aria-hidden", "true")] <| widths.map fun n =>
      el "span" [("class", "shimmer")] [txt (String.ofList (List.replicate n '░'))]]

/-- A status for when JavaScript is off, which only then shows (it's in a
`<noscript>`). Put it beside what needs JavaScript, and give that the class
`script-only` so the stylesheet hides it then. -/
def noscriptStatus (message : String) : Html :=
  el "noscript" [] [status "noscript" message]

/-- A plate: a piece of art (see `Site/Art.lean`), shown as a 1-bit dither
with its credit under it, set beside the text it opens, as a newspaper sets
a picture (see `.plate` in style.css). Pointing at it brings in the scan
over it: `site.js` fetches the scan (`Art.scanUrl`, the dither's
address without `-dither`, as a `.jpg`) only then, so nobody downloads it
just to look past it. The dither carries the alt text. It links to the museum's page for it. Its size
is set, so nothing moves as it loads. -/
def plate (a : Art) : Html :=
  el "figure" [("class", "plate")] [
    el "a" [("class", "plate-frame"), ("href", a.source)] [
      -- a page's one plate is its largest picture: fetched first
      el "img" [("class", "plate-dither"), ("src", a.ditherUrl), ("alt", a.alt),
        ("width", toString a.width), ("height", toString a.height), ("fetchpriority", "high")]
    ],
    el "figcaption" [("class", "plate-credit")] [txt a.credit]
  ]

/-- A post's plate: the one its `art:` line names, or one picked from the
pool by its slug, so it keeps it. (`Main.lean` checks `art:` lines name a
piece that exists.) -/
def Ctx.plateFor (ctx : Ctx) (p : Post) : Option Art :=
  match p.art with
  | some s => Art.find? ctx.art s
  | none => Art.pick ctx.art p.slug

/-- The piece for the page for a missing address. -/
def notFoundArt : String := "goya-sleep-of-reason"

/-- An entry in a page's contents: its label, the id it jumps to, and how
deep it is (0 for a section, 1 for one inside it). -/
abbrev ContentsEntry := String × String × Nat

/-- The page's contents: a column on the right, mirroring the menu, each
section numbered `01`, `02`… and linking to it. `site.js` marks the one
you're reading as you scroll. Only on wide screens; nothing when there's
nothing to list. -/
def contents (entries : List ContentsEntry) : List Html :=
  if entries.isEmpty then [] else [
    el "nav" [("class", "contents"), ("aria-label", "On this page")] [
      el "p" [("class", "label")] [txt "contents:"],
      el "ol" [] <| entries.zipIdx.map fun ((l, id, depth), i) =>
        el "li" [] [el "a" [("href", s!"#{id}"), ("class", s!"item d{depth}")] [
          el "span" [("class", "item-month")] [txt (pad2 (i + 1))],
          el "span" [("class", "item-title")] [txt l]]]
    ]
  ]

/-- The full HTML document for the page at path `here`: the menu, then
`body` as the content, then the site's script, with
`scriptData` as its settings. -/
def layout (ctx : Ctx) (here : String) (pageTitle : Option String)
    (body : List Html) (scriptData : List (String × String) := [])
    (description : String := siteDescription) (toc : List ContentsEntry := []) : String :=
  let t := match pageTitle with
    | some pt => s!"{pt} — {siteName}"
    | none => siteName
  document <| el "html" [("lang", "en")] [
    el "head" [] [
      el "meta" [("charset", "utf-8")],
      el "meta" [("name", "viewport"), ("content", "width=device-width, initial-scale=1")],
      el "title" [] [txt t],
      el "meta" [("name", "description"), ("content", description)],
      el "link" [("rel", "icon"), ("href", "/favicon.svg"), ("type", "image/svg+xml")],
      el "link" [("rel", "preload"), ("href", "/fonts/GeistMono-Thin.woff2"), ("as", "font"),
        ("type", "font/woff2"), ("crossorigin", "")],
      el "link" [("rel", "preload"), ("href", "/fonts/GeistPixel-Square.woff2"), ("as", "font"),
        ("type", "font/woff2"), ("crossorigin", "")],
      el "link" [("rel", "stylesheet"), ("href", "/style.css")]
    ],
    el "body" [] ([
      el "div" [("class", "container")] [
        menu ctx here,
        el "main" [("class", "content")] body
      ]] ++ contents toc ++ [
      .script "/site.js" scriptData
    ])
  ]

/-- Entries as lines: `LG–001 MM.DD.YY title`, with the summary under it
in grey. -/
def postList (ctx : Ctx) (empty : String) (posts : List Post) : Html :=
  if posts.isEmpty then el "p" [("class", "gray")] [txt empty]
  else el "ul" [("class", "lines")] <| posts.map fun p =>
    let summary := match p.summary with
      | some s => [el "br", el "span" [("class", "gray")] [txt s]]
      | none => []
    el "li" [] ([
      ctx.catno p, txt " ",
      el "time" [("datetime", p.date.iso), ("class", "gray")]
        [txt s!"{pad2 p.date.month}.{pad2 p.date.day}.{pad2 (p.date.year % 100)}"],
      txt " ", link (postUrl p) [txt p.title]] ++ summary)

/-! ## Home

The home page: `about:` and the intro, then the rest in
blocks, each under a grey label. -/

/-- A block: a grey label, then its body. `key` names it (class
`b-<key>`). -/
def block (key title : String) (body : List Html) : Html :=
  el "section" [("class", s!"block b-{key}"), ("id", key), ("aria-label", title)] (label title :: body)

/-- The "now" line: plain text naming the most recently updated projects and
solutions (at most three of each), e.g. "Lately I've been working on this
site, lean, and cryptography, and writing up solutions to …". Either part is
left out when it has nothing to name. -/
def nowLine (recent : List GitHub.Repo) : List Html :=
  let (projects, solutions) := GitHub.nowParts recent
  let names (rs : List GitHub.Repo) :=
    GitHub.joinAnd (rs.map fun r => link r.url [txt (GitHub.nowLabel r)]) (txt ", ") (txt " and ") (txt ", and ")
  let sentence := match projects.isEmpty, solutions.isEmpty with
    | true, true => []
    | false, true => [txt "Lately I've been working on "] ++ names projects
    | true, false => [txt "Lately I've been writing up solutions to "] ++ names solutions
    | false, false =>
      [txt "Lately I've been working on "] ++ names projects ++
      [txt ", and writing up solutions to "] ++ names solutions
  if sentence.isEmpty then [] else [el "p" [("class", "now")] (sentence ++ [txt "."])]

/-- What a block says when the build couldn't fetch its part from GitHub. -/
def githubFailed : Html :=
  status "failed" "couldn't reach github when this page was built. it'll try again next time."

/-- GitHub activity: the contribution calendar as dots, a column per week
and a dot per day, darker for more that day. -/
def activityBlock (cal : GitHub.Calendar) : Html :=
  let dots (w : List GitHub.Day) : List Html :=
    w.map fun d =>
      let s := if d.count == 1 then "" else "s"
      el "span" [("class", s!"dot l{d.level}"), ("title", s!"{d.count} contribution{s} on {d.date.long}")] []
  -- the first week can start mid-week: empty dots before it
  let pad := match cal.weeks.head?.bind (·.head?) with
    | some d => List.replicate d.date.weekday (el "span" [("class", "dot pad")] [])
    | none => []
  let weeks := cal.weeks.zipIdx.map fun (w, i) =>
    el "span" [("class", "week")] ((if i == 0 then pad else []) ++ dots w)
  let s := if cal.total == 1 then "" else "s"
  block "activity" "activity" [
    el "div" [("class", "dots"), ("aria-hidden", "true")] weeks,
    el "p" [("class", "gray")] [txt s!"{cal.total} contribution{s} in the last year."]
  ]

/-- One news item: its date and its Markdown body. -/
structure NewsItem where
  date : Date
  body : List Markdown.Block

/-- The news: newest first, each item's date beside its text. -/
def newsBlock (items : List NewsItem) : List Html :=
  if items.isEmpty then [] else [
    block "news" "news" [
      el "ul" [("class", "lines news")] <| items.map fun n =>
        el "li" [] [
          el "span" [("class", "gray")] [dateTag n.date],
          el "div" [] (Markdown.toHtml n.body)
        ]
    ]
  ]

/-- Pinned repositories, a line each: the name, its language (and stars, if
any) in grey, its description beneath. Nothing when there's no token to
fetch them with, a status when fetching them failed, and a note when
nothing is pinned. -/
def projectsBlock (pinned : Fetched (List GitHub.Repo)) : List Html :=
  match pinned with
  | .skipped => []
  | .failed => [block "projects" "projects" [githubFailed]]
  | .ok repos => [
    block "projects" "projects" [
      if repos.isEmpty then el "p" [("class", "gray")] [txt "nothing pinned yet."]
      else el "ul" [("class", "lines")] <| repos.map fun r =>
        let stars := if r.stars == 0 then [] else
          [s!"{r.stars} star" ++ (if r.stars == 1 then "" else "s")]
        let details := r.language.toList ++ stars
        el "li" [] <|
          [link r.url [txt r.name]] ++
          (if details.isEmpty then [] else
            [txt " ", el "span" [("class", "gray")] [txt s!"/{", ".intercalate details}"]]) ++
          (match r.description with
            | some d => [el "br", el "span" [("class", "gray")] [txt d]]
            | none => [])
    ]
  ]

/-- Recently played, with nothing at all when there's no API key (see
`Site/LastFm.lean`). The build writes a skeleton the shape of the real
list, which `site.js` replaces with the tracks once it has fetched them
(and the play count): each a cover (the first larger) beside its name,
artist and when. Without JavaScript there's nothing to fill it with, so it
says so instead. -/
def listeningBlock (lastfmKey : Option String) : List Html :=
  if lastfmKey.isNone then [] else
  let row (i : Nat) (name artist : Nat) : Html :=
    el "li" [("class", "track")] [
      el "span" [("class", if i == 0 then "cover large" else "cover")] [],
      el "span" [("class", "track-text")] [
        el "span" [("class", "shimmer")] [txt (String.ofList (List.replicate name '░'))], el "br",
        el "span" [("class", "shimmer")] [txt (String.ofList (List.replicate artist '░'))]]]
  [ block "listening" "listening" [
      el "ul" [("class", "lines tracks skeleton script-only"), ("aria-hidden", "true")] <|
        [(18, 11), (24, 9), (14, 12), (21, 8), (16, 10)].zipIdx.map fun ((n, a), i) => row i n a,
      noscriptStatus "turn on javascript to see what I've been listening to.",
      el "p" [("class", "gray plays")] [link LastFm.profileUrl [txt "last.fm"]]
    ] ]

/-- Everything the home page shows besides the menu. -/
structure Home where
  /-- The intro, from `content/intro.md`. -/
  intro : List Markdown.Block := []
  /-- The most recently updated repositories, for the "now" line. -/
  recent : List GitHub.Repo := []
  /-- Pinned repositories (skipped without a GitHub token). -/
  pinned : Fetched (List GitHub.Repo) := .skipped
  /-- The contribution calendar (skipped without a GitHub token). -/
  contributions : Fetched GitHub.Calendar := .skipped
  news : List NewsItem := []
  /-- The Last.fm API key, for `site.js` to fetch recently played in the
  browser. It's read-only, so it's fine in the page. -/
  lastfmKey : Option String := none
  /-- The plate beside the intro: a different one each build (`Main.lean`
  picks it by the day). -/
  plate : Option Art := none

/-- The home page: about (the intro and the "now" line), then news,
projects, recently played and activity, each under its label. -/
def home (ctx : Ctx) (h : Home := {}) : String :=
  -- the day's plate beside the intro
  let about := block "about" "about" (h.plate.toList.map plate ++ [
    el "section" [("class", "intro")] (Markdown.toHtml h.intro ++ nowLine h.recent)])
  let activity := match h.contributions with
    | .skipped => []
    | .failed => [block "activity" "activity" [githubFailed]]
    | .ok cal => [activityBlock cal]
  let blocks := [about] ++ newsBlock h.news ++ projectsBlock h.pinned ++ listeningBlock h.lastfmKey ++ activity
  -- the contents: each block, by its key (its id)
  let toc : List ContentsEntry := blocks.filterMap fun
    | .elem _ attrs _ => (attrs.find? (·.1 == "id")).map fun (_, id) => (id, id, 0)
    | _ => none
  layout ctx "/" none blocks
    (scriptData := h.lastfmKey.toList.map fun k => ("data-lastfm-key", k)) (toc := toc)

/-- A standalone page at `here` whose body is Markdown. -/
def page (ctx : Ctx) (here title : String) (body : List Markdown.Block) : String :=
  layout ctx here (some title) [el "article" [] (Markdown.toHtml body)]

/-- A collection's index page: every entry with its date and summary. -/
def collectionPage (ctx : Ctx) (c : Collection) : String :=
  layout ctx s!"/{c.key}/" (some c.title) [label c.title, postList ctx c.empty c.entries]

/-- Comments on posts, by giscus (https://giscus.app): each post's comments
are a GitHub Discussion in this site's repository, found by the post's path,
in the Announcements category (where only giscus and the owner can start
one). Giscus's script is one of the two the site allows (see
`Html.allowedScripts`); it draws the comments in its own frame, styled by
`static/giscus.css`, which giscus fetches from the live site at `themeUrl`:
from another origin, so the server must allow that (GitHub Pages does), and
from a public address, since browsers won't let giscus.app fetch from your
own machine, so a local preview shows the deployed theme. -/
structure Giscus where
  repo : String := "kekatomb/kekatomb.github.io"
  repoId : String := "R_kgDOVd1fnA"
  category : String := "Announcements"
  categoryId : String := "DIC_kwDOVd1fnM4DKEFl"
  themeUrl : String := s!"https://{siteName}/giscus.css"

/-- The comments: a label, then the giscus frame. -/
def comments (g : Giscus := {}) : Html :=
  el "section" [("class", "comments"), ("id", "comments"), ("aria-label", "Comments")] [
    label "comments",
    el "div" [("class", "giscus")] [
      -- until giscus's frame has loaded (site.js takes it away, or says it failed)
      el "div" [("class", "giscus-wait script-only")] [skeleton [42, 30, 36] (some "loading the comments…")],
      noscriptStatus "turn on javascript to read and write comments.",
      .script "https://giscus.app/client.js" [
        ("data-repo", g.repo), ("data-repo-id", g.repoId),
        ("data-category", g.category), ("data-category-id", g.categoryId),
        ("data-mapping", "pathname"), ("data-strict", "1"),
        ("data-reactions-enabled", "0"), ("data-emit-metadata", "0"),
        ("data-input-position", "bottom"), ("data-theme", g.themeUrl),
        ("data-lang", "en"), ("data-loading", "lazy")
      ]
    ]
  ]

/-- A post: a blog post (informal: its title in bold with its date code in
grey, `/1126`, and its summary) or an article (formal: its title, then its
catalogue number, full date and reading time, and its summary as an
abstract); then the body (with its margin notes and footnotes), then the
comments. -/
def post (ctx : Ctx) (p : Post) : String :=
  let (html, sections) := Markdown.toHtmlWithToc p.body
  -- the contents: its sections (those under a section, one deeper), then
  -- its footnotes, if any, and the comments
  let hasFootnotes := html.any fun
    | .elem "section" attrs _ => attrs.contains ("id", "footnotes")
    | _ => false
  let toc : List ContentsEntry :=
    sections.map (fun e => (e.title, e.id, if e.level ≤ 2 then 0 else 1)) ++
    (if hasFootnotes then [("footnotes", "footnotes", 0)] else []) ++ [("comments", "comments", 0)]
  -- a blog post is informal: lowercase, its date as a code, its summary
  -- under it; an article is formal: as written, its number, full date and
  -- reading time on a line of their own, its summary as an abstract, its
  -- sections numbered (see `.formal` in style.css)
  let formal := p.kind == "articles"
  let header : List Html :=
    if formal then
      [el "h1" [("class", "post-title")] [el "span" [("class", "bold")] [txt p.title]],
       el "p" [("class", "gray post-meta")] [ctx.catno p, txt " · ", dateTag p.date, txt s!" · {readingTime p}"]] ++
      (match p.summary with
        | some s => [el "div" [("class", "abstract")] [label "abstract", el "p" [] [txt s]]]
        | none => [])
    else
      [el "h1" [("class", "post-title")] [el "span" [("class", "bold")] [txt p.title], txt " ", dateCode p.date,
        el "span" [("class", "gray")] [txt " · "], ctx.catno p]] ++
      (match p.summary with
        | some s => [el "p" [("class", "gray summary")] [txt s]]
        | none => [])
  layout ctx (postUrl p) (some p.title) [
    el "article" [("class", if formal then "formal" else "informal")] (header ++ [
      -- the plate first in the body, so the text runs beside it
      el "div" [("class", "post-body")] ((ctx.plateFor p).toList.map plate ++ html),
      comments
    ])
  ] (description := p.summary.getD siteDescription) (toc := toc)

/-- The page for an address with nothing at it (`404.html`, which GitHub
Pages serves for any missing page, at that address: so every link on it is
absolute, as everywhere on the site). -/
def notFoundPage (ctx : Ctx) : String :=
  layout ctx "/404.html" (some "not found") [
    el "article" [] ([
      el "h1" [] [el "span" [("class", "bold")] [txt "nothing here"], txt " ",
        el "span" [("class", "gray")] [txt "/404"]]
    ] ++ ((Art.find? ctx.art notFoundArt).toList.map plate) ++ [
      status "failed" "there's no page at this address. it may have moved, or the link may be wrong.",
      el "p" [] [link "/" [txt "go home"], txt ", or pick something on the left."]
    ])
  ]

end Site.Pages
