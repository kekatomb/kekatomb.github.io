import Site

/-!
# Site builder

`lake exe site` reads `content/` and writes the finished site to `_site/`:

* `content/intro.md`, `content/news/<date>.md`, GitHub → `_site/index.html`
* `content/posts/<slug>.md` → `_site/blog/<slug>/index.html`
* `content/articles/<slug>.md` → `_site/articles/<slug>/index.html`
* (each collection)         → `_site/blog/index.html`, `_site/articles/index.html`
* (any missing address)     → `_site/404.html`
* `content/art/<slug>.md`    → the plates on posts, home and 404 (images in `static/art/`)
* `static/**`, `CNAME`      → copied as-is
-/

open Site System

def contentDir : FilePath := "content"
def staticDir : FilePath := "static"
def outDir : FilePath := "_site"

def writePage (path : FilePath) (html : String) : IO Unit := do
  if let some parent := path.parent then IO.FS.createDirAll parent
  IO.FS.writeFile path html

def copyFile (src dst : FilePath) : IO Unit := do
  if let some parent := dst.parent then IO.FS.createDirAll parent
  IO.FS.writeBinFile dst (← IO.FS.readBinFile src)

/-- Load a collection's entries from its folder, newest first. -/
def loadCollection (c : Pages.Collection) : IO Pages.Collection := do
  return { c with entries := ← loadPosts c }
where
  loadPosts (c : Pages.Collection) : IO (List Post) := do
  let dir := contentDir / c.dir
  unless ← dir.pathExists do return []
  let mut posts := #[]
  for entry in ← dir.readDir do
    if entry.path.extension != some "md" then continue
    let some slug := entry.path.fileStem | continue
    match Post.parse slug (← IO.FS.readFile entry.path) with
    | .ok p => if !p.draft then posts := posts.push { p with kind := c.key }
    | .error e => throw <| IO.userError s!"{entry.path}: {e}"
  -- newest first; ties broken by slug so the output is deterministic
  return posts.toList.mergeSort fun a b =>
    a.date.key > b.date.key || (a.date.key == b.date.key && a.slug ≤ b.slug)

/-- News items from `content/news/`, newest first. Each file is named by its
date (`2026-11-14.md`, or `2026-11-14-anything.md` for more than one a day)
and holds plain Markdown. -/
def loadNews : IO (List Pages.NewsItem) := do
  let dir := contentDir / "news"
  unless ← dir.pathExists do return []
  let mut items : Array (String × Pages.NewsItem) := #[]
  for entry in ← dir.readDir do
    if entry.path.extension != some "md" then continue
    let some stem := entry.path.fileStem | continue
    match Date.parse (String.ofList (stem.toList.take 10)) with
    | .ok date => items := items.push (stem, { date, body := Markdown.parse (← IO.FS.readFile entry.path) })
    | .error e => throw <| IO.userError s!"{entry.path}: file name must start with YYYY-MM-DD ({e})"
  return (items.toList.mergeSort fun a b => a.1 ≥ b.1).map (·.2)

/-- The plates, from `content/art/`, by slug. Each must have both its images
in `static/art/`, or the build stops. -/
def loadArt : IO (List Art) := do
  let dir := contentDir / "art"
  unless ← dir.pathExists do return []
  let mut pieces := #[]
  for entry in ← dir.readDir do
    if entry.path.extension != some "md" then continue
    let some slug := entry.path.fileStem | continue
    match Art.parse slug (← IO.FS.readFile entry.path) with
    | .ok a =>
      for file in [s!"{slug}.jpg", s!"{slug}-dither.png"] do
        unless ← (staticDir / "art" / file).pathExists do
          throw <| IO.userError s!"{entry.path}: missing static/art/{file} (make it with tools/add-art.sh)"
      pieces := pieces.push a
    | .error e => throw <| IO.userError s!"{entry.path}: {e}"
  return pieces.toList.mergeSort (·.slug ≤ ·.slug)

/-- Today's date (UTC), as `YYYY-MM-DD`: it picks the home page's plate, so
it changes daily (the site is rebuilt every day). -/
def today : IO String := do
  let out ← IO.Process.output { cmd := "date", args := #["-u", "+%F"] }
  return String.ofList (out.stdout.toList.filter (!·.isWhitespace))

/-- Run `curl` on `args`; its output, or `none` (with a warning naming `what`)
when it fails. -/
def curl (what : String) (args : Array String) : IO (Option String) := do
  let out ← IO.Process.output { cmd := "curl", args := #["-sf", "--max-time", "20"] ++ args }
  if out.exitCode == 0 then return some out.stdout
  IO.eprintln s!"warning: couldn't fetch {what} (curl exit {out.exitCode})"
  return none

/-- What the home page shows from GitHub. -/
structure GitHubData where
  /-- Most recently updated first (for the "now" line). -/
  recent : List GitHub.Repo := []
  /-- The pinned repositories (for Projects). -/
  pinned : Pages.Fetched (List GitHub.Repo) := .skipped
  /-- The contribution calendar (for Activity). -/
  contributions : Pages.Fetched GitHub.Calendar := .skipped

/-- A GraphQL query to GitHub, with the token, read with `parse`: skipped
without a token, failed (with a warning naming `what`) when the request or
the reading fails. -/
def graphql {α : Type} (token : Option String) (headers : Array String) (what query : String)
    (parse : String → Except String α) : IO (Pages.Fetched α) := do
  let some _ := token | return .skipped
  let some body ← curl what (headers ++ #["-X", "POST", "-d", query, GitHub.graphqlUrl])
    | return .failed
  match parse body with
  | .ok a => return .ok a
  | .error e =>
    IO.eprintln s!"warning: couldn't read {what} ({e}); the page will say so"
    return .failed

/-- What the home page shows from GitHub. Recent repos come from the public
REST API, which works without a token; if that fails the "now" line is left
out (and `site.js` tries again in the browser). Pins and the contribution
calendar need GraphQL, which needs `GITHUB_TOKEN`: without it they're
skipped; if fetching them fails, the page says so. -/
def fetchGitHub (envFile : List (String × String)) : IO GitHubData := do
  let token ← Env.lookup envFile "GITHUB_TOKEN"
  let auth := match token with
    | some t => #["-H", s!"Authorization: Bearer {t}"]
    | none => #[]
  let headers := #["-H", "Accept: application/vnd.github+json", "-H", "User-Agent: lindg.re-site-builder"] ++ auth
  let mut lists := []
  for url in GitHub.recentUrls do
    if let some body ← curl "recent GitHub repositories" (headers ++ #[url]) then
      match GitHub.parseRestRepos body with
      | .ok repos => lists := lists ++ [repos]
      | .error e => IO.eprintln s!"warning: couldn't read GitHub's repositories ({e}); leaving them out"
  let pinned ← graphql token headers "pinned GitHub repositories" GitHub.pinnedQuery GitHub.parsePinned
  let contributions ← graphql token headers "GitHub contributions" GitHub.contributionsQuery
    GitHub.parseContributions
  return { recent := GitHub.byRecency lists, pinned, contributions }

/-- Variables from the local `.env` file, if there is one. -/
def loadEnvFile : IO (List (String × String)) := do
  let path : FilePath := ".env"
  if ← path.pathExists then return Env.parse (← IO.FS.readFile path) else return []

def build : IO Unit := do
  let ctx : Pages.Ctx := {
    blog := ← loadCollection Pages.blog
    articles := ← loadCollection Pages.articles
    art := ← loadArt }
  -- every `art:` line must name a piece that exists
  for c in ctx.collections do
    for p in c.entries do
      if let some s := p.art then
        if (Art.find? ctx.art s).isNone then
          throw <| IO.userError s!"{c.dir}/{p.slug}.md: 'art: {s}' isn't in content/art/ (known: {", ".intercalate (ctx.art.map (·.slug))})"

  if ← outDir.pathExists then IO.FS.removeDirAll outDir
  IO.FS.createDirAll outDir

  let envFile ← loadEnvFile
  let introPath := contentDir / "intro.md"
  let intro ← if ← introPath.pathExists
    then pure (Markdown.parse (← IO.FS.readFile introPath)) else pure []
  let gh ← fetchGitHub envFile
  writePage (outDir / "index.html") <| Pages.home ctx {
    intro, recent := gh.recent, pinned := gh.pinned, contributions := gh.contributions
    news := ← loadNews
    plate := Art.pick ctx.art (← today)
    lastfmKey := (← Env.lookup envFile "LASTFM_API_KEY").filter (!·.isEmpty) }
  for c in ctx.collections do
    writePage (outDir / c.key / "index.html") (Pages.collectionPage ctx c)
    for p in c.entries do
      writePage (outDir / c.key / p.slug / "index.html") (Pages.post ctx p)
  writePage (outDir / "404.html") (Pages.notFoundPage ctx)
  for (kind, rows) in Pixel.statusIcons do
    writePage (outDir / "img" / s!"status-{kind}.svg") (Pixel.svg rows)

  if ← staticDir.pathExists then
    for src in ← staticDir.walkDir do
      if ← src.isDir then continue
      if (src.fileName.map (·.startsWith ".")).getD false then continue
      let rel := String.ofList (src.toString.toList.drop (staticDir.toString.length + 1))
      copyFile src (outDir / rel)
  if ← FilePath.pathExists "CNAME" then copyFile "CNAME" (outDir / "CNAME")

  IO.println s!"built {ctx.blog.entries.length} post(s) and {ctx.articles.entries.length} article(s) into {outDir}/"

def main : IO UInt32 := do
  try
    build
    return 0
  catch e =>
    IO.eprintln s!"error: {e}"
    return 1
