import Site.Post

/-!
# Art

The site's plates: prints and drawings from the 15th to the 19th century
(Dürer, Blake, Goya, Piranesi, Doré, Redon…), all in the public domain. One
sits at the top of every post, one on the home page, and one on the page for
a missing address (see `Pages.plate`).

Each piece is a file in `content/art/<slug>.md` with front matter only:

```
---
title: "Melencolia I"
artist: Albrecht Dürer
year: 1514               (optional)
source: https://www.artic.edu/artworks/28260
alt: "A winged figure sits brooding among tools of geometry…"
width: 240               (the dither's size, which sets the plate's shape;
height: 309               portrait only, since plates sit beside the text)
pool: false              (optional; keeps it out of the random picks)
---
```

and two images in `static/art/`: `<slug>.jpg`, the scan, and
`<slug>-dither.png`, a 1-bit version shown at rest. `tools/add-art.sh` makes
both from a downloaded scan and prints `width` and `height`.
-/

namespace Site

structure Art where
  slug : String
  title : String
  artist : String
  year : Option String := none
  /-- The museum's page for it. -/
  source : String
  /-- What it shows, for screen readers. -/
  alt : String
  width : Nat
  height : Nat
  /-- Whether it can be picked at random (for posts without an `art:` line,
  and for the home page). -/
  pool : Bool := true
  deriving Repr, Inhabited

namespace Art

def keys : List String := ["title", "artist", "year", "source", "alt", "width", "height", "pool"]

def parse (slug : String) (src : String) : Except String Art := do
  unless validSlug slug do
    throw s!"file name '{slug}' must use only a-z, 0-9 and '-'"
  let (pairs, _) ← splitFrontMatter src keys
  let get? (k : String) := (pairs.find? (·.1 == k)).map (·.2)
  let need (k : String) : Except String String := match get? k with
    | some v => if v.isEmpty then throw s!"'{k}' is empty" else pure v
    | none => throw s!"missing '{k}' in front matter"
  let nat (k : String) : Except String Nat := do
    let v ← need k
    match v.toNat? with
    | some n => if n == 0 then throw s!"'{k}' must be more than 0" else pure n
    | none => throw s!"'{k}' must be a whole number, got '{v}'"
  let source ← need "source"
  unless source.startsWith "https://" do
    throw s!"'source' must be an https:// address, got '{source}'"
  let pool ← match get? "pool" with
    | none | some "true" => pure true
    | some "false" => pure false
    | some v => throw s!"'pool' must be true or false, got '{v}'"
  let width ← nat "width"
  let height ← nat "height"
  -- plates sit beside the text, like a newspaper's pictures: upright only
  unless height > width do
    throw s!"plates must be portrait (taller than wide), got {width}×{height}"
  pure { slug, title := ← need "title", artist := ← need "artist", year := get? "year",
         source, alt := ← need "alt", width, height, pool }

/-- The scan and the dither, by their address on the site. -/
def scanUrl (a : Art) : String := s!"/art/{a.slug}.jpg"
def ditherUrl (a : Art) : String := s!"/art/{a.slug}-dither.png"

/-- The credit: `artist — title, year`. -/
def credit (a : Art) : String :=
  s!"{a.artist} — {a.title}" ++ (a.year.map (", " ++ ·)).getD ""

/-- 32-bit FNV-1a of a string's UTF-8 bytes: a small, stable hash, so a
post keeps its piece from build to build. -/
def fnv1a (s : String) : UInt32 :=
  s.toUTF8.foldl (fun h b => (h ^^^ b.toUInt32) * 16777619) 2166136261

/-- A piece picked by `key` (a post's slug, or a date) from those in the
pool; none when the pool is empty. -/
def pick (catalog : List Art) (key : String) : Option Art :=
  let pool := catalog.filter (·.pool)
  if pool.isEmpty then none else pool[(fnv1a key).toNat % pool.length]?

/-- The piece called `slug`. -/
def find? (catalog : List Art) (slug : String) : Option Art :=
  catalog.find? (·.slug == slug)

end Art
end Site
