/-!
# Pixel art

Small pictures drawn as grids of characters, turned into SVG at build time:
`#` is ink (the site's grey), `r` is the accent (the site's red), anything else
is empty. Runs of the same colour in a row become one `<rect>`, drawn with
`crispEdges` so the pixels stay hard at any size.

The status icons (see `Pages.status`) are written to
`_site/img/status-<kind>.svg`: a padlock for "needs JavaScript", and a
cracked one, with a few red pixels that flicker twice, for "failed".
-/

namespace Site.Pixel

/-- Screen pixels per art pixel in a status icon. -/
def statusScale : Nat := 2

def ink : String := "#5e5e5e"
def accent : String := "#ff0000"

/-- Runs of `c` in a row, as `(start, length)`. -/
def runs (c : Char) (row : List Char) : List (Nat × Nat) :=
  go row 0 none []
where
  go : List Char → Nat → Option Nat → List (Nat × Nat) → List (Nat × Nat)
    | [], i, some s, acc => acc ++ [(s, i - s)]
    | [], _, none, acc => acc
    | x :: xs, i, cur, acc =>
      if x == c then go xs (i + 1) (cur.getD i |> some) acc
      else match cur with
        | some s => go xs (i + 1) none (acc ++ [(s, i - s)])
        | none => go xs (i + 1) none acc

/-- One `<rect>` per run of `c`, row by row, `px` screen pixels per art
pixel. -/
def rects (c : Char) (rows : List String) (px : Nat) : String :=
  String.join <| rows.zipIdx.map fun (r, y) =>
    String.join ((runs c r.toList).map fun (x, n) =>
      s!"<rect x=\"{x * px}\" y=\"{y * px}\" width=\"{n * px}\" height=\"{px}\"/>")

/-- A grid as an SVG, `px` screen pixels per art pixel. The accent pixels
flicker twice when it's shown (not when motion is reduced). -/
def svg (rows : List String) (px : Nat := statusScale) : String :=
  let w := (rows.head?.map String.length).getD 0 * px
  let h := rows.length * px
  let accentRects := rects 'r' rows px
  let accentGroup := if accentRects.isEmpty then "" else
    s!"<g class=\"a\" fill=\"{accent}\">{accentRects}</g>"
  s!"<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 {w} {h}\" width=\"{w}\" height=\"{h}\" shape-rendering=\"crispEdges\">" ++
  "<style>.a{animation:f .9s steps(1) .3s 2}@keyframes f{50%{opacity:0}}" ++
  "@media (prefers-reduced-motion:reduce){.a{animation:none}}</style>" ++
  s!"<g fill=\"{ink}\">{rects '#' rows px}</g>{accentGroup}</svg>\n"

/-- A closed padlock: the page needs JavaScript, which is off. -/
def lockIcon : List String :=
  [ "...######..."
  , "..##....##.."
  , "..#......#.."
  , "..#......#.."
  , "..#......#.."
  , ".##########."
  , ".##########."
  , ".####..####."
  , ".####..####."
  , ".#####.####."
  , ".##########."
  , ".##########." ]

/-- A cracked padlock, its shackle broken open, glitching: something
couldn't be loaded. -/
def brokenIcon : List String :=
  [ "...######..r"
  , "..##....##.."
  , "..#......#.."
  , "r.#.......r."
  , "..#........."
  , ".######.###."
  , ".#####.####."
  , ".####..####."
  , ".####..#.##."
  , ".#####.####r"
  , ".####.#####."
  , ".##########." ]

/-- The status icons, by the kind in their file name. -/
def statusIcons : List (String × List String) :=
  [("noscript", lockIcon), ("failed", brokenIcon)]

end Site.Pixel
