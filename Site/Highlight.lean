import Site.Html

/-!
# Syntax highlighting

Code blocks are coloured at build time, so readers run nothing for it. One
small lexer covers many languages, each described by its comments, string
quotes and keywords (`langs`). It finds:

* comments (`tok-c`),
* strings and characters (`tok-s`),
* numbers (`tok-n`),
* keywords (`tok-k`),
* names that start with a capital: types and constructors (`tok-t`),

and leaves the rest as it is. A fence naming a language it doesn't know is
shown plain. The colours are in `.codeblock` in style.css.
-/

namespace Site.Highlight
open Html

structure Lang where
  names : List String
  lineComment : List String := []
  blockComment : Option (String × String) := none
  quotes : List Char := ['"']
  keywords : List String := []
  /-- Characters that may continue a name, besides letters, digits and `_`. -/
  nameChars : List Char := []

def langs : List Lang := [
  { names := ["lean", "lean4"], lineComment := ["--"], blockComment := some ("/-", "-/"),
    nameChars := ['\'', '!', '?'],
    keywords := ["def", "theorem", "lemma", "example", "abbrev", "structure", "class", "instance",
      "inductive", "where", "with", "match", "fun", "let", "have", "show", "from", "by", "do", "if",
      "then", "else", "for", "in", "return", "namespace", "end", "open", "import", "variable",
      "section", "deriving", "partial", "private", "protected", "noncomputable", "mutual", "termination_by",
      "decreasing_by", "calc", "at", "intro", "intros", "exact", "apply", "rw", "simp", "omega", "induction",
      "cases", "rfl", "sorry", "true", "false", "unless", "mut", "try", "catch", "finally"] },
  { names := ["haskell", "hs"], lineComment := ["--"], blockComment := some ("{-", "-}"),
    nameChars := ['\''], quotes := ['"'],
    keywords := ["module", "where", "import", "qualified", "as", "hiding", "data", "type", "newtype",
      "class", "instance", "deriving", "let", "in", "case", "of", "if", "then", "else", "do", "forall"] },
  { names := ["python", "py"], lineComment := ["#"], quotes := ['"', '\''],
    keywords := ["def", "class", "return", "if", "elif", "else", "for", "while", "in", "not", "and", "or",
      "is", "import", "from", "as", "with", "try", "except", "finally", "raise", "lambda", "yield",
      "pass", "break", "continue", "global", "nonlocal", "async", "await", "None", "True", "False"] },
  { names := ["javascript", "js", "typescript", "ts", "jsx", "tsx"], lineComment := ["//"],
    blockComment := some ("/*", "*/"), quotes := ['"', '\'', '`'],
    keywords := ["const", "let", "var", "function", "return", "if", "else", "for", "while", "do", "of",
      "in", "new", "class", "extends", "import", "export", "from", "default", "async", "await", "try",
      "catch", "finally", "throw", "typeof", "instanceof", "this", "null", "undefined", "true", "false",
      "switch", "case", "break", "continue", "type", "interface", "enum", "as", "yield"] },
  { names := ["rust", "rs"], lineComment := ["//"], blockComment := some ("/*", "*/"),
    keywords := ["fn", "let", "mut", "pub", "struct", "enum", "impl", "trait", "for", "in", "if", "else",
      "match", "loop", "while", "return", "use", "mod", "crate", "self", "Self", "super", "where", "as",
      "const", "static", "unsafe", "async", "await", "move", "ref", "dyn", "true", "false", "type"] },
  { names := ["c", "cpp", "c++", "h", "hpp"], lineComment := ["//"], blockComment := some ("/*", "*/"),
    quotes := ['"', '\''],
    keywords := ["int", "char", "void", "float", "double", "long", "short", "unsigned", "signed", "const",
      "static", "struct", "union", "enum", "typedef", "if", "else", "for", "while", "do", "return",
      "switch", "case", "break", "continue", "sizeof", "include", "define", "class", "public", "private",
      "namespace", "template", "auto", "nullptr", "true", "false", "bool"] },
  { names := ["go"], lineComment := ["//"], blockComment := some ("/*", "*/"), quotes := ['"', '\'', '`'],
    keywords := ["func", "package", "import", "var", "const", "type", "struct", "interface", "map", "chan",
      "if", "else", "for", "range", "return", "go", "defer", "select", "switch", "case", "default",
      "break", "continue", "nil", "true", "false"] },
  { names := ["bash", "sh", "shell", "zsh"], lineComment := ["#"], quotes := ['"', '\''],
    keywords := ["if", "then", "else", "elif", "fi", "for", "in", "do", "done", "while", "case", "esac",
      "function", "return", "export", "local", "echo", "cd", "set"] },
  { names := ["json"], quotes := ['"'], keywords := ["true", "false", "null"] },
  { names := ["css"], blockComment := some ("/*", "*/"), quotes := ['"', '\''], nameChars := ['-'] },
  { names := ["toml", "yaml", "yml"], lineComment := ["#"], quotes := ['"', '\''],
    keywords := ["true", "false"] }
]

def find? (name : String) : Option Lang :=
  langs.find? (·.names.contains name.toLower)

/-- A token: its class (`none` for plain text) and its text. -/
abbrev Token := Option String × String

private def startsWith (cs : List Char) (s : String) : Bool := s.toList.isPrefixOf cs

/-- Split code into tokens. -/
partial def tokens (l : Lang) (cs : List Char) : List Token :=
  go cs [] []
where
  /-- `plain` gathers ordinary text, so it comes out as one token. -/
  go : List Char → List Char → List Token → List Token
    | [], plain, acc => flush plain acc |>.reverse
    | cs@(c :: rest), plain, acc =>
      -- comments: to the end of the line, or to the closing mark
      if l.lineComment.any (startsWith cs) then
        let (com, after) := cs.span (· != '\n')
        go after [] ((some "tok-c", String.ofList com) :: flush plain acc)
      else match l.blockComment with
      | some (o, e) =>
        if startsWith cs o then
          let (com, after) := untilClose (cs.drop o.length) e.toList (o.toList.reverse)
          go after [] ((some "tok-c", String.ofList com) :: flush plain acc)
        else step c rest cs plain acc
      | none => step c rest cs plain acc
  step (c : Char) (rest cs plain : List Char) (acc : List Token) : List Token :=
    if l.quotes.contains c then
      let (str, after) := quoted c rest [c]
      go after [] ((some "tok-s", String.ofList str) :: flush plain acc)
    else if c.isDigit && !(plain.head?.map isNameChar |>.getD false) then
      let (num, after) := cs.span fun d => d.isAlphanum || d == '.' || d == '_'
      go after [] ((some "tok-n", String.ofList num) :: flush plain acc)
    else if c.isAlpha || c == '_' then
      if plain.head?.map isNameChar |>.getD false then go rest (c :: plain) acc else
      let (word, after) := cs.span isNameChar
      let w := String.ofList word
      let cls := if l.keywords.contains w then some "tok-k"
        else if c.isUpper then some "tok-t" else none
      match cls with
      | some k => go after [] ((some k, w) :: flush plain acc)
      | none => go after (word.reverse ++ plain) acc
    else go rest (c :: plain) acc
  isNameChar (d : Char) : Bool := d.isAlphanum || d == '_' || l.nameChars.contains d
  flush (plain : List Char) (acc : List Token) : List Token :=
    if plain.isEmpty then acc else (none, String.ofList plain.reverse) :: acc
  /-- A string to its closing quote (not one after a backslash), or the end
  of the line. -/
  quoted (q : Char) : List Char → List Char → List Char × List Char
    | [], seen => (seen.reverse, [])
    | '\\' :: d :: rest, seen => quoted q rest (d :: '\\' :: seen)
    | d :: rest, seen =>
      if d == q then ((d :: seen).reverse, rest)
      else if d == '\n' then (seen.reverse, d :: rest)
      else quoted q rest (d :: seen)
  /-- A block comment to its closing mark, or the end. -/
  untilClose : List Char → List Char → List Char → List Char × List Char
    | [], _, seen => (seen.reverse, [])
    | cs@(d :: rest), e, seen =>
      if e.isPrefixOf cs then ((e.reverse ++ seen).reverse, cs.drop e.length)
      else untilClose rest e (d :: seen)

/-- Code as HTML: each token a span with its class, plain text as it is. A
language it doesn't know: all plain. -/
def toHtml (lang : Option String) (code : String) : List Html :=
  match lang.bind find? with
  | none => [txt code]
  | some l => (tokens l code.toList).map fun
    | (some cls, s) => el "span" [("class", cls)] [txt s]
    | (none, s) => txt s

end Site.Highlight
