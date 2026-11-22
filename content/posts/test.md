---
title: Test post
date: 2026-11-16
summary: A throwaway post for checking the layout.
---

Some text with a [link](/), some `inline code`,[^code] and enough words to
see how a paragraph wraps inside the post's body column.^[A margin note.
It sits beside the line it was written on.] Here is some more text after
the note, so the paragraph keeps going for a while and the note has
something to sit beside.

## A section

A code block[^lean]:^[Notes can have *emphasis*, `code` and [links](/).]

```lean
def x : Nat := 1
```

### A subsection

- one
- two, with a note inside a list^[Notes inside lists still reach the column.]
- three, with a longer note^[Notes can run on for a few lines, and they
  stay in the margin beside the line they belong to.]

## Another section

> A quote, to see how it sits in the post.^[And one inside a quote.]

Two notes close together^[The first, and this one runs on for several lines, so the note after it has to wait below it.] stack.^[The second, below the first.] Hover either note to
darken it and its number.

[^code]: Inline code is set in the monospace font, a little smaller.
[^lean]: The language name in the bar comes from the code fence, here
  `lean`. Footnotes can run over several lines when the lines after the
  first are indented.
