// The site's own JavaScript, kept small. Every page loads it, last. Without
// it every page still works, and what needs JavaScript says so (a status the
// build writes in a <noscript>).
//
// - Recently played on the home page, from Last.fm (with the read-only key
//   the build passes in `data-lastfm-key`), filling in the skeleton the
//   build writes. Each cover is shown pixelated and grey, and sharpens into
//   colour when you point at it. Checked every 10 seconds while the page is
//   in view; a failed check leaves it as it was.
// - The "Lately I've been working on…" line, from GitHub's public API. The
//   build writes a copy, which this refreshes; it mirrors `nowLine` in
//   Site/Pages.lean and Site/GitHub.lean, so both look alike.
// - On phones: the menu's "index" panel, and margin notes opened by a tap.
// - Code blocks: a copy button on each.
// - Contents: the section you're reading, marked in the column on the right.
// - Plates: the scan behind each print's dither, fetched when it's pointed
//   at.
// - The name in the menu: a wave through its pixel styles on load and on
//   hover.
// - Toggle buttons: each opens its panel, one per row at a time.
// - Comments, by giscus: a skeleton until its frame has loaded, and a failed
//   status if it doesn't.

(() => {
  "use strict";

  const script = document.currentScript;
  // for the stylesheet: what only works with JavaScript (the phone menu,
  // tap-to-open margin notes)
  document.documentElement.classList.add("js");

  /** An element with attributes and children (strings become text). */
  const el = (tag, attrs = {}, ...children) => {
    const e = document.createElement(tag);
    for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
    e.append(...children);
    return e;
  };

  /** A status: a pixel-art icon beside a grey line, in place of something
   * that can't be shown. The same markup as `status` in Site/Pages.lean;
   * `kind` is "failed" here (the build writes "noscript"). */
  const status = (kind, message) => el("div", { class: `status status-${kind}` },
    el("img", { src: `/img/status-${kind}.svg`, alt: "", width: "24", height: "24" }),
    el("p", {}, message));

  /** A link address from elsewhere (an API), if it's a web address; none
   * otherwise, so another site's data can never make a `javascript:` link. */
  const webUrl = (url) => {
    try {
      const u = new URL(url);
      return u.protocol === "https:" || u.protocol === "http:" ? u.href : null;
    } catch { return null; }
  };

  /** A link to a web address from elsewhere, or just its text without one. */
  const outLink = (url, attrs, ...children) => {
    const href = webUrl(url);
    return href ? el("a", { ...attrs, href }, ...children) : el("span", attrs, ...children);
  };

  const getJson = async (url) => {
    const res = await fetch(url, { headers: { Accept: "application/json" } });
    if (!res.ok) throw new Error(`${url}: ${res.status}`);
    return res.json();
  };

  // ------------------------------------------------- Last.fm: recently played

  const LASTFM_USER = "kekatomb";
  const TRACKS = 5;
  // how often to check for new tracks, while the page is in view
  const POLL_MS = 10_000;
  // the play count, every this many checks (and whenever a track arrives)
  const COUNT_EVERY = 6;

  const playing = (t) => t["@attr"]?.nowplaying === "true";
  const artistOf = (t) => t.artist?.["#text"] ?? "";

  /** When a track was played, relative to now, short: "now", "4m", "2h", "3d". */
  const ago = (now, t) => {
    if (playing(t)) return "now";
    const at = Number(t.date?.uts);
    if (!at) return "";
    const d = now - at;
    if (d < 60) return "just now";
    if (d < 3600) return `${Math.floor(d / 60)}m ago`;
    if (d < 86400) return `${Math.floor(d / 3600)}h ago`;
    return `${Math.floor(d / 86400)}d ago`;
  };

  // Last.fm sends this grey star instead of a cover when a track has none.
  const PLACEHOLDER = "2a96cbd8b46e442fc41c2b86b821562f";
  // a cover's pixels across, when pixelated
  const PIXELS = 10;

  /** A track's cover URL, the largest Last.fm has; none for its placeholder. */
  const coverUrl = (t) => {
    for (const size of ["extralarge", "large", "medium", "small"]) {
      const url = webUrl((t.image || []).find((i) => i.size === size)?.["#text"] || "");
      if (url && !url.includes(PLACEHOLDER)) return url;
    }
    return null;
  };

  /** A cover, pixelated: the image drawn into a tiny canvas (`PIXELS`
   * square) and scaled up with hard edges, grey, with the image itself over
   * it, hidden until you point at the row (see `.cover` in style.css). A
   * canvas from another site's image can't be read back, but it shows fine,
   * so no CORS is needed. Without a cover, an empty square of ░. */
  const pixelCover = (t, large) => {
    const box = el("span", { class: large ? "cover large" : "cover" });
    const src = coverUrl(t);
    if (!src) { box.append(el("span", { class: "cover-none", "aria-hidden": "true" })); return box; }
    const canvas = el("canvas", { width: String(PIXELS), height: String(PIXELS), "aria-hidden": "true" });
    const img = el("img", { src, alt: "", loading: "lazy", decoding: "async" });
    img.addEventListener("load", () => {
      canvas.getContext("2d").drawImage(img, 0, 0, PIXELS, PIXELS);
      box.classList.add("loaded");
    }, { once: true });
    img.addEventListener("error", () => box.replaceChildren(el("span", { class: "cover-none", "aria-hidden": "true" })), { once: true });
    box.append(canvas, img);
    return box;
  };

  const startListening = () => {
    const key = script?.dataset.lastfmKey;
    const list = document.querySelector(".b-listening .tracks");
    const plays = document.querySelector(".b-listening .plays");
    if (!key || !list) return;

    const lastfm = (method, params = "") => getJson(
      `https://ws.audioscrobbler.com/2.0/?method=${method}&user=${LASTFM_USER}` +
      `&api_key=${encodeURIComponent(key)}&format=json${params}`);

    /** A track: its cover beside its name (linked), artist, and when, in
     * grey. The first is larger. Pointing at the row sharpens the cover. */
    const line = (now, t, i) => el("li", { class: "track" },
      pixelCover(t, i === 0),
      el("span", { class: "track-text" },
        outLink(t.url, {}, t.name), " ",
        el("span", { class: "gray" }, `/${artistOf(t)}`), el("br"),
        el("span", { class: playing(t) ? "track-when track-now" : "gray track-when" }, ago(now, t))));

    let tracks = [];
    let shownKey = "";

    const render = (now) => {
      list.classList.remove("skeleton");
      list.removeAttribute("aria-hidden");
      if (!tracks.length) {
        list.replaceChildren(el("li", { class: "gray" }, "nothing played recently."));
        return;
      }
      list.replaceChildren(...tracks.map((t, i) => line(now, t, i)));
    };

    const updateCount = async () => {
      const info = await lastfm("user.getinfo");
      const n = Number(info.user?.playcount);
      if (!plays || !Number.isFinite(n)) return;
      const a = plays.querySelector("a");
      plays.replaceChildren(`${n.toLocaleString("en")} plays on `, ...(a ? [a] : ["last.fm"]), ".");
    };

    const update = async (withCount) => {
      const data = await lastfm("user.getrecenttracks", `&limit=${TRACKS}`);
      let fresh = data.recenttracks?.track;
      // an answer without tracks is Last.fm saying something went wrong
      if (!fresh) throw new Error(data.message || "no recent tracks in Last.fm's answer");
      // a single track comes as an object, not a list
      if (!Array.isArray(fresh)) fresh = [fresh];
      fresh = fresh.slice(0, TRACKS);
      const now = Math.floor(Date.now() / 1000);
      const freshKey = fresh.map((t) => `${t.url}|${t.date?.uts ?? "now"}`).join(" ");
      const arrived = freshKey !== shownKey;
      if (arrived) {
        shownKey = freshKey;
        tracks = fresh;
        render(now);
      } else {
        list.querySelectorAll(".track-when").forEach((n, i) => { n.textContent = ago(now, tracks[i]); });
      }
      if (arrived || withCount) await updateCount();
    };

    /** Check now, then every `POLL_MS` while the page is in view, and
     * straight away when it comes back. One check at a time; a failed one
     * leaves the list as it was. */
    let busy = false;
    let checks = 0;
    const check = async () => {
      if (busy || document.hidden) return;
      busy = true;
      try { await update(checks++ % COUNT_EVERY === 0); }
      catch (err) {
        console.warn("couldn't update recently played:", err);
        // the first check failed: say so in place of the placeholders (the
        // next check that works fills it in)
        if (!shownKey) {
          list.classList.remove("skeleton");
          list.replaceChildren(el("li", {}, status("failed", "couldn't reach last.fm. trying again shortly.")));
        }
      }
      finally { busy = false; }
    };
    check();
    setInterval(check, POLL_MS);
    document.addEventListener("visibilitychange", check);
  };

  // ---------------------------------------------------------- the now line

  const GITHUB_USER = "kekatomb";
  // the organisation with solutions to textbooks, CTFs and so on
  const SOLUTIONS_ORG = "kekalutions";
  const RECENT = 3;

  /** "a", "a and b", "a, b, and c" (the Oxford comma). */
  const joinAnd = (xs) => xs.flatMap((x, i) =>
    i === 0 ? [x]
    : xs.length === 2 ? [" and ", x]
    : i === xs.length - 1 ? [", and ", x]
    : [", ", x]);

  const names = (repos) => joinAnd(repos.map((r) =>
    outLink(r.html_url, {},
      r.name === `${GITHUB_USER}.github.io` ? "this site" : r.name)));

  const refreshNow = async () => {
    const intro = document.querySelector("main section.intro");
    if (!intro) return;
    const lists = await Promise.all([
      getJson(`https://api.github.com/users/${GITHUB_USER}/repos?sort=pushed&per_page=10`),
      getJson(`https://api.github.com/orgs/${SOLUTIONS_ORG}/repos?sort=pushed&per_page=10`),
    ]);
    const recent = lists.flat()
      .filter((r) => !r.fork && !r.archived)
      .sort((a, b) => (b.pushed_at ?? "").localeCompare(a.pushed_at ?? ""));
    const projects = recent.filter((r) => r.owner.login !== SOLUTIONS_ORG).slice(0, RECENT);
    const solutions = recent.filter((r) => r.owner.login === SOLUTIONS_ORG).slice(0, RECENT);

    const sentence =
      projects.length && solutions.length
        ? ["Lately I've been working on ", ...names(projects),
           ", and writing up solutions to ", ...names(solutions)]
      : projects.length ? ["Lately I've been working on ", ...names(projects)]
      : solutions.length ? ["Lately I've been writing up solutions to ", ...names(solutions)]
      : [];

    const old = intro.querySelector("p.now");
    if (!sentence.length) { old?.remove(); return; }
    const line = el("p", { class: "now" }, ...sentence, ".");
    if (old) old.replaceWith(line); else intro.append(line);
  };

  // -------------------------------------------------------------- comments

  // giscus draws the comments in a frame; until it has loaded, the build's
  // "Loading the comments…" stands in. If the frame never comes (giscus is
  // blocked or down), or never finishes once you've scrolled to it (it
  // loads lazily), that says so instead. It's loaded when the frame's `load`
  // fires or when giscus first messages this page from it, whichever comes
  // first (the message also covers a frame that loaded before this ran).
  const FRAME_WAIT = 15_000;

  const startComments = () => {
    const box = document.querySelector(".giscus");
    const wait = box?.querySelector(".giscus-wait");
    if (!wait) return;
    let done = false;
    const fail = () => {
      if (done) return;
      done = true;
      wait.replaceChildren(status("failed", "couldn't load the comments. reload to try again."));
    };
    const loaded = () => { if (!done) { done = true; clearTimeout(frameTimer); wait.remove(); } };
    addEventListener("message", (e) => {
      if (e.origin === "https://giscus.app" && e.data && typeof e.data === "object" && "giscus" in e.data) loaded();
    });

    // the frame: when it appears, wait for it to load once it's in view
    let frameTimer = setTimeout(fail, FRAME_WAIT);
    const watch = (frame) => {
      clearTimeout(frameTimer);
      frame.addEventListener("load", loaded, { once: true });
      new IntersectionObserver((entries, seen) => {
        if (!entries.some((e) => e.isIntersecting)) return;
        seen.disconnect();
        frameTimer = setTimeout(fail, FRAME_WAIT);
        frame.addEventListener("load", () => clearTimeout(frameTimer), { once: true });
      }).observe(box);
    };
    const found = box.querySelector("iframe");
    if (found) { watch(found); return; }
    new MutationObserver((_, obs) => {
      const frame = box.querySelector("iframe");
      if (frame) { obs.disconnect(); watch(frame); }
    }).observe(box, { childList: true, subtree: true });
  };

  // --------------------------------------------------------------- toggles

  // A toggle opens its panel (`aria-controls`) and closes the others opened
  // from its row. The build shows every panel, for when this doesn't run;
  // here they start closed. The open one's toggle is black (`aria-expanded`).
  const startToggles = () => {
    const toggles = [...document.querySelectorAll("button.toggle[aria-controls]")];
    const panel = (b) => document.getElementById(b.getAttribute("aria-controls"));
    for (const b of toggles) { const p = panel(b); if (p) p.hidden = true; }
    const set = (b, open) => {
      b.setAttribute("aria-expanded", String(open));
      const p = panel(b);
      if (p) p.hidden = !open;
    };
    for (const b of toggles) {
      b.addEventListener("click", () => {
        const open = b.getAttribute("aria-expanded") !== "true";
        for (const other of b.parentElement.querySelectorAll("button.toggle[aria-expanded=true]")) {
          if (other !== b) set(other, false);
        }
        set(b, open);
        // an opened panel that runs off the bottom scrolls into view
        const p = panel(b);
        if (open && p && p.getBoundingClientRect().bottom > innerHeight) {
          scrollBy({ top: p.getBoundingClientRect().top - 100, behavior: "smooth" });
        }
      });
    }
  };

  // -------------------------------------------------------------- the name

  // A wave through the name's five Geist Pixel styles (see `.logo` in
  // style.css): once when the page loads, and whenever you point at it or
  // tab to it. A wave always plays to the end before another can start.
  const PIXEL_STYLES = ["pixel-grid", "pixel-circle", "pixel-triangle", "pixel-line"];

  const startWordmark = () => {
    const logo = document.querySelector(".menu .logo");
    const last = logo?.querySelector(".ch:last-child");
    if (!logo || !last) return;
    const wave = () => {
      if (logo.classList.contains("waving")) return;
      logo.classList.add("waving");
    };
    last.addEventListener("animationend", () => logo.classList.remove("waving"));
    logo.addEventListener("pointerenter", wave);
    logo.addEventListener("focus", wave);
    // the other styles load only when first used, so the first wave would
    // flicker through the fallback: fetch them once the page has loaded (so
    // they don't hold up anything else), then wave
    const warm = () => (document.fonts
      ? Promise.all(PIXEL_STYLES.map((f) => document.fonts.load(`20px "${f}"`))).catch(() => {})
      : Promise.resolve()).then(wave);
    if (document.readyState === "complete") warm();
    else addEventListener("load", warm, { once: true });
  };

  // ---------------------------------------------------------------- plates

  // A plate shows its 1-bit dither; the scan behind it is fetched the first
  // time someone points at it (or tabs to it), and fades in once it's here
  // (`ready`, see `.plate` in style.css). The scan's address is the
  // dither's, without "-dither", as a .jpg (see `Art.scanUrl`).
  const startPlates = () => {
    for (const plate of document.querySelectorAll("figure.plate")) {
      const frame = plate.querySelector(".plate-frame");
      const dither = plate.querySelector(".plate-dither");
      if (!frame || !dither) continue;
      const fetchScan = () => {
        if (plate.querySelector(".plate-scan")) return;
        const scan = el("img", {
          class: "plate-scan", alt: "", "aria-hidden": "true", decoding: "async",
          width: dither.getAttribute("width"), height: dither.getAttribute("height"),
          src: dither.getAttribute("src").replace(/-dither\.png$/, ".jpg"),
        });
        scan.addEventListener("load", () => plate.classList.add("ready"), { once: true });
        frame.append(scan);
      };
      plate.addEventListener("pointerenter", fetchScan, { once: true });
      plate.addEventListener("focusin", fetchScan, { once: true });
    }
  };

  // -------------------------------------------------------------- contents

  // The contents column marks the section you're reading: the last one
  // whose top has reached the top of the window (give or take). Short
  // sections near the end can never reach it, so a section you jump to by
  // its entry stays marked until you scroll yourself.
  const startContents = () => {
    const links = [...document.querySelectorAll(".contents a.item")];
    const targets = links.map((a) => document.getElementById(a.getAttribute("href").slice(1)));
    if (!links.length || targets.some((t) => !t)) return;
    let shown = -1;
    let held = -1;   // a section jumped to, kept marked until you scroll
    const show = (current) => {
      if (current === shown) return;
      shown = current;
      links.forEach((a, i) => {
        a.classList.toggle("selected", i === current);
        if (i === current) a.setAttribute("aria-current", "location"); else a.removeAttribute("aria-current");
      });
    };
    const mark = () => {
      if (held >= 0) return show(held);
      const line = 80;
      let current = 0;
      targets.forEach((t, i) => { if (t.getBoundingClientRect().top <= line) current = i; });
      show(current);
    };
    const hold = (i) => { held = i; show(i); };
    links.forEach((a, i) => a.addEventListener("click", () => hold(i)));
    // scrolling by hand lets go of a jump (not the jump's own scrolling)
    const letGo = () => { held = -1; };
    addEventListener("wheel", letGo, { passive: true });
    addEventListener("touchmove", letGo, { passive: true });
    addEventListener("keydown", (e) => {
      if (["ArrowUp", "ArrowDown", "PageUp", "PageDown", "Home", "End", " "].includes(e.key)) letGo();
    });
    let queued = false;
    addEventListener("scroll", () => {
      if (queued) return;
      queued = true;
      requestAnimationFrame(() => { queued = false; mark(); });
    }, { passive: true });
    addEventListener("resize", mark);
    // arriving at an address with a section in it holds that section
    const fromHash = targets.findIndex((t) => `#${t.id}` === location.hash);
    if (fromHash >= 0) hold(fromHash); else mark();
  };

  // ------------------------------------------------------------ code blocks

  // A copy button on each code block: it copies the code as it is, and
  // says so (or that it couldn't) for a moment.
  const startCodeCopy = () => {
    for (const block of document.querySelectorAll(".codeblock")) {
      const code = block.querySelector("code");
      if (!code || !navigator.clipboard) continue;
      const button = el("button", { type: "button", class: "code-copy", "aria-label": "Copy the code" }, "copy");
      let timer = 0;
      const say = (text, done) => {
        button.textContent = text;
        button.classList.toggle("done", done);
        clearTimeout(timer);
        timer = setTimeout(() => { button.textContent = "copy"; button.classList.remove("done"); }, 1600);
      };
      button.addEventListener("click", async () => {
        try { await navigator.clipboard.writeText(code.textContent); say("copied", true); }
        catch { say("couldn't", false); }
      });
      block.append(button);
    }
  };

  // ------------------------------------------------------------ phone menu

  // On phones the menu is a bar: "index" opens a panel with the page's
  // contents (a copy of the contents column, which phones don't show) and
  // every entry. Choosing a link, the button again, or Esc closes it.
  const startMenu = () => {
    const menu = document.querySelector(".menu");
    const toggle = menu?.querySelector(".menu-toggle");
    const panel = document.getElementById("menu-panel");
    if (!menu || !toggle || !panel) return;
    menu.classList.add("collapsible");
    const contents = document.querySelector(".contents ol");
    if (contents) {
      panel.prepend(el("div", { class: "menu-contents" },
        el("p", { class: "label" }, "contents:"), contents.cloneNode(true)));
    }
    const set = (open) => {
      menu.classList.toggle("open", open);
      toggle.setAttribute("aria-expanded", String(open));
      toggle.textContent = open ? "close" : "index";
    };
    toggle.addEventListener("click", () => set(!menu.classList.contains("open")));
    panel.addEventListener("click", (e) => { if (e.target.closest("a")) set(false); });
    addEventListener("keydown", (e) => { if (e.key === "Escape" && menu.classList.contains("open")) { set(false); toggle.focus(); } });
  };

  // ---------------------------------------------------------- margin notes

  // On phones a margin note is just its number until tapped (see `.js
  // .note-anchor` in style.css); tapping again closes it.
  const startNotes = () => {
    for (const anchor of document.querySelectorAll(".note-anchor")) {
      anchor.querySelector(".note-ref")?.addEventListener("click", () => anchor.classList.toggle("open"));
    }
  };

  startMenu();
  startNotes();
  startCodeCopy();
  startContents();
  startPlates();
  startWordmark();
  startToggles();
  startComments();
  startListening();
  // a failed fetch leaves the line as the build wrote it, and says why in
  // the console
  if (document.querySelector("main section.intro")) {
    refreshNow().catch((err) => console.warn("couldn't update the now line:", err));
  }
})();
