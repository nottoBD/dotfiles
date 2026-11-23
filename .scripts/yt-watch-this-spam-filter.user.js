// ==UserScript==
// @name         YouTube – hide "…to watch this" comment spam
// @namespace    yt-watch-this-spam-filter
// @version      1.3.0
// @description  Hides "I stopped X to watch this"-style bait comments on videos and Shorts. A top-level hit takes its reply thread with it; a hit in the replies hides only that reply.
// @match        https://www.youtube.com/*
// @run-at       document-end
// @noframes
// @grant        GM_addStyle
// @grant        GM_registerMenuCommand
// ==/UserScript==

(() => {
  'use strict';

  // ─── Config ────────────────────────────────────────────────────────────────
  const CONFIG = {
    // Comments longer than this (after normalisation) are never hidden. The bait
    // is always a one-liner; this keeps real paragraphs that happen to contain
    // "...took me a week to watch the whole series" safe.
    maxLength: 300,

    // Tested against normalised text: NFKC (𝐛𝐨𝐥𝐝 / ｆｕｌｌｗｉｄｔｈ → ascii),
    // zero-width chars stripped, quotes straightened, whitespace collapsed, lowercase.
    patterns: [
      // Anywhere: "...to / could / will / gonna / I'll watch this|the|that", "2 watch this"
      /(?:\b(?:to|2|could|will|would|gonna)|'ll)\s+(?:(?:come|go|just|now)\s+)?watch\s+th/,

      // Any short comment that OPENS with "(I) stopped ..." — the meme's signature,
      // including the meta "i stopped reading the comments of what people stopped doing".
      // "I stopped by ..." is spared.
      /^(?:i(?:'ve| have)? )?(?:just )?stopped (?!by\b)/,

      // Opens with another interruption verb AND later has a bait tail
      // (watch / be here / for this / click this ...). Anchored to the opener so
      // "happy to be here" or "paused at 12:40, that map is wrong" stay visible.
      new RegExp(
        String.raw`^(?:i(?:'m|'ve| am| have)? )?(?:just )?` +
          String.raw`(?:paused|quit|left|cancell?ed|unplugged|put down|dropped|ditched|skipped|abandoned|interrupted|postponed|` +
          String.raw`(?:took|taking) a (?:quick |short )?break from|(?:came|crawled|climbed|emerged) out of)\b` +
          String.raw`.*\b(?:watch|be here|(?:for|see|hear|click|read|catch|listen to) this)\b`
      ),
    ],

    log: false, // console.info each comment that gets hidden
  };

  // ─── Matching ──────────────────────────────────────────────────────────────
  // Inserted mid-word to dodge filters → delete.
  const ZERO_WIDTH =
    /[­͏؜᠋-᠏​-‏‪-‮⁠-⁯︀-️﻿\u{E0000}-\u{E007F}]/gu;
  // Rendered as blank space → treat as space.
  const BLANKS = /[ᅟᅠㅤﾠ⠀]/g;

  const normalize = (s) =>
    s
      .normalize('NFKC')
      .replace(ZERO_WIDTH, '')
      .replace(BLANKS, ' ')
      .replace(/[‘’ʼ`´]/g, "'")
      .replace(/\s+/g, ' ')
      .trim()
      .toLowerCase();

  const isSpam = (raw) => {
    const t = normalize(raw).replace(/^(?:@\S+\s*)+/, ''); // drop leading @mentions in replies
    return t.length > 0 && t.length <= CONFIG.maxLength && CONFIG.patterns.some((re) => re.test(t));
  };

  // ─── DOM ───────────────────────────────────────────────────────────────────
  // ytd-comment-view-model = current layout, ytd-comment-renderer = legacy layout.
  const COMMENT = 'ytd-comment-view-model, ytd-comment-renderer';
  const MARK = 'data-wts-hidden';
  const REVEAL = 'wts-reveal';

  const css = `
    html:not(.${REVEAL}) [${MARK}] { display: none !important; }
    html.${REVEAL} [${MARK}] { outline: 2px dashed #e33 !important; outline-offset: -2px; opacity: .5; }
  `;
  if (typeof GM_addStyle === 'function') GM_addStyle(css);
  else document.head.appendChild(Object.assign(document.createElement('style'), { textContent: css }));

  // YouTube recycles comment elements (SPA navigation, re-sorting), so key on the
  // text last evaluated per element instead of a one-shot "processed" flag.
  const lastText = new WeakMap();

  const targetOf = (c) =>
    c.closest('ytd-comment-replies-renderer')
      ? c // reply → hide only this reply
      : c.closest('ytd-comment-thread-renderer') || c; // top-level → hide whole thread

  const scan = () => {
    for (const c of document.querySelectorAll(COMMENT)) {
      const text = c.querySelector('#content-text')?.textContent ?? '';
      if (!text.trim() || lastText.get(c) === text) continue;
      lastText.set(c, text);

      const target = targetOf(c);
      if (isSpam(text)) {
        if (!target.hasAttribute(MARK)) {
          target.setAttribute(MARK, '');
          if (CONFIG.log) console.info('[watch-this filter] hid:', text.trim());
        }
      } else {
        target.removeAttribute(MARK); // element was recycled for a legit comment
      }
    }
  };

  let timer = 0;
  const schedule = () => {
    if (!timer) timer = setTimeout(() => { timer = 0; scan(); }, 250);
  };

  new MutationObserver(schedule).observe(document.documentElement, {
    childList: true,
    subtree: true,
    characterData: true,
  });
  document.addEventListener('yt-navigate-finish', schedule);
  window.addEventListener('scroll', schedule, { passive: true });
  // Backstop for comment batches loaded on scroll: cheap re-sweep even if no
  // mutation/scroll event reached us (unchanged comments are skipped via lastText).
  setInterval(scan, 1500);
  scan();

  // ─── Menu: temporarily show what was filtered (dashed red outline) ────────
  if (typeof GM_registerMenuCommand === 'function') {
    GM_registerMenuCommand('Show/hide filtered comments', () => {
      const on = document.documentElement.classList.toggle(REVEAL);
      const n = document.querySelectorAll(`[${MARK}]`).length;
      console.info(`[watch-this filter] ${n} filtered on this page; reveal ${on ? 'ON' : 'OFF'}`);
    });
  }
})();
