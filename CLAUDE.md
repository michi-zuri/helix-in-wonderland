# Working on Helix in Wonderland with Claude

This file is for Claude Code sessions (and anyone else helping). It holds what
README.md doesn't: how the owner likes work done, the design decisions behind
the chapters, and the tricks that made past work go well. Read README.md too;
it has the commands, the code layout and the rules that keep chapters safe to
change. Everything that happened so far is documented issue by issue and pull
request by pull request (from #1 on GitHub): when in doubt why something is the
way it is, read the issue and PR that introduced it.

## Who it's for

A game for the owner's son, learning Helix and ten-finger typing. The owner
(Michael, `rad@killian.email`) reviews the changes and plays them on staging.
Keep every text the child reads short, friendly and concrete.

## How every request is handled

1. **Document it as an issue first.** Title in plain words; body with the
   problem or request and, for a design, the agreed proposal.
2. **Fix it on a branch** (`feature/<topic>-<issue number>` or
   `fix/<topic>-<issue number>`) with a targeted change. No drive-by
   refactors; small related fixes found on the way are fine if the PR says so.
3. **Open a pull request** that says "Fixes #N", what changes, and how it was
   checked.
4. **State how confident you are**, and why (tests, browser check, what was not
   checked).
5. **Merge only when confident** and the `check` job is green. Merge commits
   (`merge_method=merge`), not squash.
6. Report back briefly: what came out, the confidence statement, and how the
   approach worked (the owner likes to learn which approach worked for complex
   things). Prefer honest reflection over reassurance.

Ask before building when a request is ambiguous and expensive to redo; for
designs, propose first (one or two options with trade-offs) and build once the
owner agrees. Clear, small requests: just do them.

Staging is GitHub Pages: <https://michi-zuri.github.io/helix-in-wonderland/>,
published by `.github/workflows/pages.yml` on every push to `main`.

Commits and PRs end with the attribution lines the session's own instructions
give (co-author trailer and session link).

### Commands used for the routine (GitHub, today)

```sh
gh api repos/michi-zuri/helix-in-wonderland/issues -f title="…" -F body=@issue.md --jq .number
git push -u origin <branch>
gh api repos/michi-zuri/helix-in-wonderland/pulls -f title="…" -f head=<branch> -f base=main -F body=@pr.md --jq .number
gh api repos/michi-zuri/helix-in-wonderland/commits/<sha>/check-runs --jq '[.check_runs[] | .status + ":" + (.conclusion // "-")]'
gh api -X PUT repos/michi-zuri/helix-in-wonderland/pulls/<n>/merge -f merge_method=merge
```

The local folder may be called `helix-wonderland`, but the repository is
`michi-zuri/helix-in-wonderland`; if a push fails with 403, check
`git remote get-url origin` first.

## Before saying something works

- `npm run check` (format, elm-review, all tests) and `npm run build`.
  `npx elm-review --fix-all-without-prompt` clears unused code after removals;
  `npm run format` fixes formatting.
- **Every new or changed key is pressed inside the real chapter**, not only in
  `Editor.Core`. (The Curiouser chapter once blocked `gg`/`ge` because its lock list
  wasn't updated, #51: the editor tests passed, the chapter didn't.) Chapters
  decide which commands are unlocked (`isUnlocked`), so test through the
  chapter's `update`.
- **Program tests for anything the shell does** (`tests/ProgramFlowTest.elm`,
  elm-program-test, #75): menus, starting chapters, results, the end card,
  saved progress and settings, fullscreen. They run the whole `App` with
  simulated keys ("keydown"), frames ("frame") and ports, so they replace
  clicking through the game in a browser. Press exactly the keys a player
  would: an extra Enter after a chapter goes on to the results, the next
  chapter or the menu. `App.update` returns `App.Command`s as data;
  `Main` only turns them into ports and subscriptions.
- **A Playwright screenshot only for visual changes** (layout, CSS, long
  lines, fullscreen), which program tests can't see: clipped goal lines (#65)
  and the cut-off title button (#69) were found that way. Playwright and
  Chromium are usually pre-installed (`require('playwright')`,
  `chromium.launch()`). Open `dist/site/index.html`, click "Unlock all
  chapters", choose a chapter (`j` × n, Enter), press Enter until
  `.overlay .card` appears, wait 600 ms, press `1`/`2`/`3`. Keys like `ö` need
  `document.dispatchEvent(new KeyboardEvent('keydown', { key }))`, not
  `keyboard.type`. Screenshots stay in the scratchpad; never commit them.
- **Elm packages without package.elm-lang.org**: if the sandbox can't reach
  it, `python3 tools/fetch_elm_packages.py <author/name>` and
  `python3 tools/make_elm_registry.py` fetch packages from GitHub (README).

## Design decisions to keep

**Every chapter**
- After the opening story, a difficulty card: Easy / Challenge / Mad
  (`Difficulty`, `Ui.DifficultyChoice`). The most tarts are 1 / 2 / 3; mistakes
  can cost tarts below that. Keys `1 2 3` or `j k` + Enter.
- The puzzle text follows the language setting until the difficulty is picked,
  then stays fixed.
- Instructions wait until they are relevant; during the story the panel is
  empty (`Chapter.Story.instructions`). Hints come **one at a time**, the one
  that helps right now.
- "Our best" on the results card is a route **we found and verified in a test**
  that plays it through the real chapter, using **only keys the game has taught
  by then**. Exact shortest-path solvers were tried and were far too slow (over
  8 minutes); a hand-tuned route plus a test is the approach.
- Hidden sentences: chapter 4's word sequences and chapter 6's odd words form
  hidden sentences. The game never points them out; keep them secret in the UI.
- No on-screen keyboard (removed in #53). Fullscreen mode (#57) shows only stage,
  panel and status line; Esc leaves browser fullscreen. `j k` leaves INSERT
  everywhere, as this Helix config would (#110; the chosen escape keys with a
  timeout of #59/#61 are gone): `j` waits with no timeout and shows a little
  menu (k NORMAL, j a j), `j j` types one j, `j` + any other key types both.
  It lives in `Editor.Session.press`; every time fullscreen starts, a card
  explains it and shows the `config.toml`.

**Keys, by chapter** (what's taught where; don't use untaught keys in hints or
"Our best" routes)
1. Home row typing in one long fall, in small steps: left hand finger by
finger and in pairs, then the right hand, then `g h`, the index fingers
`f g h j`, the others `a s d k l ;`, then the whole row (#72, #124). 2. `h j k l`, counts like `5j`,
which also jump over dropped things (#89).
3. Insert mode with the golden key: `i`, Esc, `c` on emojis that stand for
words (#73, #107); typed letters are lowercase home row only. 4. `e`, `c` and `.` (repeat the last change) on words; typed letters
add `e c i` and the full stop, no `o` (#74).
5. `r` (replace), `f` + letter (find), `;`, `gh gl gg ge g.` (#146; the
currant chase with `gj gk` and the `gw` Cheshire Cat easter egg are gone,
and `gw` is locked).
6. `w`, `x`, `d`, `u`, counts like `3w`, `2x`, `gh`. This is the last chapter;
finishing it shows the end card. (Chapter 7, Advice from a Caterpillar, taught
`a`; it was deleted in #144, so no chapter teaches `a` now.)

Chapter numbers changed over time: up to #68 Drink Me was 3 and the
Caterpillar 6; #69–#70 briefly had a right-hand chapter first; since #73 the
order above holds. Read old issues with that in mind.

- **New typing letters come in batches of at most 5** on top of those learned
  before (#71).
- `e` and `b` are **locked** in chapter 6: the owner wants to teach them
  later, with more thought about why they're needed.

**Chapter specifics worth knowing**
- Chapter 2: every door is locked (a dialog says so; with the key, it doesn't
  fit). A count jumps over dropped things (`x`); a single step bumps, and a
  count that would land on one fails as a whole. One module decides what a
  move does (`Chapter.Hall.Move`), for the game and for "Our best"
  (`Chapter.Hall.Route`). Challenge can be walked with single steps; Mad is
  full of dropped things with stepping stones only, counts at most 5, at
  least 10 moves (#89; filled completely in #91: 17 moves, 33 keystrokes).
  Halls were found with a throwaway Python copy of the move rules that
  tries random stepping-stone chains; the Elm tests check the result. The mad hall's shuffling doors and their hidden clock
  (#29–#32, #63) are gone.
  No panel, as in chapter 1: the goal and the tips are in dialogs (on AZERTY
  the key dialog adds that digits need Shift), and the status line shows
  `h← j↓ k↑ l→` (or the count being typed) and the position (#85).
  The golden key lies on the glass table with the bottle next to it (`K B`
  in the maps, both not walkable); walking into the key takes it and Alice
  stays in front of the table, and `Chapter.Hall.Route` knows that (#86).
- Chapter 1: twenty stages in one fall (#124): `f`3 `d`3 `df`6 `s`3 `a`3
  `as`6 `sd`6 `asdf`12, the right hand the same (`jk`, `l;`, `kl` as pairs),
  `gh`6 `fghj`12 `asdkl;`12, then the whole home row with no end (the
  letters follow the layout). The stages before the last have 114 jars;
  the grounds are at 120 / 140 / 200 jars (a perfect
  player spends about 20 s beyond the 114 on Challenge, 56 s on Mad). Jar letters come from a shuffle bag
  (#126): each stage's keys equally often, as many as its jars; the last
  stage's bag is 30 (each key 3 times); an empty bag refills with a fresh
  shuffle (missed jars, the endless last stage). On Easy, a player who stays in the last stage
  for 80 s without reaching the ground goes round again, skipping only the
  8 single-finger stages (#72, #83, #124). While any dialog shows,
  everything stands still but the dialog's text (#124); a stage's dialog
  waits until the last caught jar has flown to Alice, and keys meanwhile
  do nothing (#128). Mistakes "slow her down", never "lift her up".
  No panel: test players missed instructions there, so each stage opens with
  a dialog that pauses the fall, the first one saying to press a jar's letter
  as soon as it shows; the status line keeps the stage's keys and the depth
  (#81). An empty panel is hidden in every chapter (`.panel:empty`). Keep the
  dialogs few: Esc isn't announced (#83).
- A chapter opens if the one before has a tart, or if it or any later chapter
  has one, so reordering never locks away what a player reached
  (`Progress.isOpen`). Retired save names (`rabbit-hole-right-hand`, `caterpillar`)
  count for nothing.
- Chapter 3: the key is Insert mode. `i` puts it into a lock (INSERT, the key
  sticks out of the keyhole of the cursor's line), every key then works the
  lock, `h j k l` too; Esc pulls it out. Missing words are gaps (two spaces
  between words, one before punctuation) for `i`, or emojis standing in for
  a word for `c` (no single wrong letters: that's `r`, kept for later;
  #107). Everything typed is lowercase home row. The puzzles and routes were
  generated from a notation (`{had}` gap, `{😊:glad}` emoji) by a throwaway
  script, then verified in the tests. On
  mad the key slips out after 1 s without a key and throws away everything typed
  since it went in (#73, #109). No panel (#93): each
  hint is a dialog told once, the first time it helps; closing a dialog
  counts as a key, so reading never makes the key slip; the goal stands in
  the editor box under the lines, so everything fits on one screen. The door
  has one lock per line of the text, gold while that line is exactly its
  goal line (spaces included); lines too many add one lock that never opens (only one, however many; #105),
  fewer lines show fewer locks; it opens on exactly the goal's locks, all
  gold (#101, #103). Enter inserts new lines (blocking it made a deleted
  line break impossible to restore).
- Chapter 4 (#74, replacing the typing from memory of #35): one `***` a
  line, each line's word in a column next to it. Normal mode; `e c`, the
  word, `j k`; `e .` for a word straight after the same word. A change
  (from `c` or `i` to `j k`) has 300 ms a letter of the line's word plus
  600 ms, twice that on Easy (#140), counted only while no dialog shows; too slow undoes it. A wrong
  word escaped in time stays (back with `k`, `e` until selected, `c`; on
  the first line `gg`, unlocked here and named in that hint as "the start
of the first line", or `5h e`; `2gg` works too but isn't mentioned).
  On the first line, a wrong word and `k` (which can't go higher) bring a
  dialog about `gg` every time (#142).
  `h j l` and `i` bring one dialog saying `e c .` are quicker; `k` doesn't,
  it is the way back. Enter and Backspace work in INSERT as everywhere:
  line breaks can be deleted, so they must be typable again (#122, as in
  chapter 3). "Our best" is computed (`DrinkMe.ourBest`) and played in a test.
  The key lies on the glass table and stays there while Alice shrinks.
  Word lists avoid `j` (it starts `j k`).
- Chapter 5 (#146, replacing the currant chase of #47/#55): Alice's address
  for her feet's boots (book, chapter 2), four short lines. A little mouse
  keeps swapping one letter for a wrong one (marked); `r` + the right letter
  fixes it. The mouse only swaps letters typed by then (`swappable`: home
  row without `j`, plus `e c i`) for others of them, so every fix is a
  known key. Not fixed in time (15 / 8 / 4.5 s), the mouse "runs off with
  it": a miss, and the letter stays wrong, without a clock, until fixed; the
  chapter ends only when the address is right. Stages place swaps so one
  way is quick: close by (`h l`), further along the line (`f` + letter,
  placed so no earlier copy of that letter is in the way; `;` so `r`
  changes one letter), another line (`gg ge gh gl`), anywhere (`g.`: a swap
  is a change, as `Session.replaceChar` makes it). Helix's `f` searches
  across lines and selects from the cursor, so `f` then `r` changes the
  whole stretch; the panel then says to press `;` first. `r` leaves line
  breaks alone (Helix would replace them too).
- Chapter 7 (Advice from a Caterpillar) is gone (#144). Its save name
  `caterpillar` is retired like `rabbit-hole-right-hand`; the caterpillar
  picture stays in the pixel editor. Its Mad poem was Alice's garbled "You
  are old, Father William" (#65); a smoke-ring twist had been discussed and
  postponed.

## Conventions (in addition to README.md)

- German: Swiss spelling, `ss`, never `ß`. Both languages in `Texts.elm` always.
- Keyboard layouts: QWERTZ DE, QWERTZ CH, QWERTY, AZERTY. Keys are handled by
  the character they type.
- Saved-data keys never change (`Chapter.Id.toKey`, `Keyboard.Layout.toKey`).
- Story text is from the 1865 book or newly written; characters are drawn from
  the book, never from films.
- Time only through `Frame` messages, randomness only through seeds.
- Pixel-art proposals come from the pixel editor trimmed of every empty
  edge (#134), so they can be bigger or smaller than the picture they
  replace. When merging, pad them back to the size their frames share (all
  Alice pictures are 12 wide: the game places them by size, and a walking
  frame of another width would jump) or adjust where the game draws them,
  and say which in the PR. Several frames (#136) come with a blank line
  between them and a frame rate; frames are trimmed together. The editor's
  `alice` is two frames (standing, stepping) at `walkingFramesPerSecond`,
  which chapter 4 also uses.

## Techniques that worked

- **Route harness for puzzles**: a throwaway test module that plays a route
  through the chapter and fails with a log of cursor, selection, keystrokes and
  current line after each step. Tune the route step by step, then turn it into
  a permanent test and put its keystroke count in `Texts`. Useful facts about
  this Helix model: after Esc the cursor stays where it was, on the character
  after the typed text, as in Helix (not Vim; #115), so Esc then `i` goes on
  in the same place; `h`/`l` go on across line ends, the line break being a
  place of its own (#119), so a big `h` count no longer stops at the line start;
  `j` onto a shorter line lands past its end, where `i` appends; `w` selects the
  word plus its trailing space, so `c` needs the space typed back.
- **Playthrough tests** (`tests/Playthrough.elm`: `start`, `send`, `sendAll`,
  `finishedWith`, `toastCount`) with `Frame` messages for time, and simulated
  players (patient, slow) for timing features.

## Next: moving from GitHub to a self-hosted Forgejo

The owner plans to move the repository to Forgejo on their own NixOS server,
keeping the same issue → PR → merge routine. The chat this was planned in
couldn't reach other hosts, so the work continues in a Claude Code cloud
session whose environment has:

- **Network access: Custom**, with the Forgejo domain listed, and the default
  package registries kept (npm is needed for Elm).
- **A network secret** for the Forgejo domain holding a Forgejo access token
  (header `Authorization`, prefix `token`), ideally from a bot account limited
  to this repository. The proxy adds it to requests, so the token never appears
  in the session.

Plan, each step as its own issue and PR where it changes the repo:

1. Check the connection: `git ls-remote https://<forgejo>/<owner>/helix-in-wonderland.git`
   and `curl https://<forgejo>/api/v1/version`.
2. The owner imports the GitHub repo in Forgejo ("New migration → GitHub", with
   issues, PRs, labels, milestones and releases) so #1–#66 come along.
3. Port `.github/workflows/pages.yml` to Forgejo Actions (`.forgejo/workflows/`):
   same `npm ci`, `npm run check`, `npm run build`; replace the GitHub Pages
   deploy with copying `dist/site` to a folder the server's web server serves
   (staging). The runner is the NixOS `services.gitea-actions-runner` with
   `pkgs.forgejo-runner`.
4. Make `src/Project.elm` and `tools/build.mjs` (which write the repository and
   "Suggest a change" / pixel-art proposal links into the page) work with a
   Forgejo URL, and update README.md and ART.md.
5. Switch `origin`, then replace the `gh` commands above with Forgejo's API
   (Gitea-compatible, `/api/v1`; verify against the server's `/api/swagger`):
   - issue: `POST /repos/{owner}/{repo}/issues` `{title, body}`
   - pull request: `POST /repos/{owner}/{repo}/pulls` `{title, body, head, base}`
   - CI status: `GET /repos/{owner}/{repo}/commits/{sha}/status`
   - merge: `POST /repos/{owner}/{repo}/pulls/{n}/merge` `{"Do": "merge"}`
   Then update the routine section of this file.
6. Optionally keep GitHub as a push mirror for the code.
