# DESIGN.md — the shared design system for pmatools and nmatools

Version 0.2.0 (2026-12-17). Status: **approved by the owner** (2026-12-17), including the
three decisions in §13.

- This file is the **single source of truth** for how the two Shiny apps look:
  pmatools (pairwise, `shiny/`) and nmatools (network, `inst/app/` in
  [ykfrkw/nmatools](https://github.com/ykfrkw/nmatools)).
- nmatools keeps a short [`docs/DESIGN.md`](https://github.com/ykfrkw/nmatools/blob/main/docs/DESIGN.md)
  that points here and records only what is specific to nmatools and how it migrates.
  **Values are written here and nowhere else.**
- The side-by-side audit behind this draft (sources, measured values, screenshots) is
  the owner's local report `2026-12-17_pmatools_nmatools_design_compare.md`.

## 0. Scope and where the values come from

**Shared:** colour, type, spacing, corner radius, shadow, components (buttons, inputs,
cards, tables), state display (loading, failure, empty) and accessibility.

**Not shared:** screen flow, the number and names of steps, header layout, and anything
that follows from the two apps doing different analyses (§10). Nothing is rebuilt.

| What | Taken from | Why |
|---|---|---|
| Colour and typeface | the owner's design system (FDS), `tokens.json` | FDS decision "product screens match colour and typeface only" (2026-12-09). nmatools adopted it on 2026-12-16 |
| Everything else: how tokens are layered, the accessibility rules, how a wait shows, how a failure shows | pmatools, `shiny/www/` | Each stylesheet there has one job and an admission rule, and components read tokens rather than hex. Of the two apps it is the more systematic |
| Spacing scale | both (already identical) | no change |

## 1. Principles

### Calm Tool Rule
Researchers sit with these tools for hours. White ground, one navy, and colour only where
it carries meaning.
⚠️ Avoid: gradients, raised buttons, decorative shadows → separate areas with a surface
colour (`panel`, `pale`) and a 1px rule instead.

### One Primary Action Rule
One filled (primary) button per screen. Everything else is a secondary button or a text
link.
**Violation:** a filled "Next" in the header and another in the side column.

### Words Carry Meaning Rule
Every judgement and state is shown in words (plus ✓ ● ✎ where useful). Colour only
supports.
**Violation:** a signal-table cell that is coloured but carries no judgement word.

### Tokens Only Rule
Component CSS never writes a hex value; it reads a token. Values are written once — in
pmatools in the `:root` block of `shadcn.css` (plus `bs_theme()` in `shiny/app.R`), in
nmatools in the `:root` block of `shell.css` (plus `bs_theme()` in `inst/app/app.R`).
**Exception:** exported tables and figures (flextable, ggplot) cannot read CSS, so the R
palette lists carry the same values (§2.3, §9).

### Selection Is Not a Warning Rule
A selected state is a `primary` outline, ✓ and bold — never a red or strong amber fill.

## 2. Colour

### 2.1 Interface roles

pmatools writes tokens shadcn-style (HSL triplets read as `hsl(var(--x))`); nmatools
writes hex custom properties. Each app keeps its own notation; only the **roles and
values** are shared. HSL triplets are rounded — check contrast against the hex.

| Shared name | Hex | HSL | pmatools variable | nmatools variable | Contrast on white | Do | Don't |
|---|---|---|---|---|---|---|---|
| `bg` | #FFFFFF | 0 0% 100% | `--background`, `--card` | `bg` | – | page and card ground | – |
| `panel` | #F3F7FB | 210 50% 97% | `--muted`, `--secondary` | `panel` | – | side column, table header row, secondary surface | text |
| `pale` | #D9EAF6 | 205 62% 91% | `--accent` (gets its own value) | `pale` | – | current step, selected row, info notice | large page areas |
| `ink` | #15233A | 217 47% 15% | `--foreground` | `ink` | 15.75 | body text, headings | – |
| `sub` | #55617A | 221 18% 41% | `--muted-foreground` | `sub` | 6.22 (5.78 on `panel`) | secondary text, notes, unreached steps | the only cue that something is clickable |
| `primary` | #1B2F55 | 219 52% 22% | `--primary`, `--ring` | `primary` | 13.25 (white text) | primary button, current-step outline, selection outline, focus ring | large fills other than the primary button |
| `on-primary` | #FFFFFF | 0 0% 100% | `--primary-foreground` | (white) | 13.25 | primary button text | – |
| `accent` | #2D6FA3 | 206 57% 41% | link colour (`bs_theme(... "link-color")`) | `accent` | 5.37 | text links only | buttons, fills, plot lines (FDS: one accent use per medium) |
| `alert` | #B3261E | 3 71% 41% | `--destructive` | `alert` | 6.54 | failures and input errors (text and left rule) | selection, the "Major concerns" verdict, filled banners |
| `line` | #C9D3E0 | 214 27% 83% | `--border`, `--input` | `line` | 1.51 | borders, dividers | text |
| `focus` | = `primary` | | `--focus-ring` | `primary` | 13.25 | 2px keyboard focus ring | – |

### 2.2 Notices

| Kind | Surface | Text | Left rule | Used for |
|---|---|---|---|---|
| Info ("Before you start") | `pale` | `ink` | `primary` | dismissible guidance |
| Caution | #FFF8E6 (`--warn-bg`) | #7A4F00 (`--warn-fg`, 6.73) | #EFD99C (`--warn-border`) | assumptions to check before analysis |
| Failure | `bg` | `alert` | `alert`, 3px | a failed computation, an input error |
| Done | `cert-high-bg` | `cert-high-fg` | – | loaded, confirmed |

pmatools' current info colours (#DBEAFE / #1E3A8A) are replaced by `pale` / `ink`.

### 2.3 Judgement colours (GRADE certainty, CINeMA judgements, risk of bias)

The surfaces are already identical in both apps (netmetaviz pastel palette). The text
colours meet WCAG 2.2 AA (4.5:1) and become **the same values in both apps**.

| GRADE certainty | CINeMA judgement | Risk of bias | Surface | Text | Contrast |
|---|---|---|---|---|---|
| High | No concerns | Low | #D7E8D3 | #1E5E2A | 6.09 |
| Moderate | – | – | #CCCCE9 | #01008B | 9.74 |
| Low | Some concerns | Some concerns | #F8EDD7 | #6B4E00 | 6.66 |
| Very low | Major concerns | High | #E8D0D0 | #8B0000 | 6.85 |
| Not set | Not assessed | – | #E8E8E8 | #55617A | 5.07 |

- Shared variable names are pmatools' `--cert-{high,moderate,low,vlow}-{bg,fg}`.
  nmatools' `--no-*`, `--some-*`, `--major-*` may stay as aliases of the same values.
- The text values are nmatools' (owner-approved 2026-12-16). pmatools' current
  `--cert-*-fg` (#1B5E1A, #7A4F00, #7A0000) already pass AA; the change is barely
  visible (decision 1).
- Use judgement colours only where they show a judgement: signal-table cells, verdict
  badges, plot lines, exported tables.
- ⚠️ Avoid the legacy `--grade-*-fg` (#238B21 is 3.42, #DAA521 is 1.93), including for
  rules and borders → use `--cert-*-fg`.

### 2.4 Data colours in figures

Unordered series use FDS's Okabe-Ito subset, all ≥ 3:1 on white: #0072B2, #D55E00,
#009E73, #CC79A7, #6B7280. Never reuse judgement colours to tell series apart.

## 3. Type

**Principle:** one typeface, tabular figures, one shared scale. Only the body size
follows each app's density.

| Item | Value |
|---|---|
| Typeface | `"Noto Sans", -apple-system, "Segoe UI", system-ui, sans-serif` (system face where Google Fonts cannot load) |
| Monospace | `ui-monospace, SFMono-Regular, Menlo, Consolas, monospace` |
| Figures | `font-variant-numeric: tabular-nums` |

| Context | Token | Size / line height | Weight | Reasoning |
|---|---|---|---|---|
| footnotes, small badges | `text-xs` | 12px / 1.4 | 400 | the floor; never body text |
| notes, table cells, step labels | `text-sm` | 13px / 1.45 | 400 | a note under a table and a note inside it read at the same weight |
| body, dense screens | `text-base-dense` | 14px / 1.5 | 400 | nmatools: signal table and primary button fit 1280×800 |
| body, reading screens | `text-base` | 16px / 1.5 | 400 | pmatools: embedded in WordPress, more prose guidance |
| card and sub-headings | `text-md` | 15px / 1.4 | 600 | |
| screen heading | `text-lg` | 18px / 1.35 | 600 | one per screen |
| step title | `text-xl` | 24px / 1.3 | 600 | pmatools' "Step 1: Data"; not used in nmatools |
| buttons | – | 14px | 600 primary / 500 secondary | both apps |

- Body size (14 vs 16px) differs on purpose (decision 3); the rest of the scale is shared.
- On-screen text is English in both apps.

## 4. Spacing, radius, shadow

| Token | Value | Use case |
|---|---|---|
| `space-1` | 4px | icon-to-label gap, gap between signal-table cells |
| `space-2` | 8px | between controls in one group |
| `space-3` | 12px | vertical cell padding in tables |
| `space-4` | 16px | inside cards and boxes, between groups |
| `space-5` | 24px | page gutter, between cards |
| `space-6` | 32px | major breaks |
| `radius` | 6px | buttons, inputs, cards, cells (decision 2) |
| `radius-sm` | 4px | small badges, inline code |
| `radius-pill` | 999px | step markers, count badges |
| `target-min` | 24px | minimum target for small controls (WCAG 2.5.8) |

- pmatools writes rem (`0.25rem` …), nmatools px. The values are equal; keep each
  notation.
- **Shadow** only on things that float over content (busy pill, drawer, dialog):
  `0 4px 14px` in `ink` at 25%. ⚠️ Avoid shadows on cards and buttons → a 1px `line`
  border or a `panel` surface.

## 5. Components

| Situation | Component | Spec | Why |
|---|---|---|---|
| go on / run | primary button | `primary` fill, white 14px/600, height 36px, 16px side padding, `radius` | one per screen |
| cannot go on yet | primary button, disabled | `line` fill, `sub` text (4.11:1), `cursor: not-allowed` | opacity alone looks different on each surface (pmatools uses 0.4 today). Inactive controls are exempt from WCAG 1.4.3; the label next to it says why it is disabled |
| bulk action, back, change | secondary button | white, `line` border, `ink` text, height 36px | does not compete with the primary |
| help, minor action | text link | `accent`, underlined | the underline says it is clickable |
| input, select | input / select | white, `line` border, height 36px, `radius`; `primary` border on focus | |
| reason, free text | textarea | ≥ 3 rows, `line` border | |
| a group | card | white, 1px `line`, `radius`, `space-4` inside | no shadow |
| reference, summary column | panel | `panel` surface, no border, `space-4` inside | tells reading areas from input areas |
| where am I | step marker | 13px, numbered. Current: `pale` fill, `primary` outline, 600. Done: ✓. Unreached: `sub` | the shape stays per app (§10) |
| lists, numbers | table | 13px, `tabular-nums`, header row `panel` and 600, `line` dividers | same face and colours as the exported tables |
| a judgement | badge / cell | judgement surface and text, `radius` | §2.3 |

**Free area:** how flowcharts and figures are presented, the tour, drawer layouts. Keep the
calm-tool tone: when in doubt, remove rather than add.

## 6. State display

| State | Visual | Reasoning |
|---|---|---|
| cold start | skeleton bars in `panel`, a spinner, one sentence ("Starting…") | never look frozen; pmatools' splash is the model |
| computing | thin `primary` bar at the top, a "Calculating…" pill, a spinner on the pressed button, stale output dimmed | one place says what is running; pmatools' `busy.css` is the model |
| multi-stage computing | vertical stages: done ✓, current spinner and sentence, pending in `sub` | nmatools' running stages are the model |
| failure | one line above the content: 3px `alert` left rule, `alert` text, one sentence on how to fix | no filled red banner |
| input error | one `alert` sentence under the field, `alert` border on the field | show it where it happened |
| empty | one line in the box (e.g. "All judgements made.") plus the next action | no empty tables, no dead ends |
| done | ✓ and a word ("Loaded") | not colour alone |

- Spinners and hover transitions run about 150ms; no bounce.
- Under `prefers-reduced-motion: reduce`, motion stops (pmatools' `theme.css` rule; to be
  added to nmatools).

## 7. Accessibility

| Rule | Value |
|---|---|
| Text contrast | ≥ 4.5:1 at every size (exempt, as in WCAG 1.4.3: disabled controls). Non-text (borders, rules, markers) ≥ 3:1, except `line`, which only divides and is never the sole cue that something is interactive |
| Focus | `:focus-visible` only: 2px `focus` ring, 2px offset, on every focusable element |
| Target size | ≥ 24px (`target-min`); main controls 36px |
| Colour scheme | light only (`color-scheme: light`); no dark theme |
| Viewport | at 1280×800 the primary button is visible without scrolling; nothing truncates at 375px |

## 8. Don'ts (→ do this instead)

- Hex in component CSS → read a token (Tokens Only Rule).
- Red (`alert`) for selection or a verdict → `primary` outline and ✓.
- Any red other than `alert` (e.g. #EF4343, 3.78) as text → `alert` (6.54).
- Two primary buttons → make the second a secondary button or a link.
- Shadows or gradients on cards and buttons → borders and surface colours.
- A judgement shown by colour alone → always add the word.
- Different judgement colours on screen and in exports → the same values in the R
  palettes and in CSS.
- Changing a token in one app only → change this file first, then both apps (§12).

## 9. Exports (tables and figures)

- Exported Word tables use a face that survives Office. pmatools' flextable builders name
  Arial, and `shadcn.css` restyles only the family of `.tabwid` back to the page face on
  screen; nmatools should do the same.
- Judgement colours are identical on screen and in exports (§2.3).

## 10. Intended differences

| Item | pmatools | nmatools | Why it stays |
|---|---|---|---|
| Steps | Data → Meta-analysis → Certainty → Export | Data → Results → Review → Figures & export | different analyses |
| Step marker shape | numbered breadcrumb with ">" | row of pill buttons | header layouts differ; colours, outline and ✓ are shared |
| Page width | max 1200px, centred | full width, 400px side column | pmatools is embedded in WordPress; nmatools' tables are wide |
| Body size | 16px | 14px | decision 3 |
| Guidance | tour and "Before you start" banner | "Advanced" drawer | different users' familiarity |
| Judgement input | flowchart answers | three-way button group | Core GRADE and CINeMA procedures differ |

## 11. Hand-off to implementation

Once this file is approved, each app changes in its own PR. This draft's PR changes no
CSS.

**pmatools** (`shiny/www/shadcn.css` `:root`, `bs_theme()` in `shiny/app.R`)

1. Put §2.1 into `:root` as HSL triplets; `bs_theme(primary = "#1B2F55")`; link colour
   `accent`. Check what reads `--accent` today (it equals `--muted`) before giving it
   `pale`.
2. Noto Sans via `bs_theme(base_font = bslib::font_google("Noto Sans"))` and
   `--font-sans`; `tabular-nums` on `body`.
3. `--radius` to 6px; `--cert-*-fg` to §2.3; `--info-*` to §2.2; the four
   `--grade-*-fg` references in `data-input.css` to `--cert-*-fg`.
4. Buttons and inputs to 36px high, button text 14px (600 primary / 500 secondary); `--radius-pill` 9999px may stay (it renders the same as 999px). Disabled primary button: from opacity to `line` / `sub`.
5. Judgement text colours in the flextable exports to §2.3. Record it in `NEWS.md`.

**nmatools** (`inst/app/www/shell.css`, `bs_theme()` in `inst/app/app.R`)

1. Add the `theme.css` rules: `:focus-visible`, `target-min`, `prefers-reduced-motion`.
2. Bring the computing display toward pmatools' `busy.css` (top bar and pill).
3. Values already match this file (decisions 2 and 3 keep nmatools as it is).

## 12. Changing this file

- Change a value here first, then in both apps, in the same PR or the ones right after.
- nmatools' `docs/DESIGN.md` never copies values (copies drift). nmatools' `docs/5s/DESIGN.md` (approved 2026-12-16) still lists values as the record of its Surface decisions: when a shared value changes here, update that record in the same nmatools PR, and treat this file as the winner if the two ever disagree.
- If FDS `tokens.json` changes colour or type, revisit §2 and §3.

## 13. Decisions (approved by the owner, 2026-12-17)

1. **Adopt FDS colour and type (navy #1B2F55, Noto Sans) in pmatools.** Decided: yes
   (FDS decision of 2026-12-09; nmatools already approved). pmatools' primary moves from
   near-black to a clear navy, and its face from the system font to Noto Sans. Judgement
   text colours take nmatools' values.
2. **One corner radius of 6px.** Decided: yes (nmatools approved it; pmatools'
   buttons are already 6px, only its cards and inputs move from 8px).
3. **Body size.** Decided: keep the difference for now (pmatools 16px, nmatools
   14px) with the rest of the scale shared; align later if use shows a need.
