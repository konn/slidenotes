# `slidenotes` DSL, Configuration & Theme Reference

## 1. Deck Configuration (`slidenotes.toml` or YAML Frontmatter)

`slidenotes` loads `slidenotes.toml` in the deck directory (if present) and merges YAML frontmatter from `slides.md` (frontmatter overrides `slidenotes.toml`).

```toml
[deck]
title = "Interactive Presentation"
theme = "default"               # "default" | "chalkboard" | "slidev-compat" | path to .css
aspect_ratio = "16/9"           # logical canvas defaults to 1024x576
canvas_width = 1024
transition = "fade"             # none | fade | dissolve | swap | wipe-left | wipe-right | slide-left | slide-right | push | zoom | magic-move

[deck.lists]
incremental = false             # true | false
depth = 1                       # integer depth (1, 2, ...) or "all"
animation = "fade"              # fade | pop | drop | scale | wipe-right | ...

[markdown]
extensions = ["+markdown_in_html_blocks", "+markdown_attribute"]

[math]
macros_files = ["macros.sty", "macros.yaml"]

[code]
theme = "pygments"              # skylighting style name (pygments, kate, breezeDark, ...)
line_numbers = false

[presenter]
enabled = true
timer_minutes = 25
lan_remote = true
port = 3030

[shortcuts]
repeat_initial_ms = 260
repeat_interval_ms = 60

[shortcuts.bindings]
# Bind keyboard combos and pointer/touch gestures uniformly:
# - Taps / clicks (left <25%, center 25%..75%, right >75%):
#   TapLeft, TapCenter, TapRight, Tap,
#   DoubleTapLeft, DoubleTapCenter, DoubleTapRight, DoubleTap,
#   ClickLeft, ClickCenter, ClickRight, Click,
#   DoubleClickLeft, DoubleClickCenter, DoubleClickRight, DoubleClick
# - 4-way touch swipes: SwipeRight, SwipeLeft, SwipeUp, SwipeDown
next_step       = ["ArrowRight", "Space", "TapCenter", "ClickCenter", "SwipeRight"]
prev_step       = ["ArrowLeft", "TapLeft", "ClickLeft", "SwipeLeft"]
slide_start     = ["ArrowUp", "PageUp", "SwipeUp"]
slide_end       = ["ArrowDown", "PageDown", "SwipeDown"]
first_slide     = ["Home"]
last_slide      = ["End"]
toggle_laser    = ["l"]
toggle_ink      = ["p"]
clear_ink       = ["Shift+p", "Shift+d"]
toggle_overview   = ["o"]
open_presenter    = ["s"]
toggle_fullscreen = ["f"]
# Optional actions (unbound by default): peek_prev_slide, skip_or_return
```

## 2. Per-Slide Frontmatter

Place a YAML frontmatter block right after a `---` slide separator:

```markdown
---
transition: swap
incremental: true
incremental-depth: 1
list-animation: fade
layout: cover
class: dark-hero
background: "#0f172a"
---
```

Supported keys:
- `transition` / `transition-out`: overrides deck `transition` for this slide.
- `incremental`, `incremental-depth` (`1`, `2`, `"all"`), `list-animation`: per-slide list policy overrides.
- `layout`: layout helper class (e.g., `cover`, `section`, `two-cols`, `center`).
- `class` / `classes`: extra CSS class(es) added to `<section class="sn-slide ...">`.
- `background`: CSS background color/image applied via `--sn-slide-bg`.
- `clicks`: explicit click count override (useful for interactive click-driven widgets).

## 3. Click Specification Grammar (`click=`)

| Syntax | Visible when |
|---|---|
| `.click` (no value) | Auto-assigned next sequential click `k` (`click >= k`) |
| `click=2` | `click >= 2` |
| `click=2..4` | `2 <= click <= 4` |
| `click=2+` | `click >= 2` |
| `click=0` | Always visible (overrides incremental list policy) |
| `class-at="2:hl-accent, 3:dim"` | Toggles CSS classes dynamically at specified click steps |

## 4. Spatial Positioning & Anchor Overlays

### Columns (`.columns` / `.column`)
- Attributes on `.columns`: `ratio="1.5:1"`, `cols="3"`, `gap="20px"`, `align="start|center|end|stretch"`.
- Attributes on `.column`: `width="35%"`.

### Absolute Pinning (`.pin` / `.abs`)
- Attributes: `x`, `y`, `left`, `top`, `right`, `bottom`, `w`, `h`, `z`, `rotate` (degrees), `anchor` (`top-left`, `center`, `top-right`, `bottom-left`, `bottom-right`).
- Uses CSS `translate:` independently of `transform:` so `.pin` composes safely with `anim=pop|drop|scale` and Magic Move!

### TikZ-Style Connectors (`.connect` / `.arrow`) & Rings (`.ring`)
- Anchor sides: `from="id:right"` (`center`, `top`, `bottom`, `left`, `right`, `top-left`, `top-right`, `bottom-left`, `bottom-right`, `auto`).
- Attributes on `.connect`: `from`, `to`, `bend` (degrees), `out` / `in` (tangent angles), `elbow="hv|vh|hvh|vhv"`, `arrow="end|start|both|none"`, `style="solid|dashed|dotted"`, `color="accent|red|blue|green|amber|purple|#hex"`, `stroke="2.5"`, `pad="6"`, `click`, `anim="draw"`.
- Attributes on `.ring`: `target`, `shape="ellipse|rect|rounded"`, `pad="6"`, `color`, `stroke`, `click`, `anim="draw"`.

## 5. TeX Macros (`.sty` and YAML)

- `.sty` files support `\newcommand{\foo}[n]{body}` and `\DeclareMathOperator{\Op}{Op}`.
- `.yaml` files map macro names to strings (`"\\N": "\\mathbb{N}"`).
- Built-in KaTeX macros (`\click`, `\anim`, `\hl`, `\move`, `\mark`) are always injected automatically and use KaTeX `trust: true` HTML extensions.

## 6. Theme CSS Custom Properties (`--sn-*`)

Override these in a custom `.css` theme file:

```css
:root {
  --sn-bg: #ffffff;
  --sn-fg: #0f172a;
  --sn-accent: #2563eb;
  --sn-muted: #64748b;
  --sn-surface: #f8fafc;
  --sn-border: #cbd5e1;
  --sn-red: #e11d48;
  --sn-blue: #2563eb;
  --sn-green: #16a34a;
  --sn-amber: #d97706;
  --sn-purple: #7c3aed;
  --sn-font-sans: "Inter", "Hiragino Sans", sans-serif;
  --sn-font-mono: "JetBrains Mono", monospace;
  --sn-slide-padding: 44px 56px;
}
```

## 7. Presenter, Remote, Laser, Ink & Print URLs

- Normal viewer: `/` (hash `#s=3&c=2` jumps to 1-based slide 3, click 2)
- Presenter View: `/presenter` or `?presenter=1` (shortcut `p`)
- Mobile/Tablet LAN Remote: `/remote` or `?remote=1`
- Print / PDF mode: `?print` (final click per slide), `?print&clicks=steps` (every click as a page), `?print&notes` (handout)
- Keyboard tools: `l` / `L` laser pointer, `d` draw ink, `Shift+d` clear slide ink, `o` overview grid.
