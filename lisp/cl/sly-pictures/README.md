# sly-pictures

DrRacket-style pictures in SLY's REPL. A Lisp value that knows how to draw itself shows up as its picture. Pictures stay live: change the object, redefine its `display-object` method, or click it, and the picture on screen redraws.

![REPL with pictures](screenshots/repl.png)

It has three parts, and none of them knows about conc:

- **`picture`** (`package.lisp`, `font.lisp`, `raster.lisp`, `image.lisp`, `protocol.lisp`): images as values, in the style of Racket's `2htdp/image`, plus the `display-object` protocol. Portable CL with no dependencies, and usable without SLY.
- **`slynk-pictures.lisp`**: the Slynk side. It attaches rendered pixels to REPL results, keeps the newest pictures live, sends changed rectangles and hit-tests clicks.
- **`sly-pictures.el`**: the Emacs side, kept thin. It copies pixels into a canvas image (Emacs master / 31+) and sends clicks and keys back. It never draws.

## Loading it

```elisp
(add-to-list 'load-path "/path/to/lisp/cl/")               ; for sly-cl-forms
(add-to-list 'load-path "/path/to/lisp/cl/sly-pictures/")
(add-to-list 'sly-contribs 'sly-pictures 'append)          ; before M-x sly
```

SLY loads the contrib with its others, and each connection loads `slynk-pictures` (and `picture`) as a Slynk module from the same folder, with either of slynk's loading methods (ASDF and slynk-loader). If the Lisp can't see or load those files (Docker, another host), its REPL works as usual, without pictures.

To use only the image library, without SLY: `(push #p"/path/to/lisp/cl/sly-pictures/" asdf:*central-registry*)` then `(asdf:load-system :picture)`.

Then try `demo.lisp`: `(load ".../demo.lisp")` and `(in-package :picture-demo)`. The comments in it list forms to type.

## Images

Images are immutable values. Combining them shares the parts, so building is cheap, and pixels appear only when rendering. The names follow `2htdp/image`:

- **Shapes:** `rectangle`, `square`, `circle`, `ellipse`, `triangle`, `polygon`, `line`, `text`, `blank`, `empty-scene`. The mode is `:solid`, `:outline`, or an alpha from 0 to 255. Colours are keywords (`:red`, `:sky`), `"#rrggbb"`, or `(rgb r g b)`.
- **Combining:** `beside`, `above`, `beside/align`, `above/align`, `overlay` (first image on top), `underlay`, `overlay/xy`, `place-image` (clipped to the scene), `frame`, `pad`, `scale`.
- **Presenting:** `(presented object image)` means a click on that part of the picture finds `object`. Presentations nest, and the innermost one wins.

```lisp
(beside (circle 20 :solid :red) (square 40 :outline :blue :pen 3))
(above (text "Hello" 26 :navy) (place-image (circle 10 :solid :blue) 30 20 (empty-scene 100 40)))
```

## Making your own objects draw themselves

```lisp
(defmethod picture:display-object ((light traffic-light))
  (frame (above (lamp light :red) (lamp light :yellow) (lamp light :green))))

(defmethod picture:on-click ((light traffic-light) root)   ; return true to redraw
  (setf (state light) (next-state (state light)))
  t)

(defmethod picture:on-key ((w world) key)                    ; key is :left, :space, :a ...
  (case key (:left (decf (dx w)) t)))
```

The REPL result is still SLY's normal result button with the picture shown over it, so RET, M-RET and the part commands still act on the value.

## In the REPL

- **mouse-1** on a picture calls `on-click` on the objects under the pointer, from the innermost outward, then on the picture's own object. If none handles it, the object under the pointer opens in SLY's inspector.
- **mouse-3** copies the object under the pointer into the REPL as a new value.
- **`sly-pictures-interact`** sends keys to the picture at point (`on-key`) until C-g.
- **`sly-pictures-refresh`** redraws all live pictures.

The two mouse bindings live only on the pictures' own text (`sly-pictures-image-map`), the same way SLY's buttons carry their own maps. No mode or global keys are bound. Suggested bindings, also in the header of `sly-pictures.el`:

```elisp
(define-key sly-mrepl-mode-map (kbd "C-c C-k") #'sly-pictures-interact)
(define-key sly-mrepl-mode-map (kbd "C-c M-r") #'sly-pictures-refresh)
```

## Live updates, the CL way

The newest 16 pictures (`sly-pictures-live-limit`) are redrawn:

- after every REPL evaluation, so `(setf (state *light*) :green)` changes the picture shown above it;
- after C-c C-c, C-x C-e, `load` and the other ways SLY evaluates code (Slynk's `compile-string-for-emacs`, `interactive-eval` and similar are wrapped);
- when a method is added to or removed from `display-object`, `on-click` or `on-key`, from any thread. On SBCL these generic functions use a small `standard-generic-function` subclass with `add-method`/`remove-method` `:after` methods. Elsewhere, the next REPL evaluation or `(picture:refresh)` does the redraw;
- after a class redefinition. Instances update the CL way the next time they are drawn, and the redefinition itself goes through one of the paths above;
- on demand with `(picture:refresh [object])`, or continuously with `(slynk-pictures:watch object :interval 0.05)` for objects that other threads change. A watch stops by itself once all of the object's pictures have frozen.

Each redraw re-renders the object, compares it with the last frame in 16-pixel tiles, and sends only the changed rectangles (base64 ARGB) on the REPL's own channel. Emacs therefore needs no `sly-enable-evaluate-in-emacs`. When the size changes, the whole frame is sent.

**Freezing.** When a picture falls out of the live set, Emacs turns it into a plain canvas image holding its last pixels, and drops its pixel buffer and temp file. The Lisp side drops its reference, so the object can be garbage collected. Frozen pictures stay on screen but don't update. RET on them still works on the value.

![older pictures frozen, newer ones live](screenshots/frozen.png)

## Design choices

- **Own rasterizer, not Vecto.** It is about 200 lines of portable CL with straight-alpha blending, exact coverage on rectangle edges, and 4x4 supersampling only on pixels where an inside test disagrees across the pixel. It needs no dependencies (Quicklisp, zpb-ttf and font files), which suits SBCL, ECL and Miser alike. It is fast enough for REPL pictures: the ball demo frame renders and diffs in about 0.3 ms on SBCL. Text uses the public-domain X11 6x13 bitmap font at integer scales, so it stays crisp. The cost is that there is no TrueType text or curve paths. Vecto could be added later as a second renderer behind `render`, since images are a tree that is only turned into pixels at the end.
- **Lisp owns everything; Emacs only copies bytes.** Layout, pixels and hit-testing all live in the image, so a click maps to the real presented object, and the same picture code could feed another front end, such as a McCLIM pane or a PNG writer.
- **Canvas pixels come from a file**, not the `:data` string. This repeats a finding from conc-viz: with `:data`, Emacs's GC dominated frequent updates. Patches are written into a unibyte buffer and then to a temp file that `canvas-refresh` reloads. On this machine it takes about 6 ms per update for a small picture.
- **Fallback.** With `sly-pictures-backend` set to `ppm`, or `auto` on an Emacs without canvas images, each update is a whole PPM image. That is slower, but it works on Emacs 29 and 30.
- **Hooks without patching SLY.** `slynk-mrepl::make-results` is wrapped to add a `(:picture id w h format data)` tail to results, and Emacs advises `sly-mrepl--make-result-button`. Both are internal names, so a SLY change could break them. Asking upstream for a small presentation hook would be the clean fix.

## Toward games

The pieces a game loop needs are already in place: `on-key` input, live redraws of changed rectangles only, and `watch` as a crude fixed-rate tick. A real path would add:

1. **A tick protocol:** `(picture:on-tick object dt)` driven by a timer thread at a fixed rate, which redraws only when it returns true. This replaces `watch` + `run-ball`.
2. **Key down/up and held keys:** Emacs only sees key presses with autorepeat. A canvas buffer in its own mode could use `read-event` with a short timeout, or `input-decode-map` tricks. Truly held keys would need a dynamic module.
3. **A dedicated canvas buffer:** a `sly-pictures-play` window for one object, like conc-viz's view, instead of inline results, plus a frame budget that skips frames when Emacs falls behind.
4. **A faster path to Emacs:** a dynamic module writing straight into the canvas's `canvas_data` pointer from a socket would avoid base64 and the file write. That matters past roughly 30 fps at large sizes.
5. **Sprites:** an `image` node holding a pre-rendered pixel array (a bitmap literal or a loaded PPM/PNG) so worlds can blit instead of re-rasterizing.

## What was tested

In this sandbox: Emacs master (built Dec 24, 2026, GTK3 and cairo, under Xvfb), SLY 1.0.43 from GitHub and SBCL 2.6.11.

- Pictures appear inline for images and for `display-object` classes (traffic light, tree).
- Real X clicks work: mouse-1 runs `on-click` (the light cycles), mouse-1 on a tree node opens that node in the inspector, and mouse-3 copies a node to the REPL.
- `setf` at the REPL redraws earlier pictures.
- Redefining `display-object` redraws and resizes the picture, both through `interactive-eval` (the C-x C-e path) and from a plain thread with no SLY connection bound.
- `watch` + a thread animates the ball.
- `sly-pictures-interact` sends the left arrow to `on-key`.
- Freezing works with a live limit of 3: older pictures stay visible, and their buffers and files are gone.
- The PPM fallback works: pictures appear, clicks work and live updates arrive.

Not tested: your own Emacs build and window system (pgtk or Wayland), a dark theme (pictures are drawn on the REPL's background colour, but black text in your images will be hard to read on dark), ECL, CCL, Miser, and the slynk-loader loading method. That last one is coded, but this SLY loaded through ASDF. Picking an object to the REPL with mouse-3 shows it as text, not as a picture.
