;;; Configuration file for swayimg
;; tested with version 5.7
;;
;; ... written in fennel!!!11!!one!!

;;; colourscheme
(set color1 0xffdadada)
(set color2 0xff282828)
(set color3 0xff404040)
(set color4 0xbb000000)
(set color5 0xffD3F527)

;;; General config
(set swayimg.mode "gallery")
(set swayimg.antialiasing true)
(set swayimg.decoration false)
(set swayimg.overlay false)
(set swayimg.exif_orientation true)
(set swayimg.dnd_button "MouseRight")

;;; Image list
(set swayimg.imagelist.order "numeric")
(set swayimg.imagelist.reverse false)
(set swayimg.imagelist.recursive false)
(set swayimg.imagelist.adjacent false)

;;; Text overlay
(set swayimg.text.font "monospace")
(set swayimg.text.size 15)
(set swayimg.text.padding 10)
(set swayimg.text.color color1)
(set swayimg.text.background color4)
(set swayimg.text.shadow color4)
(set swayimg.text.timeout 3)
(set swayimg.text.status_timeout 3)
(set swayimg.text.visible false)

;;; Image viewer
(set swayimg.viewer.default_scale "optimal")
(set swayimg.viewer.default_position "center")
(set swayimg.viewer.drag_button "MouseLeft")
(swayimg.viewer.set_window_background color2)
(swayimg.viewer.set_image_chessboard 25 color1 color3)
(set swayimg.viewer.autopos "center")
(set swayimg.viewer.loop false)
(set swayimg.viewer.preload 1)
(set swayimg.viewer.set_mark_color color5)
(set swayimg.viewer.text
     {:topleft ["File: {name}"
                "Format: {format}"
                "File size: {sizehr}"
                "File time: {time}"
                "EXIF date: {meta.Exif.Photo.DateTimeOriginal}"
                "EXIF camera: {meta.Exif.Image.Model}"]
      :topright ["Image: {list.index} of {list.total}"
                 "Frame: {frame.index} of {frame.total}"
                 "Size: {frame.width}x{frame.height}"]
      :bottomleft ["Scale: {scale}"]})

;; helpers to move the window vieport in viewer mode
(macro decrease [val]
  `(math.floor (- ,val offset)))

(macro increase [val]
  `(math.floor (+ ,val offset)))

(fn move-viewport [direction]
  (let [pos (swayimg.viewer.get_position)
        wnd (swayimg.get_window_size)
        offset (/ wnd.width 10)]
    (case (string.lower direction)
      "left"    (swayimg.viewer.set_abs_position (increase pos.x) pos.y)
      "right"   (swayimg.viewer.set_abs_position (decrease pos.x) pos.y)
      "up"      (swayimg.viewer.set_abs_position pos.x (increase pos.y))
      "down"    (swayimg.viewer.set_abs_position pos.x (decrease pos.y)))))

;; move the viewport of the image
;; arrow keys
(swayimg.viewer.on_key "Left" (fn [] (move_viewport "left")))
(swayimg.viewer.on_key "Down" (fn [] (move_viewport "down")))
(swayimg.viewer.on_key "Up" (fn [] (move_viewport "up")))
(swayimg.viewer.on_key "Right" (fn [] (move_viewport "right")))

;; shifted vim keys (jkl;)
(swayimg.viewer.on_key "j" (fn [] (move_viewport "left")))
(swayimg.viewer.on_key "k" (fn [] (move_viewport "down")))
(swayimg.viewer.on_key "l" (fn [] (move_viewport "up")))
(swayimg.viewer.on_key ";" (fn [] (move_viewport "right")))

;; zoom image relative to the cursor
(fn zoom-image [kmods horizontal vertical]
  "Handle the scroll wheel on the image viewer."
  (if (not= vertical 0)
    (let [mouse (swayimg.get_mouse_pos)
          scale swayimg.viewer.scale
          new-scale (- scale (* vertical (/ scale 10)))]
       (swayimg.viewer.set_abs_scale new-scale mouse.x mouse.y))))

(swayimg.viewer.on_scroll zoom-image)

;; exit to gallery mode
(swayimg.viewer.on_key "Escape" (fn [] (set swayimg.mode "gallery")))
(swayimg.viewer.on_key "q" (fn [] (set swayimg.mode "gallery")))

;; navigate to the previous, next, first, and last images
(swayimg.viewer.on_key "p" (fn [] (swayimg.viewer.open "prev")))
(swayimg.viewer.on_key "n" (fn [] (swayimg.viewer.open "next")))
(swayimg.viewer.on_key "Home" (fn [] (swayimg.viewer.open "first")))
(swayimg.viewer.on_key "End" (fn [] (swayimg.viewer.open "last")))
(swayimg.viewer.on_key "Comma" (fn [] (swayimg.viewer.open "first")))
(swayimg.viewer.on_key "Period" (fn [] (swayimg.viewer.open "last")))

;; set image scale
(swayimg.viewer.on_key "h" (fn [] (swayimg.viewer.set_fix_scale "height")))
(swayimg.viewer.on_key "w" (fn [] (swayimg.viewer.set_fix_scale "width")))
(swayimg.viewer.on_key "r" (fn [] (swayimg.viewer.reset)))

;; rotation and flipping
(swayimg.viewer.on_key "Shift-less" (fn [] (swayimg.viewer.rotate 270)))
(swayimg.viewer.on_key "Shift-greater" (fn [] (swayimg.viewer.rotate 90)))
(swayimg.viewer.on_key "Shift-h" (fn [] (swayimg.viewer.flip_horizontal)))
(swayimg.viewer.on_key "Shift-v" (fn [] (swayimg.viewer.flip_vertical)))

;; mark currently displayed image
(swayimg.viewer.on_key "m" (fn [] (swayimg.viewer.mark_image)))

;;; Slide show mode -- same config as viewer but with the following defaults
(set swayimg.slideshow.timeout 5)
(set swayimg.slideshow.default_scale "fit")
(swayimg.slideshow.set_window_background "auto")
(set swayimg.slideshow.text {:topleft ["{name}"]})

;; exit to viewer mode
(swayimg.slideshow.on_key "Escape" (fn [] (set swayimg.mode "viewer")))
(swayimg.slideshow.on_key "q" (fn [] (set swayimg.mode "viewer")))

;;; Gallery mode
(set swayimg.gallery.aspect "fit")
(set swayimg.gallery.thumb_size 200)
(set swayimg.gallery.padding_size 5)
(set swayimg.gallery.border_size 5)
(set swayimg.gallery.border_color color1)
(set swayimg.gallery.selected_scale 1.15)
(set swayimg.gallery.selected_color color3)
(set swayimg.gallery.unselected_color color2)
(set swayimg.gallery.window_color color2)
(set swayimg.gallery.mark_color color5)
(set swayimg.gallery.cache 100)
(set swayimg.gallery.preload false)
(set swayimg.gallery.pstore false)
(set swayimg.gallery.text
     {:topleft ["File: {name}"]
      :topright ["{list.index} of {list.total}"]})

;; bind Enter key to open image in viewer
(swayimg.gallery.on_key "Return" (fn [] (set swayimg.mode "viewer")))

;; quit swayimg
(swayimg.gallery.on_key "Escape" (fn [] (swayimg.exit)))
(swayimg.gallery.on_key "q" (fn [] (swayimg.exit)))

;; navigation
(swayimg.gallery.on_key "j" (fn [] (swayimg.gallery.select "left")))
(swayimg.gallery.on_key "k" (fn [] (swayimg.gallery.select "down")))
(swayimg.gallery.on_key "l" (fn [] (swayimg.gallery.select "up")))
(swayimg.gallery.on_key ";" (fn [] (swayimg.gallery.select "right")))
(swayimg.gallery.on_key "p" (fn [] (swayimg.gallery.select "left")))
(swayimg.gallery.on_key "n" (fn [] (swayimg.gallery.select "right")))
(swayimg.gallery.on_key "comma" (fn [] (swayimg.gallery.select "first")))
(swayimg.gallery.on_key "period" (fn [] (swayimg.gallery.select "last")))
(swayimg.gallery.on_key "g" (fn [] (swayimg.gallery.select "first")))
(swayimg.gallery.on_key "Shift-g" (fn [] (swayimg.gallery.select "last")))

;; mark currently selected image
(swayimg.gallery.on_key "m" (fn [] (swayimg.gallery.mark_image)))

;;; Other configuration examples
;; force set scale mode on window resize -- useful for tiling compositors
(fn rescale-window []
  (when (= swayimg.viewer.mode "viewer")
      (swayimg.viewer.set_fix_scale "optimal")))

(swayimg.on_window_resize rescale-window)

;; print paths to all marked files by pressing C-p in gallery mode
(fn print-marked-paths []
  (each [_ entry (ipairs (swayimg.imagelist.get))]
    (when entry.mark
      (print entry.path))))

(swayimg.gallery.on_key "Ctrl-p" print-marked-paths)
