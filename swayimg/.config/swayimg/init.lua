-- Configuration file for swayimg
-- tested with version 5.6

-- colourscheme
color1 = 0xffdadada
color2 = 0xff282828
color3 = 0xff404040
color4 = 0xbb000000
color5 = 0xffD3F527

-- General config
swayimg.mode = "gallery"
swayimg.antialiasing = true
swayimg.decoration = false
swayimg.overlay = false
swayimg.exif_orientation = true
swayimg.dnd_button = "MouseRight"

-- Image list n
swayimg.imagelist.order = "numeric"
swayimg.imagelist.reverse = false
swayimg.imagelist.recursive = false
swayimg.imagelist.adjacent = false

-- Text overlay configuration
swayimg.text.font = "monospace"
swayimg.text.size = 15
swayimg.text.padding = 10
swayimg.text.color = color1
swayimg.text.background = color4
swayimg.text.shadow = color4
swayimg.text.timeout = 3
swayimg.text.status_timeout = 3
swayimg.text.visible = false

-- Image viewer mode
swayimg.viewer.default_scale = "optimal"
swayimg.viewer.default_position = "center"
swayimg.viewer.drag_button = "MouseLeft"
swayimg.viewer.set_window_background(color2)
swayimg.viewer.set_image_chessboard(25, color1, color3)
swayimg.viewer.autocenter = true
swayimg.viewer.loop = false
swayimg.viewer.preload = 1
swayimg.viewer.set_mark_color = color5
swayimg.viewer.text = {
  topleft = {
    "File: {name}",
    "Format: {format}",
    "File size: {sizehr}",
    "File time: {time}",
    "EXIF date: {meta.Exif.Photo.DateTimeOriginal}",
    "EXIF camera: {meta.Exif.Image.Model}"
  },
  topright = {
    "Image: {list.index} of {list.total}",
    "Frame: {frame.index} of {frame.total}",
    "Size: {frame.width}x{frame.height}"
  },
  bottomleft = {
    "Scale: {scale}"
  },
}


-- helper function to move the window vieport in viewer mode
function move_viewport (direction)
  local wnd = swayimg.get_window_size()
  local pos = swayimg.viewer.get_position()

  x = pos.x
  y = pos.y

  if direction == "left" then
    x = math.floor(pos.x + wnd.width / 10)
  elseif direction == "right" then
    x = math.floor(pos.x - wnd.width / 10)
  elseif direction == "up" then
    y = math.floor(pos.y + wnd.width / 10)
  elseif direction == "down" then
    y = math.floor(pos.y - wnd.width / 10)
  end

  swayimg.viewer.set_abs_position(x, y)
end

-- move the viewport of the image
-- arrow keys
swayimg.viewer.on_key("Left", function()
  move_viewport("left")
end)

swayimg.viewer.on_key("Down", function()
  move_viewport("down")
end)

swayimg.viewer.on_key("Up", function()
  move_viewport("up")
end)

swayimg.viewer.on_key("Right", function()
  move_viewport("right")
end)

-- jkl;
swayimg.viewer.on_key("j", function()
  move_viewport("left")
end)

swayimg.viewer.on_key("k", function()
  move_viewport("down")
end)

swayimg.viewer.on_key("l", function()
  move_viewport("up")
end)

swayimg.viewer.on_key("semicolon", function()
  move_viewport("right")
end)

-- bind mouse vertical scroll button with pressed Ctrl to zoom in the image at mouse pointer
-- coordinates
swayimg.viewer.on_mouse("Ctrl-ScrollUp", function()
  local pos = swayimg.get_mouse_pos()
  local scale = swayimg.viewer.get_scale()
  scale = scale + scale / 10
  swayimg.viewer.set_abs_scale(scale, pos.x, pos.y);
end)

-- exit to gallery mode
swayimg.viewer.on_key("Escape", function()
  swayimg.mode = "gallery"
end)

swayimg.viewer.on_key("q", function()
  swayimg.mode = "gallery"
end)

-- select previous, next, first, and last images
swayimg.viewer.on_key("p", function()
  swayimg.viewer.open("prev")
end)

swayimg.viewer.on_key("n", function()
  swayimg.viewer.open("next")
end)

swayimg.viewer.on_key("Home", function()
  swayimg.viewer.open("first")
end)

swayimg.viewer.on_key("End", function()
  swayimg.viewer.open("last")
end)

swayimg.viewer.on_key("Comma", function()
  swayimg.viewer.open("first")
end)

swayimg.viewer.on_key("Period", function()
  swayimg.viewer.open("last")
end)

-- set image scale (fit by height, width, and reset)
swayimg.viewer.on_key("h", function()
  swayimg.viewer.set_fix_scale("height")
end)

swayimg.viewer.on_key("w", function()
  swayimg.viewer.set_fix_scale("width")
end)

swayimg.viewer.on_key("r", function()
  swayimg.viewer.reset()
end)

-- rotation and flipping
swayimg.viewer.on_key("Shift-less", function()
  swayimg.viewer.rotate(270)
end)

swayimg.viewer.on_key("Shift-greater", function()
  swayimg.viewer.rotate(90)
end)

swayimg.viewer.on_key("Shift-h", function()
  swayimg.viewer.flip_horizontal()
end)

swayimg.viewer.on_key("Shift-v", function()
  swayimg.viewer.flip_vertical()
end)

-- mark currently displayed image
swayimg.viewer.on_key("m", function()
  swayimg.viewer.mark_image()
end)

-- Slide show mode, same config as for viewer mode with the following defaults:
swayimg.slideshow.timeout = 5
swayimg.slideshow.default_scale = "fit"
swayimg.slideshow.set_window_background("auto")
swayimg.slideshow.text = {
  topleft = { "{name}" }
}

-- exit to viewer mode
swayimg.slideshow.on_key("Escape", function()
  swayimg.mode = "viewer"
end)

swayimg.slideshow.on_key("q", function()
  swayimg.mode = "viewer"
end)

-- Gallery mode
swayimg.gallery.aspect = "fit"
swayimg.gallery.thumb_size = 200
swayimg.gallery.padding_size = 5
swayimg.gallery.border_size = 5
swayimg.gallery.border_color = color1
swayimg.gallery.selected_scale = 1.15
swayimg.gallery.selected_color = color3
swayimg.gallery.unselected_color = color2
swayimg.gallery.window_color = color2
swayimg.gallery.mark_color = color5
swayimg.gallery.cache = 100
swayimg.gallery.preload = false
swayimg.gallery.pstore = false
swayimg.gallery.text = {
  topleft = { "File: {name}" },
  topright = { "{list.index} of {list.total}" },
}

-- bind Enter key to open image in viewer
swayimg.gallery.on_key("Return", function()
  swayimg.mode = "viewer"
end)

-- quit swayimg
swayimg.gallery.on_key("Escape", function()
  swayimg.exit()
end)

swayimg.gallery.on_key("q", function()
  swayimg.exit()
end)

-- image selection
swayimg.gallery.on_key("j", function()
  swayimg.gallery.select("left")
end)

swayimg.gallery.on_key("k", function()
  swayimg.gallery.select("down")
end)

swayimg.gallery.on_key("l", function()
  swayimg.gallery.select("up")
end)

swayimg.gallery.on_key(";", function()
  swayimg.gallery.select("right")
end)

swayimg.gallery.on_key("p", function()
  swayimg.gallery.select("left")
end)

swayimg.gallery.on_key("n", function()
  swayimg.gallery.select("right")
end)

swayimg.gallery.on_key("comma", function()
  swayimg.gallery.select("first")
end)

swayimg.gallery.on_key("period", function()
  swayimg.gallery.select("last")
end)

swayimg.gallery.on_key("g", function()
  swayimg.gallery.select("first")
end)

swayimg.gallery.on_key("Shift-g", function()
  swayimg.gallery.select("last")
end)

-- mark currently selected image
swayimg.gallery.on_key("m", function()
  swayimg.gallery.mark_image()
end)

--
-- Other configuration examples
--

-- force set scale mode on window resize (useful for tiling compositors)
swayimg.on_window_resize(function()
  if swayimg.mode == "viewer" then
    swayimg.viewer.set_fix_scale("optimal")
  end
end)

-- print paths to all marked files by pressing Ctrl-p in gallery mode
swayimg.gallery.on_key("Ctrl-p", function()
  local entries = swayimg.imagelist.get()
  for _, entry in ipairs(entries) do
    if entry.mark then
        print(entry.path)
    end
  end
end)
