# fortwin

Windows on X11 in Fortran, through libxcb only, which is opened at run time
(a program that never opens a window needs no X libraries): one window with keyboard,
pointer, wheel, clipboard and primary selection, title, size, maximisation,
visibility and display scale, and a wait that other threads can end.

```fortran
use fortwin
type(window_t) :: win
type(win_event_t) :: ev
if (.not. win_open(win, "Hello", 640, 480)) error stop "no X display"
do
    call win_wait(win, -1.0)                   ! or a timeout in seconds
    do while (win_next_event(win, ev))
        if (ev%kind == WIN_EV_CLOSE) stop
        if (ev%kind == WIN_EV_TEXT) print *, ev%text
    end do
end do
```

- Keyboard from the server's XKB keymap through libxkbcommon, libxkbcommon-x11
  and libxcb-xkb, also opened at run time: every layout and layout switch,
  Compose sequences of the locale and `~/.XCompose`, auto-repeat recognised. A
  dead key and a character that do not compose type both. Key events carry the
  unshifted character for shortcuts: on a Cyrillic or Greek layout the Latin
  letter of another layout, else of the US layout. Without these libraries the core keymap gives Shift, Caps Lock, AltGr,
  NumLock and the seven Latin-1 dead keys.
- Clipboard and primary selection as owner and as requester, UTF-8, including
  incremental transfers from other clients.
- `win_wake` (callable from any thread, also from C) ends a `win_wait`.
- The window id and connection serve as the surface of a Vulkan swapchain
  (VK_KHR_xcb_surface), as in [fortgfx](https://github.com/lazy-fortran/fortgfx).

Input methods for Chinese, Japanese and Korean and Wayland are not supported yet.

## Tests

```sh
fo test --all        # or: fpm test; starts its own Xvfb unless FORTWIN_TEST_DISPLAY is set
```

The window test runs on an Xvfb it starts itself and exchanges selections with
a second X client in its own process (`test/clip_peer.f90`).

## Next step: pictures on the graphics card

A window in fortdesk hands over its picture in main memory today. It will also be able to pass a handle on a picture that lies on the graphics card, together with a number that says when the picture is finished.
fortdesk gives each picture back when it no longer reads it. A program that draws with the processor changes nothing.

Done when a window at 3840 x 2160 changes 60 times a second without a copy through main memory, and the way through main memory still passes its tests.
