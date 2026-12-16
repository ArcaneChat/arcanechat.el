# arcanechat.el: ArcaneChat in Emacs

`arcanechat.el` is an [ArcaneChat](https://arcanechat.me) client for Emacs 28.1 or later;
like ArcaneChat it chats with every Delta Chat client.
It starts `deltachat-rpc-server` from [chatmail/core](https://github.com/chatmail/core)
as a subprocess on an accounts directory, shows the chats of its profiles in a list,
and opens one buffer per chat: type after the prompt, RET sends.
It needs no other Emacs packages. `arcanechat.el` loads its parts, which lie next to it:

- `arcanechat-rpc.el`: the connection to the server;
- `arcanechat-chat.el`: the chat buffers;
- `arcanechat-chatlist.el`: the chat list, what it opens for a profile (relays,
  proxies, config, QR codes, backups), and forwarding;
- `arcanechat-contacts.el`: the contact list, the profiles of chats and contacts,
  adding members, who reacted, and sharing a contact.
- `arcanechat-qt.el`: the Python with PySide6 that runs the windows, and calls,
  voice messages, photos and the making of thumbnails;
- `arcanechat-apps.el`: running apps (webxdc), their cards, the map, and the app store;
- `arcanechat-media.el`: the media of a chat or profile, images, stickers, videos,
  audio, apps and files, the images as thumbnails.

Four more files must lie next to them: the two Python programs of those windows,
`arcanechat-webview.py`, which shows apps, calls and a message's HTML in web views,
and `arcanechat-qt.py`, which records voice messages, takes photos and makes
thumbnails, without a web view; `arcanechat-call.html`, the calls web app of
Delta Chat; and `maps.xdc`, the maps app. Every way of installing below keeps them.


## Install

1.  Install `deltachat-rpc-server`, for example with

        uv tool install deltachat-rpc-server     # or: pipx install deltachat-rpc-server

    or take a binary from the [core releases](https://github.com/chatmail/core/releases).
    It needs deltachat-rpc-server 2.65.0 or later.

2.  Install the package in one of the ways under "Ways to install" below.

3.  Nothing more is needed when `deltachat-rpc-server` is on the `PATH`
    (the `exec-path` of Emacs): the first `M-x arcanechat` asks for the directory
    of arcanechat.el, `arcanechat-config-dir`, suggesting `~/.emacs.d/arcanechat`,
    and offers to save the answer
    (`y` saves, RET or `n` does not). Without the server on the `PATH`, or when
    `deltachat-rpc-server --version` fails there, it first asks where it is.
    To set either beforehand:

    ```elisp
    (setq arcanechat-rpc-server "~/.local/bin/deltachat-rpc-server"
          arcanechat-config-dir "~/.local/share/arcanechat-emacs")
    ```

    The profiles go into `accounts` in it, which deltachat-rpc-server opens and
    nothing else touches; arcanechat.el keeps its own files next to it:
    `thumbnails`, and what apps store (`webxdc`). Calls keep nothing.
    An accounts directory can be open in one process only,
    so Emacs needs one of its own, not the one Delta Chat Desktop uses.

### Ways to install

Replace `URL` with the address of this repository.

Straight from the repository, without cloning by hand:

- Emacs 29 or later:

      M-x package-vc-install RET URL RET

  `M-x package-vc-upgrade` updates it later.
- Emacs 30 or later, in the init file:

  ```elisp
  (use-package arcanechat :vc (:url "URL"))
  ```
- With straight.el or elpaca, naming the files that go with it:

  ```elisp
  (straight-use-package
   '(arcanechat :type git :repo "URL" :files ("*.el" "*.py" "*.html" "*.xdc")))
  (elpaca (arcanechat :repo "URL" :files ("*.el" "*.py" "*.html" "*.xdc")))
  ```

From a clone (`git clone URL ~/src/arcanechat.el`):

- Emacs 29 or later, as a package that the clone stays the source of; `git pull`
  there updates it:

      C-u M-x package-vc-install-from-checkout RET ~/src/arcanechat.el RET arcanechat RET

  `C-u` lets it be named `arcanechat`, not after the directory. In Emacs 31 this
  command is marked obsolete in favour of its user Lisp directory, and still works.
- Emacs 31 or later: `M-x package-install-file RET ~/src/arcanechat.el/ RET`.
  (Emacs 28 to 30 copy only the .el files of a directory, so not there.)
- Any Emacs, as a package file: `make package` in the clone makes
  `arcanechat-0.1.0.tar`, which `M-x package-install-file` installs with all its files.
  That .tar can also be handed to others, who need no clone.
- Any Emacs, without the package manager, in the init file:

  ```elisp
  (add-to-list 'load-path "~/src/arcanechat.el")
  (autoload 'arcanechat "arcanechat" "Start ArcaneChat." t)
  ```

  The autoload loads arcanechat.el only on the first `M-x arcanechat`, so Emacs
  starts as fast as without it; the package managers above set that up themselves.

  This is the way for working on arcanechat.el: Emacs loads the clone as it is,
  and "Updating" below brings a change into the running Emacs.

`M-x arcanechat` starts the server and shows the chat list. To get to the chat list
from anywhere, a key of its own in the init file helps; `C-c` and a letter are the
keys Emacs leaves to its users:

```elisp
(global-set-key (kbd "C-c a") #'arcanechat)
```

In every buffer of arcanechat.el, `?` (`C-c ?` in a chat, where `?` is typed) shows its
keys at the bottom of the frame, each with what it does, as magit does; the next key
runs its command and closes them, `C-g` just closes them.
`q` closes a buffer of arcanechat.el for good, killing it, not only its window:
lists, profiles, QR codes, media, info texts; only the chat list stays, as below.
The chat list buffer `*arcanechat*` holds the connection, as ERC's server buffer does:
killing it asks whether to stop the running server, and so does killing Emacs.
Either, or `M-x arcanechat-quit`, stops the server cleanly;
the chat list then says `stopped` in its mode line, and `M-x arcanechat` starts it again.
`C-u M-x arcanechat` asks for deltachat-rpc-server and the directory of arcanechat.el,
offering the ones set, and uses them for this session only, saving nothing: a way to
open other profiles for a while. ArcaneChat running on another directory is
closed first, with its chats and apps, after asking.


## Updating

A changed `arcanechat.el`, committed or not, comes into the running Emacs with
`M-x load-file RET ~/src/arcanechat.el/arcanechat.el RET`, from whichever folder it
is in; the files next to it are then taken from there too. A changed part, like
`arcanechat-chat.el`, comes in the same way, with its own `M-x load-file`. ArcaneChat keeps running,
open chats stay, and new commands and keys work at once. Messages already drawn
stay as they were drawn: `M-x revert-buffer` in a chat draws it anew with the new
code, keeping what is typed, and chats opened later are drawn with it anyway.

With the clone on the `load-path`, an `arcanechat.elc` (or one of a part) left in it from a
`M-x byte-compile-file` is what the next start of Emacs loads, even when the .el
is newer, unless `load-prefer-newer` is t; without an .elc, Emacs loads the .el.

## After sleep

When the machine wakes up, ArcaneChat notices the gap in its 30 second timer
and tells core that the network may have changed, so it reconnects at once;
`g` in the chat list and `M-x arcanechat` do the same.

## A profile for Emacs

Emacs works with the profiles already in `accounts` in `arcanechat-config-dir`.
To put one there:

- `M-x arcanechat-import-backup`: a backup file exported on another device
  (Settings, Chats, Export Backup). Emacs becomes a second device of that profile,
  and messages show on both.
- `M-x arcanechat-add-as-second-device`: the text of the QR code that
  "Add Second Device" on another device shows; the profile comes over the network.
- `+` in the chat list, or `M-x arcanechat-add-profile`: a new profile.
  It asks for an invite link or a relay code like `dcaccount:nine.testrun.org`
  (empty lets core take the chatmail relay that answers fastest), a name and an image.

Then `i` in the chat list shows the profile's invite QR code, to scan or to copy and send,
and `j` opens someone else's invite link to start a chat.


## Keys

In the chat list:

| Key       | Does                                   |
|-----------|----------------------------------------|
| RET       | open the chat; on a profile header, hide or show its chats |
| TAB       | hide or show the chats of the profile on the line |
| S-TAB     | hide the chats of all profiles, or show them all when all are hidden (in the contact list too) |
| R         | the relays of the profile on the line; there `a` adds one, `d` removes one |
| +         | add a profile: an invite link or relay code (optional), a name, an image (optional) |
| C         | the configuration of the profile on the line; there RET changes a value, `v` shows a hidden one |
| M         | mute the profile on the line, so that it shows no notifications, or unmute it |
| E         | change the image, name, bio or calls of the profile on the line; an empty image or bio takes it away; Calls is "Show calls screen for accepted contacts", yes or no |
| S         | save a backup of the profile on the line into a directory, to import on another device |
| T         | add a second device: a QR code to scan with "Add as Second Device" on the other one, which then gets the profile; q stops |
| V         | what core says about the profile on the line (get_info): versions, connection, database, settings; the storage report follows when ready |
| L         | the map of the profile on the line, with the places of all its chats |
| G         | the media of all chats of the profile on the line: images, stickers, videos, audio, apps or files, as `C-c M-m` in a chat |
| P         | the proxies of the profile on the line; there RET uses one, or on the one in use turns proxies off, `a` adds one and uses it, `d` removes |
| D         | delete the profile on the line with all its chats, after asking |
| g         | refresh, telling core first to reconnect if needed |
| u         | only chats with unread messages, again for all |
| l         | leave the group on the line, or delete the chat |
| *         | mark the chat on the line, or unmark it; on a profile header all its chats |
| U         | unmark all chats                       |
| r         | mark the chat on the line read if it has new messages, else unread; on a profile header, all its chats read |
| p         | pin the chat on the line to the top, or unpin it |
| e         | archive the chat on the line, or unarchive it    |
| m         | mute the chat on the line for 1 hour to forever, or unmute it |
| A         | only the archived chats, again for the others    |
| n         | a new group or channel; a group then offers contacts to add |
| c         | the contacts, RET on one opens the chat with it; / searches |
| N         | a new group or channel like the one on the line: name, image, description, a group's members |

With several profiles, the chat list has a header for each, with its image, name
and counts, over its chats, and each chat row starts with a bar in the profile's
color; RET on a header, or TAB anywhere in its section, hides or shows its chats.
A muted profile shows its name in gray with "(muted)" after it.
When a profile is not connected, its header ends with how it is, as core says:
Updating…, Connecting… or Not connected; connected, it says nothing.
When `n`, `i` or `j` ask for the profile, RET on the empty answer takes the one on the line.

`m`, `e`, `p`, `r` and `l` act on all marked chats, or without marks on the chats
in the active region, else on the chat on the line. When all of them are
muted, archived or pinned, they are unmuted, unarchived or unpinned;
otherwise all get muted, archived or pinned. `r` marks them all read when one
has new messages, else all unread. `l` asks once for all: leave the groups among
them, leave them and delete all, or cancel. Marks stay until `U` or until the chats leave the list.
The chat list shows the names in the chat's color, and in a graphical Emacs
the chat's image, or its letter on its color, one line high in front of it;
`arcanechat-list-avatars` set to nil leaves the images out.

The proxies are the lines of `proxy_url`, the first the one in use when
`proxy_enabled` is 1, marked `*` with how the profile is connected beside it
(Connected, Updating…, Connecting…, Not connected); the list shows their kind,
host and port and their name, never a password. Using or adding one goes through
core as a proxy link does; after each change the profile's connection restarts,
so that it goes through the proxy, or not, right away.

The configuration table lists every key core knows (from `sys.config_keys`) with its
value. Passwords, tokens and the proxy URL show as `********` until `v`, and are asked
for without echo; an empty value unsets a key, after asking.

The contact list is laid out the same way: with several profiles, a header for each
with its image, name and "N contacts", over its contacts, each with its image or
letter and a bar in the profile's color; RET on a header or TAB hides or shows them.
In the contact list, and in every other list of contacts (the members in a chat's profile, those to add,
who reacted or read), `E` shows how messages with the contact on the line are encrypted
(fingerprints and relays; addresses show as their relay only), `i` shows the
contact's profile (also without a chat with it), `b` blocks the contact on the line after asking, or unblocks it,
and `B` shows only the blocked contacts, or the others again;
`q` ends a search or the blocked ones, and with all shown closes the list.
| /         | only chats matching a search, empty for all    |
| q         | end a search, the unread or the archived chats; with all chats shown, hide the list |
| C-c /     | the messages of all chats of all profiles matching a search; RET goes to one; with `C-u` only those of the profile of the line |
| a         | accept the contact request on the line |
| j         | open an invite link                    |
| i         | the invite QR code of the profile on the line; there `w` copies the link, `q` closes it |
| I         | the invite QR code of the group or channel on the line, as `i` |
| v         | the profile of the chat on the line, as `C-c C-n` in the chat |
| C-c C-SPC | go to the chat with new messages       |

In a chat:

| Key        | Does                                                  |
|------------|-------------------------------------------------------|
| RET        | send the input; on a message with a file, open it; on a quote, go to the quoted message; on an info message, open the app it comes from or go to the message it is about |
| C-RET      | send the input; above it, go to the input             |
| S-RET      | new line in the input (M-RET too, as a terminal cannot tell S-RET from RET) |
| C-c C-r    | reply to the message at point, quoting it             |
| C-c M-r    | reply privately: open the chat with the sender, quoting the message |
| C-c C-u    | cancel the reply                                      |
| C-c C-a    | attach a file, asked first how: `f` as a file, sent as it is, `i` as an image, which core makes smaller, `s` as a sticker; RET sends it with the input text; a file dropped into the chat from a file manager waits the same way as a file, several dropped at once are sent right away after asking |
| C-c M-a    | attach a contact: pick one, its vCard waits above the prompt as the contact |
| C-c M-v    | record a voice message in a small window; Pause and Resume there, Send sends it, Cancel does not |
| C-c M-p    | take a photo with the camera in a window: Take Photo, then Attach puts it above the prompt as an image, or Retake |
| C-c M-y    | attach the image on the clipboard, a screenshot or an image copied from a web page |
| C-c C-e    | react to the message at point; empty takes it back    |
| C-c M-e    | who reacted to the message at point, with what; RET opens the chat with one |
| C-c M-s    | who read my message at point, and when, the first reader first |
| C-c M-i    | what core knows of the message at point: sent, received, state, ids, the relays it passed |
| C-c M-l    | the map of this chat, `arcanechat-open-map`: right click on a place sends it with a label |
| C-c M-x    | the app store, `arcanechat-webxdc-store`: RET puts an app into this chat's draft, `i` shows all about it, `/` searches |
| C-c M-n    | a new group or channel like this one (as N in the chat list); a channel's subscribers come by its invite link |
| C-c M-m    | the media of this chat: images, stickers, videos, audio, apps or files, asked with one key |
| C-c C-w    | edit my message at point                              |
| C-c C-k    | delete the message at point; with C-u for everyone; in the input, clear the text, reply and file being written |
| C-c C-o    | open the file of the message at point (RET on it too) |
| C-c C-z    | run the app (webxdc) at point in its window (RET on it too) |
| C-c M-c    | call: video or audio, in a window of its own; RET on a ringing call answers it |
| C-c C-s    | save the file of the message at point                 |
| C-c C-x    | open the file of the message at point in its app      |
| C-c C-d    | download a message not downloaded yet                 |
| C-c C-p    | show older messages                                   |
| C-c C-y    | accept the contact request                            |
| C-c C-v    | change the name, description or disappearing messages of this chat; in a one-to-one chat the name is my alias for the contact, empty removes it |
| C-c C-q    | leave this group, or delete this chat                 |
| C-c C-t    | pin the message at point, or unpin it                 |
| C-c M-t    | attach the text last copied (clipboard or kill ring) as the file paste.txt |
| C-c M-w    | copy the text of the message at point, or of those in the region, to the kill ring |
| C-c M-W    | copy the image of the message at point to the clipboard, to paste into other programs and web pages; Emacs offers it itself in a graphical frame, else it needs `wl-copy` or `xclip` |
| C-c C-f    | forward the message at point, or those in the region, to a chat of any profile |
| C-c M-f    | share the message at point: its text and file become the draft of a chat of any profile |
| C-c M-h    | show the full message at point, from its HTML part, as its `[Show Full Message]` button does |
| C-c C-m    | mark the message at point, or unmark it; with C-u unmark all |
| C-c C-/    | the messages of this chat matching a search, oldest first; RET goes to one, / searches again |
| C-c C-j    | go to the pinned message in the banner, which then shows the next older one |
| C-c M-o    | open the file of the pinned message the banner shows, as RET would; an app runs |
| C-c C-b    | the pinned messages as in the chat, oldest first; RET goes to one |
| C-c C-n    | the profile of this chat: image, name, description, then the members; for a one-to-one chat the contact's profile |
| C-c C-SPC  | go to the chat with new messages                      |

The line over a chat shows its name, with `[auto-delete: 2 hours]` after it when
its messages disappear (so does the name in its profile), and under it what ArcaneChat says there:
"N members" for a group, "Channel" or "N subscribers" for a channel,
and for a one-to-one chat when the contact was seen, or "bot", never the address;
for groups and channels the description follows, as in "3 members | the description",
cut with `…` to fit the window.
In a graphical Emacs with SVG support it is drawn two lines high,
with the chat's image in front as a square, or for a chat without one,
its first letter in white on the chat's color; in a terminal it is one line.

Pinned messages show in a banner under the name, like `1/4 | the plan`,
1 being the most recently pinned. The text is core's summary; an image or an app has its
thumbnail or icon in front, as big as a contact's image, and no type or "Forwarded"
in its text. A click on it, or `C-c C-j`, goes to that message,
and the banner then shows the next older one.
The name sits on the tab line to leave the header line for the banner,
so in chat buffers it takes the place of `tab-line-mode` tabs.

An app (webxdc) shows as a card drawn two lines high like the header: its icon,
its name in bold, and under it, smaller and gray, the summary the app gives,
like "3 votes", or "App". In a terminal it is the two lines of text.
When the app names the document it holds, the name reads `Shopping - Checklist`,
there, in the media list and in the title of the app's window.

RET on an app (or `C-c C-z`) runs it in a window of its own, and again brings that
window to the front. It needs Python with PySide6, the Qt for Python with its web
engine: `pip install PySide6` (about 200 MB to download, 670 MB installed), or have
`uv`, which fetches it the first time; `arcanechat-python` names another Python.
The app is a sandboxed web page, the same on Linux, Windows and macOS: it sees only
its own files under a `webxdc:` address, every other request is blocked (by the web
engine and by a Content-Security-Policy), and WebRTC, which could reach the
internet past both, is taken out of the page and every frame it makes.
The webxdc API (`sendUpdate`, `setUpdateListener`, `sendToChat`, `importFiles`,
`joinRealtimeChannel`, `selfAddr`, `selfName`) goes through Emacs to core, so updates
reach the chat and come back from the others; `sendToChat` offers the chats as sharing
does, and puts what the app sends into the draft of the one chosen; `s` there saves the
app's file instead.
Its files come from `webxdc://app/` as from a web server, so module scripts and
`fetch()` work, as for WebAssembly. What the app logs goes to `*arcanechat-log*`.
Each app's window has the app's icon and a name of its own, so the task bar shows the
apps apart (WM_CLASS `arcanechat-NAME` on X11, the same app id on Wayland, where some
desktops show an icon only for an app id that has a .desktop file).

The app store (`C-c M-x`) lists the apps of `arcanechat-webxdc-store`
(https://apps.testrun.org/xdcget-lock.json): each with its icon, name and the first
line of its description drawn as in a chat, then its author and category. Its index,
icons and apps come through core, which caches them. RET downloads the app on the
line and puts it into the draft of the chat, `i` shows its description, version,
date, size and source, `/` searches, `g` loads the index again. A card is drawn over
its text, as in a chat, so `C-s` finds an app by its name or the first line of its
description.

The map (`C-c M-l`) is the maps app of https://github.com/deltachat/maps
(MPL-2.0), commit a1d6d76, shipped as `maps.xdc` next to arcanechat.el and handed to core as its webxdc integration,
so it shows the locations shared in the chat; a place picked on it (right click,
a label, Send) goes to the chat as a location message. Unlike any other app it
gets the internet, for the OpenStreetMap tiles, since core marks it so.
`L` in the chat list opens the map of the whole profile. A profile has one map,
which core tells what chat it shows, so opened for another chat it starts again.

A message with an HTML part, like a mail or a text too long for one message,
has a `[Show Full Message]` button under it; it, or `C-c M-h` on the message, shows
that HTML in a window of the same Python with PySide6, more closed than an app's:
a static page with its styles and its own images, no scripts, nothing from the
internet, nothing kept. A link clicked there opens in the browser, after asking.

A photo (`C-c M-p`) is taken by the same Python with PySide6, from the default camera,
in a window showing what the camera sees: Take Photo shows the picture, Retake goes
back to the camera, Attach puts it above the prompt to go as an image, which core
makes smaller, with the text typed; Cancel or closing the window keeps nothing.

A voice message (`C-c M-v`) is recorded by the same Python with PySide6, from the
default microphone, as AAC in an .m4a file, which every Delta Chat client plays; the small
window shows how long it runs, Pause leaves out what comes until Resume, Send sends it (answering the message being replied
to, if any), Cancel or closing the window throws it away.

`C-c M-c` in a chat calls its contact, with the camera or audio only, in a window of
the same kind, running the calls web app of Delta Chat (`arcanechat-call.html`, v0.12.1), the
same screens other clients show. An incoming call in a chat and a profile that are
not muted opens its window, ringing, to answer or decline; `arcanechat-call-windows`
set to nil leaves that to RET on the call message, which answers a ringing call.
An incoming call rings in its window, with the sound file `arcanechat-ringtone`
names, looped, or else, and when that file cannot be played, with a tone
(440 and 480 Hz, 2 seconds on, 4 off); a click or a key in the window, answering,
declining or the window going stops it. The window ends the call when it is closed, and closes when the other side hangs up
or the call is answered on another device. The camera and the microphone are the
only permissions the call window gets.
The media of a chat (`C-c M-m`), the newest first, are, for images (with GIFs) and stickers, each in a list of its own, square thumbnails as many on a
line as fit (`arcanechat-thumbnail-size`, 120 pixels), for apps their cards with the
time sent at the right edge of the window, name and summary cut with "…" to fit, and
for videos, audio and files the name and size of each, with the time sent at the end
of the line, in a column. When the window gets wider or narrower, the list is drawn
anew for it. Gray headings group them by when they were sent: Today, Yesterday, Last week (the 7 days before today),
This month, Last month, then by month, like August, 2026. RET opens one, a video or
audio in its application (in the chat too), or runs an app; `C-c C-x` opens it in its application, `j` goes to its message in the chat,
`n` and `p` to the next and previous. The thumbnails are made once, small square
files in `thumbnails` in `arcanechat-config-dir`, by the Python with PySide6 the apps
use; a gray square stands in until its thumbnail is made, the newest first, and
the newest 300 show before core has the others ready. Without that Python, or with
`arcanechat-thumbnails` set to nil, each thumbnail is drawn from the whole image,
which is slow for many big photos. The image at point has a blue frame, an app or
file at point its line highlighted, and those in the region are tinted blue;
`s` (or `C-c C-s`) saves the file at point or those in the region, into a directory
for several, `d` (or `C-c C-k`) deletes their messages, for everyone with `C-u`,
and `w` (or `C-c M-W`) copies the image at point to the clipboard, as in a chat.

A shared contact (vCard) shows with its picture, or its first letter on its color,
its name, and a `[Start Chat]` button that adds the contact and opens the chat.

Leaving asks with one key: `l` leave, `d` leave & delete, `c` cancel;
a chat that cannot be left, like a one-to-one chat, offers only delete and cancel.

The profile of a chat (`C-c C-n`) shows on top its image, five lines high
(or its first letter on its color), its name and the subtitle as over the chat;
the cursor goes there too, and RET on the image opens its file as RET on an image
in a chat does. Under it come the description of a group or channel, and then:

- for a group or your own channel, its members, each with its image or letter:
  RET opens the chat with one, `i` shows one's profile, `d` removes one, or those in the region but you, after asking, `E` shows how
  messages with one are encrypted (elsewhere in the profile, those of the chat),
  and `a` opens the contacts not in the chat yet:
  `m` marks one, `u` unmarks it, and RET adds the marked ones, or the one at point;
- for a one-to-one chat, the profile is the contact's, as `i` in a list of contacts
  shows it, whether or not there is a chat with the contact: the contact's image,
  name, when last seen and bio, then the chats in common, as in the chat list;
  RET opens one, `i` shows its profile.

Elsewhere in a profile, `E` shows how its messages are encrypted: the contact's
fingerprints and relays, or in a group or channel its members'.
`I` shows the invite QR code of a group or channel, as `I` in the chat list,
`g` loads the profile again, and `q` closes it.

A contact request shows above the prompt as `Contact Request [Accept] [Block]`,
or `[Delete]` for a group; `C-c C-y` accepts too.
A reply shows above the prompt as the quoted message with a `[Discard]` button
(or `C-c C-u`), and a waiting file under it.
In a graphical Emacs, `C-y` in a chat attaches the image on the clipboard when the
clipboard holds an image and no text, as after a screenshot; with text it pastes the
text as ever. `C-c M-y` always takes the image, for an image copied together with text,
and on Emacs 29 and later `M-x yank-media` does the same. A pasted image goes as an
image, which core makes smaller.
A line under the messages sets off what is being written, and the reply, the file
and a contact request above the prompt stand on a background of their own
(the faces `arcanechat-separator` and `arcanechat-draft`).
An attached file waits above the prompt, an image with a small preview,
until RET sends it with the text; its `[Discard]` button takes it back.
A reply or a file goes into the chat's draft in core at once, with what is typed,
and shows above the prompt as core has it: the quote as core sums the message up,
the file as core's copy, an app as an app.
Closing a chat keeps what was typed, the file and the reply as the chat's draft in core,
as other Delta Chat clients do, and opening the chat brings them back;
stopping ArcaneChat or Emacs keeps the drafts of the open chats too.

`C-c C-f` opens the chat list of all profiles as for forwarding: chats that cannot
be written to, like the device chat, contact requests and groups left, are not in it.
RET on a chat forwards there and opens it, `/` searches, TAB hides a profile, `q` cancels;
`s` saves the files instead (into a directory for several), and so it does when sharing.
A forwarded message shows "Forwarded" over its text.

`C-c C-k` (delete, with C-u for everyone), `C-c C-f` (forward) and `C-c C-s` (save)
act on the marked messages, or without marks on those in the active region,
else on the message at point. Saving several asks for a directory and copies
their files in under their names, numbering a name taken twice.

A quote in a message is a link: RET or a click on it goes to the quoted message,
loading older ones if needed, or opens the chat it is in; the reply above the
prompt leads there too.

Buttons are drawn as Customize draws its own, with the face `custom-button`, in a
graphical Emacs; in a terminal they show in brackets, as written here.
Reactions show as buttons like `[👍 1] [😂 2]`: RET or a click reacts the same,
and on my own reaction, in bold, takes it back.

Outgoing messages end in `…` while sending, `✓` once delivered,
`✓✓` once read, and `✗` when they failed, where RET or a click shows why; in groups and channels `✓✓ 4` says
how many have read it. Reactions show on a line of their own under the message.
Names and message text show in the color core gives each contact, as in other
Delta Chat clients, and a quote in the color of its author;
`arcanechat-color-text` set to nil keeps the text in the default color.
Chats with new messages not on screen show in the mode line as `dc[Alice:2]`.

A message arriving in a chat that is not on screen, or while Emacs has no focus,
shows a desktop notification, "Alice" or "Alice in Trip", with the chat's image.
Further messages update it, "… (3 new)", a click on it opens the chat,
and it goes away once the chat was seen. Muted chats and muted profiles stay silent.
Undo (`C-/`) takes back what was typed in the input, never the messages that
came, changed or went meanwhile.
Messages and reactions arriving in a chat on screen, while Emacs has the focus,
count as seen at once, also on the profile's other devices, which then drop
their notifications of them.
It needs a notification service on D-Bus, as desktops have; without one,
the message shows in the echo area. `arcanechat-notify` set to nil turns it off,
`arcanechat-notify-sound` asks for a sound, like "message-new-instant",
and `arcanechat-incoming-message-functions` runs for every arriving message.
`C-c C-x` uses `xdg-open` (on macOS `open`, on Windows the shell),
`arcanechat-external-open-command` changes it.
`arcanechat-enter-sends` set to nil makes RET in the input a new line,
so that only C-RET sends.
Images in messages are at most `arcanechat-image-max-width` (320) by
`arcanechat-image-max-height` (250) pixels, shown without a file button: a click on
one, or RET on its message, opens it. In a terminal the file button stands in.
`M-x customize-group RET arcanechat` lists all options.


## How it works

`deltachat-rpc-server` speaks JSON-RPC 2.0 on stdin and stdout, one object per line.
`arcanechat-call` sends a request with a callback, `arcanechat-call-sync` waits for the answer;
they are in `arcanechat-rpc.el`, which knows nothing of chats or buffers.
One `get_next_event_batch` request is always waiting. Events only note what changed;
50 ms after a burst of them, one batch of requests fetches the changed messages,
and their answers update the buffers as they come, so Emacs never waits for the
server while messages arrive and typing stays responsive.
The chat list loads again only while it is on screen, or when it shows next.
The server's stderr goes to the buffer ` *arcanechat-stderr*`, notes to `*arcanechat-log*`.


## Development

Work in a clone loaded as in "Ways to install" (the `load-path` way), and bring a
change into the running Emacs as "Updating" says. `make compile` byte-compiles
`arcanechat.el` and its parts, each on its own, with every warning an error, as CI does.

### Building the package

    make package                 # arcanechat-VERSION.tar
    make package-test            # installs that .tar into an empty package directory

`make package` takes the version from the `;; Version:` line of `arcanechat.el`
and makes `arcanechat-VERSION.tar`, a package `M-x package-install-file` installs
on any Emacs from 28.1 on: `arcanechat.el` and its parts, the files that come with them
(`arcanechat-webview.py`, `arcanechat-qt.py`, `arcanechat-call.html`, `maps.xdc`), `README.md`, and the
`arcanechat-pkg.el` package.el needs, written from the version and the header.
`make package-test` installs it into an empty package directory and checks that
the four files came along; CI runs it on every Emacs version.
For a release, raise the `;; Version:` line, then run both and hand out the .tar.
`make clean` removes it again, with the compiled files.

### Tests

    make test                    # unit tests, no server needed
    make e2e RPC_SERVER=/path/to/deltachat-rpc-server RELAY=_cm2.localchat RELAY2=_cm3.localchat \
             ARCANECHAT_PYTHON=/path/to/python-with-PySide6

`.github/workflows/ci.yml` runs both on GitHub for Emacs 28.1, 29.4, 30.2 and 31.1,
the end-to-end tests against ci-chatmail.testrun.org (or the repository variable
`ARCANECHAT_TEST_RELAY`) with deltachat-rpc-server and PySide6 from PyPI; the tests
of a second relay and of desktop notifications are left out there.

The end-to-end tests make two fresh profiles on the relay and let them chat
through the buffers: messages both ways, delivery and read marks, quoted replies,
reactions, files, edits, deletion for everyone and the chat list,
and that a locked accounts directory gives a clear error.
`RELAY` can be any chatmail relay, `ci-chatmail.testrun.org` for example.
`RELAY2` is a second relay for adding and removing relays; without it, that part is skipped.
`ARCANECHAT_PYTHON` runs the test app headless (Qt's offscreen platform): it must reach
core through the API, and find the internet closed to fetch, images and WebRTC,
also from frames it makes; and Alice calls Bob, both in such windows with a fake
camera and microphone, until they connect. Without it, those tests are skipped.
The end-to-end tests keep notifications off, so that none reach your desktop.

    make notify EMACS_GUI=/path/to/graphical/emacs RPC_SERVER=… RELAY=…

checks notifications through a D-Bus session of its own (`dbus-run-session`),
with `test/notify-service.el` standing in for the desktop's notification service:
the notification for a message must arrive, a click on it must open the chat,
and seeing the chat must close it. It needs a graphical Emacs on a `DISPLAY`;
batch Emacs 28 and 29 cannot wait for D-Bus answers.
