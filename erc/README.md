# ERC modules

Requires Emacs 31.1 or newer. Add this directory to `load-path` before
loading a module. Loading files and setting options do not enable modules.
Enable them with their mode commands, or list them in `erc-modules` so ERC
enables them during setup.

```elisp
(add-to-list 'load-path "/path/to/zr-elisp/erc")
(require 'zr-erc-reply)
(erc-zr-reply-mode 1)
```

Alternatively, configure ERC's module list before connecting:

```elisp
(require 'zr-erc-reply)
(add-to-list 'erc-modules 'zr-reply)
```

The other global module names are `zr-stitch`, `zr-completion`, `zr-link`,
`zr-media`, `zr-notifications` and `zr-views`.
After changing `erc-modules` in an existing session, run
`M-x erc-update-modules` to enable listed global modules. If they are already
enabled through this list or earlier configuration, changing rules takes
effect without another mode call. `zr-display` is buffer-local: add it
to `erc-modules` before connecting, or run `M-x erc-zr-display-mode`
in an existing conversation. `zr-multiline` is also buffer-local.
`erc-update-modules` skips local modules.

`zr-erc-reply` implements the IRCv3 `+reply` tag. Put point on a message
and run `M-x zr-erc-reply` to send the current draft as a reply. Replies
are marked in the right fringe, or with `↪` at the end of the first line
when the right fringe is hidden. Pause on a reply to highlight the original
in the current window or see its excerpt if it is offscreen.
Run `M-x zr-erc-reply-jump` anywhere in the reply to visit the original.

With an active region, `zr-erc-reply` prefixes each selected line with `> `
and appends this Markdown blockquote after the draft. An empty draft can
send just the quote. Set `zr-erc-reply-region-quote` to a placeholder string
to replace every literal occurrence in the input instead; place it on its
own line. If the placeholder is absent, the quote is appended. Set the
option to `nil` to disable region quoting, or to `append` for the default.
Without an active region, the draft is sent as written. A failed or cancelled
send restores the original draft, including any placeholder.

```elisp
(setq zr-erc-reply-region-quote "{{quote}}")
;; Input: "My reply\n{{quote}}"; selected text: "original message"
;; Sends: "My reply\n> original message"
```

`zr-erc-reply-context-when-offscreen` defaults to `t` for the echo area.
Set it to `overlay` to show a temporary excerpt at the top of the selected
window, or to `nil` to turn off offscreen excerpts.

```elisp
(setq zr-erc-reply-context-when-offscreen 'overlay)
```

From the repository root:

```sh
make test TEST_FILE=erc/test/zr-erc-reply-test.el
make check-parens byte-compile FILE=erc/zr-erc-reply.el
```

The reply test also exercises two ERC clients on an isolated local Ergo
when `ZR_ERC_REPLY_TEST_PORT` names its listening port. The integration test
also sends a Unicode `RELAYMSG`: configure the isolated Ergo with
`server.casemapping: permissive` and `server.relaymsg.available-to-chanops: true`.

## Message views

`zr-erc-views` provides three message streams, inspired by Ement's mentions
and notifications buffers. All three use a read-only `*ERC Views*` buffer
in `zr-erc-views-mode`. Opening the view preserves the selected window
and editing point:

| View | Messages |
| --- | --- |
| Mentions | Incoming messages mentioning your current nickname, using ERC's word boundaries. |
| Notifications | Incoming messages in open channels and queries, like Ement's default log for open rooms. |
| Rules | Messages matching `zr-erc-views-rules`, including multiple senders and channels. |

This notification stream is a message log, independent of desktop alerts
and `zr-notifications` rules. It does not send system notifications.
Own messages and marked history playback are excluded from mentions and
notifications; they remain available in the rules view.
Server joins, parts and other protocol status lines are not collected.

```elisp
(require 'zr-erc-views)
(erc-zr-views-mode 1)              ; Start collecting before messages arrive.
;; Or add zr-views to erc-modules before connecting.

(zr-erc-views)                    ; Toggle the right side window, initially rules.
```

`zr-erc-views-default-view` selects the initial view and
defaults to `rules`. Set it to `mentions` or `notifications` to choose
another default. Explicit view arguments and prefix selection take
precedence.

`zr-erc-views-message-max-length` defaults to 300 characters per message
body in the view buffer, including an ellipsis when shortened. The limit
applies after IRC styling and `zr-display` formatting; it excludes the
metadata header. Nil displays the complete body; zero hides the body.
Truncation affects display only: rules, mentions, retained history and
original-message navigation keep the full message. Change the option and
press `g` to update retained previews.

```elisp
(setq zr-erc-views-default-view 'rules
      zr-erc-views-message-max-length 300) ; Set to nil for unlimited bodies.
```

In the message area, `n`/`p` move down/up, `m` selects mentions, `N`
notifications and `r` rules. `g` refreshes after changing rules.
`RET` outside a link or clicking a message header visits its original ERC
text. If ERC has truncated
the original or its buffer has been killed, navigation reports that the
original is unavailable. Messages show their time, network/server,
channel, sender and body, retaining explicit newlines and IRC text styles.
Messages follow one another without added blank lines; an empty body shows
only its metadata header.
Readers at the end follow new messages; readers elsewhere keep their place.

The view buffer shows read-only messages while you work in another buffer.
It has no input, send or reply commands. Message and link navigation remain
available if you explicitly select its window.

While `erc-zr-views-mode` is enabled, it remaps `erc-track-switch-buffer`
in `erc-track-minor-mode-map` to `zr-erc-track-switch-buffer`. Disabling the
module removes that remap and restores ERC's original command. Enable
`erc-track-minor-mode` to use its usual global `C-c C-SPC` binding:

| Invocation | Behavior |
| --- | --- |
| `C-c C-SPC` | Switch active ERC buffers, exactly as `erc-track-switch-buffer`. |
| `C-u C-c C-SPC` | Compose for the latest message's channel or query. |
| `C-2 C-c C-SPC` | Compose for the second-latest message's channel or query. |

Positive numeric prefixes count messages backwards in the ERC view
buffer, including its buffer-local rules. Without an ERC view buffer,
the default filter is used. The command reads text in the minibuffer
without selecting the view or source conversation. The prompt identifies
only the original server and channel.

The captured message is highlighted in the view throughout editing;
refreshes keep the highlight on that same message.
`zr-erc-views-scroll-to-selection` defaults to `t` and scrolls the view
to the highlight. Set it to `nil` to preserve the reading position.

If the highlight is offscreen, `zr-erc-views-context-when-offscreen`
controls the summary: `t` (the default) displays it in the minibuffer,
`overlay` displays it at the top of the window from which input started,
and `nil` hides it. No summary is shown while any part of the
highlighted message is visible. Context updates as input is edited and
the view refreshes.

Completing or cancelling input clears the highlight, summary and
temporary input hook. If pruning or filtering removes the message, the
highlight disappears and offscreen context can still describe the
captured target without selecting another message.

```elisp
(setq zr-erc-views-scroll-to-selection nil
      zr-erc-views-context-when-offscreen 'overlay)
```

`RET` sends normally through ERC's input processing; `M-RET` sends
directly as a reply to the selected message. Replies require
`erc-zr-reply-mode`, acknowledged message-tags and a server message ID,
as in ordinary ERC buffers. Missing reply support or a message ID is
reported in the minibuffer while retaining your input. Normal sends
preserve ERC slash-command processing; reply text is literal, including
leading slashes.

The source connection, conversation and reply ID are captured when the
command starts. New arrivals, filtering or history pruning during
editing cannot redirect the send or reply. Sending requires no
confirmation; closed connections or changed targets are rejected. The
source ERC draft and its editing point are preserved. Cancel with `C-g`;
minibuffer history is available on the next invocation. Messages sent
from ordinary ERC buffers continue to be collected for the rules view.

The view buffer wraps visually to its window width, including narrow side
windows.
Resizing a window changes wrapping without inserting newlines
or copying the source conversation's filled line breaks.

When `erc-zr-display-mode` is enabled in a source channel or query, its
current `zr-erc-display-rules` also format that conversation's messages in
all views. Nickname replacement, repeated body replacements, hidden text,
rule ordering, overlaps and `:break` follow the same rules as chat display.
Sender and tag sources can rename the nickname; body and rendered sources
can replace or hide body text. Rendered matches use the original ERC message
and are mapped onto the unfilled view body, excluding trailing timestamps.
Mentions and view-rule selectors continue to use the original message.

Changing source rules and running `M-x zr-erc-display-refresh` updates
existing views; enabling or disabling the source display mode also refreshes
them. `g` in a view applies the current source settings. The two libraries
can be loaded independently and enabled in either order. Formatting runs in
the live source conversation through `zr-erc-views-format-functions`.

The views retain native ERC URL buttons and `zr-link` actions from source
messages. Enable `erc-button-mode` for native URLs and `erc-zr-link-mode`
for file, ERC command, Org and tag-derived links before messages arrive.
`RET` or clicking a link activates it.
Display replacements can change a link's label while keeping its original
target. A link cut by the preview length limit is not made into a link button.

`M-x zr-erc-link-open` works in the view buffer with its usual behavior:
activate the link at point or the nearest allowed one before point; with
a region or prefix argument, fetch file links in that range. Actions and
file requests use each button's original ERC buffer and captured rule
settings. Command links require their original connection and channel.
The source's current `zr-erc-link-open-callbacks` controls single-link
opening, unless explicitly overridden with a buffer-local value in the view.
Receiving or refreshing messages never opens or fetches their links.

`M-x zr-erc-views` toggles the display like `speedbar`, enabling collection
when first opened. Hiding keeps the buffer and continues collecting messages;
reopening restores the last selected stream at its latest messages. A prefix
argument prompts for a stream and always shows it, as do explicit view
arguments and the `zr-erc-views-mentions`, `zr-erc-views-notifications` and
`zr-erc-views-rules` commands. The buffer uses `special-mode`: `m`, `N`
and `r` select mentions, notifications and rules, `g` refreshes, and `q`
closes its window. Message headers are buttons that visit the original
conversation; links retain their original actions.

`zr-erc-views-display` chooses the display style:

| Value | Display |
| --- | --- |
| `side-window` (default) | Side window, on the right by default. |
| `frame` | Separate frame, reused on subsequent invocations. |
| `buffer` | Ordinary window selected by `display-buffer`. |

Like a Speedbar window, the side window survives `C-x 1` and `C-x o`
skips it. These properties also survive `window-toggle-side-windows`.
Select the window explicitly to browse its messages or use its buttons.

`zr-erc-views-side` can be `right`, `left`, `top` or `bottom`.
`zr-erc-views-width` defaults to 40 columns for left/right side windows;
`zr-erc-views-height` defaults to 0.3 of the frame height for top/bottom
side windows. Integers specify columns or lines; floats specify frame
fractions. `zr-erc-views-frame-parameters` configures newly created frames
and defaults to `((width . 60) (height . 30))`. All styles respect
`display-buffer-alist` and preserve the selected window.

```elisp
(setq zr-erc-views-display 'side-window
      zr-erc-views-side 'right
      zr-erc-views-width 40)
;; Alternatives:
;; (setq zr-erc-views-display 'frame)
;; (setq zr-erc-views-display 'buffer)
```

Disabling `erc-zr-views-mode` removes collection hooks and releases history
and source markers. An existing view buffer stays open and shows that
collection is disabled. Loading the library alone does not enable the
module or create a buffer, window or frame.

Rules use the same `:selector` as other zr-erc modules. Conditions within
a selector must all match; separate rules allow different sender/channel
combinations. String fields are case-sensitive Emacs regexps, and tags use
the common canonical names. For example:

```elisp
(setq zr-erc-views-rules
      '((:selector (:sender "\\`noisy-bot\\'") :include nil :break t)
        (:selector (:target "\\`#\\(?:emacs\\|catcat\\)\\'"
                    :sender "\\`\\(?:alice\\|张三-[0-9]+/onebot\\)\\'"))
        (:selector (:target "\\`#announcements\\'"))
        (:selector (:tags (("+kind" . "\\`urgent\\'"))))))
```

A message starts excluded. Matching rules set `:include` (default `t`),
later matches override it, and `:break t` stops processing. Nil rules
select nothing. Changing rules and refreshing re-filters retained messages.
`:sender`, `:body` and `:tags` describe the original message; `:rendered`
is ERC's formatted message at insertion time.

The shared history retains the latest `zr-erc-views-limit` messages
(default 500) across all conversations. Collection starts on enable and
does not import earlier buffer contents. Each message retains its actual
source buffer and connection, so equally named channels on different
connections route sends and replies independently.
History batch tracking is per connection and supports nested `chathistory`
and `znc.in/playback` batches; suppression requires server batch markers.

`zr-erc-views-mention-functions` and
`zr-erc-views-notification-functions` customize classification at arrival.
Each predicate receives the common message context in the source ERC
buffer, with additional `:own`, `:private` and `:visible` keys; any non-nil
result selects the message. For a narrower notification stream:

```elisp
(setq zr-erc-views-notification-functions
      '(zr-erc-views-mention-p zr-erc-views-private-p zr-erc-views-unseen-p))
```

These predicates also support buffer-local settings. Own messages and
history are excluded before predicates run. Predicate changes affect
future messages; rule changes also affect retained messages.

```sh
make test TEST_FILE=erc/test/zr-erc-views-test.el
make check-parens byte-compile FILE=erc/zr-erc-views.el
```

## Notifications

`zr-notifications` extends ERC's native `match` and `notifications` modules.
It recognizes senders such as `张三-123/onebot` on messages tagged with
`relaymsg`, and suppresses notifications for history playback and your own
echoed messages.
The default `zr-erc-message-tag-receive-remap` maps `draft/relaymsg` to
`relaymsg`; tag selectors use the canonical name. Native mention/query
detection and skip predicates remain in use. Channel messages without a
mention do not start notifying merely because a rule sets `:notify t`.

`zr-erc-notifications-skip-callbacks` controls which button callbacks exclude
nickname mentions from channel notifications. Its defaults are:

```elisp
'(browse-url-button-open-url
  zr-erc-link--file-callback
  zr-erc-link--command-callback
  zr-erc-link--org-callback)
```

Only messages whose nickname matches all fall inside excluded buttons are
suppressed. For example, if your nick is `me`,
`https://bridge.me.example/forward.md` does not notify, while
`me: https://bridge.me.example/forward.md` still does. Nickname buttons are
not excluded. Remove a callback to allow that type's mentions, or use
`(setq-local zr-erc-notifications-skip-callbacks nil)` to disable this filter
in one buffer. Private messages keep their native notification behavior.

Native URLs are also recognized with `browse-url-button-regexp` when ERC's
button module is disabled. Enabled `erc-zr-link-mode` supplies its accepted
rule ranges before notifications run, respecting selectors, rule order,
overlaps and rewritten action targets. These typed ranges take precedence
over native URL detection, so allowing file callbacks also allows file URLs.
Rules run against message text before filling; tag-only links have no body
ranges to exclude. Recognition never activates a link. Nickname matching
keeps ERC's syntax table, and nickname highlighting is unchanged.

Enable all three in an existing session:

```elisp
(require 'zr-erc-notifications)
(erc-match-mode 1)
(erc-notifications-mode 1)
(erc-zr-notifications-mode 1)
```

Alternatively, require the file and add `match`, `notifications` and
`zr-notifications` to `erc-modules` before connecting.

The module requests IRCv3 `batch` before login so Ergo marks automatic
playback from the first connection. Messages in `chathistory` and
`znc.in/playback` batches, including nested multiline batches, stay visible
without sending notifications. Interleaved live messages still notify.
Batch state is separate for each connection and clears on disconnect.
Enabling the module on an existing connection requests `batch` immediately;
disabling it leaves the shared capability available to other modules.
Servers must support history batch markers for playback suppression.

When `erc-zr-display-mode` is enabled in a conversation, notifications use
that buffer's `zr-erc-display-rules` for both nicknames and bodies. Sender,
body and tag sources can rename the nickname; body and rendered sources can
replace or hide text. Repeated matches, overlapping ranges and `:break`
follow the same rules as chat display. For notifications, `rendered` is the
formatted body before notification escaping. Mention/query detection and
notification selectors still use the original message. Disabling the display
mode restores the original notification text. Both files can be loaded
independently and the modules can be enabled in either order.

`zr-erc-notifications-rules` uses the same `:selector` as other zr-erc
modules. Conditions in one selector must all match; string fields use
case-sensitive Emacs regexps. Selectors can combine `:target` (channel or
query), `:sender` (nickname), `:network`, `:server`, `:body`, `:rendered`, and
`:tags`. Sender, body and tags come from the original IRC message, before
display replacements; `:rendered` is the formatted notification body. Rules
without a selector match every notification. Later matching rules override
only fields they explicitly specify; `:break t` stops after a matching rule.
The rules also support `setq-local` in a conversation buffer.

```elisp
(setq zr-erc-notifications-rules
      '((:urgency normal)
        (:selector (:target "\\`#quiet\\'") :urgency low)
        (:selector (:target "\\`#catcat\\'" :sender "-1111111111/onebot\\'")
         :urgency critical)
        (:selector (:sender "\\`noisy-bot\\'") :notify nil :break t)
        (:selector (:tags (("+kind" . "\\`urgent\\'")))
         :urgency critical :group "ERC alerts" :replaces-id nil)))
```

| Setting | Default | Override |
| --- | --- | --- |
| `:notify` | `t` | `nil` suppresses matching notifications; history, own echoes and configured callback filters still apply. |
| `:urgency` | `normal` | `low`, `normal` or `critical`; `nil` resets to `normal`. |
| `:group` | Network/server, target and urgency | A fixed Android notification category; `nil` restores the generated name. |
| `:replaces-id` | Last notification ID for this conversation buffer | A backend ID to replace, or `nil` to create a new notification each time. |

Each conversation buffer saves the ID returned by its backend, so a later
notification replaces that conversation's previous notification without
replacing another channel's. A custom `:replaces-id` bypasses this cache and
does not change the default saved ID. Integer and string IDs are supported;
backends such as OSC that return no ID cannot replace notifications.

On Android, groups appear as categories in system Settings. The generated
name is, for example, `ERC MyNetwork #catcat (critical)`. Android retains
a group's importance, so each explicit group should use one fixed urgency.
Including urgency in the default name allows a rule's priority to change
without reusing a category with a different importance. Groups and urgency
reach both ERC's direct Android API and notifications routed through
`zr-notify-mode`. Other notifications retain their own settings.

## Multiline messages

```elisp
(require 'zr-erc-multiline)
;; Enable in the current ERC channel or query buffer:
(erc-zr-multiline-mode 1)
```

Use `C-q C-j` to insert a newline in the input area, or paste several lines,
then press `RET` to send the whole message. To enable in all new ERC buffers,
require the file and add `zr-multiline` to `erc-modules` before connecting.
Existing buffers can use `M-x erc-zr-multiline-mode` without reconnecting.

The common module binds `M-RET` in `erc-mode-map` to `zr-erc-context-action`.
It only runs `zr-erc-context-action-functions`; each enabled module registers
its own handler. Multiline opens a draft editor in the input area; reply calls
`zr-erc-reply` in message history. Both modules remove their handlers when
disabled. A reply-only session can therefore use `M-RET` in history without
enabling multiline. No handler recognizes the prompt itself.
Enabled `zr-views` also binds this command on aggregate messages and delegates
their replies to the source ERC conversation.
Functions are called without arguments; returning non-nil handles the location
and stops dispatch. A handler must return nil outside the modes and locations
it handles. Custom handlers added at the default depth run before the
module handlers. The hook supports buffer-local values. To choose a different
key, customize the ERC map after loading common, for example:

```elisp
(with-eval-after-load 'zr-erc-common
  (keymap-unset erc-mode-map "M-RET")
  (keymap-set erc-mode-map "C-c C-r" #'zr-erc-context-action))
```

In the compose buffer, `C-x C-s` writes the edited draft back to the original
ERC input area. Press `RET` there to send it.
`M-x zr-erc-multiline-compose-cancel` cancels editing and retains
the original input. Repeating `M-RET` in the conversation reopens its existing editor.
If the connection, target or original input changes independently, finishing
leaves the editor open so the draft can be recovered.

The default compose method uses `org-mode`. Select the Markdown method with:

```elisp
(setq zr-erc-multiline-compose-method #'zr-erc-multiline-compose-markdown)
```

This option also supports `setq-local` in an ERC conversation. The Markdown
method uses `markdown-ts-mode` and requires the `markdown` and `markdown-inline`
tree-sitter grammars. In Emacs versions providing the command, run
`M-x markdown-ts-mode-install-parsers` to install them. An unavailable mode or
grammar leaves the original draft untouched. In an existing editor,
`M-x zr-erc-multiline-compose-markdown` and
`M-x zr-erc-multiline-compose-org` switch methods while retaining the draft's
association. Org and Markdown source are returned unchanged; neither is exported.

Compose buffers add completion providers to `completion-at-point-functions`.
Use `complete-symbol` (`C-M-i`) to complete from the original conversation's
members, channels, history and `zr-erc-completion-rules`, including insertion
templates and mention labels. The compose keymap only binds `C-x C-s`.
Other keys retain their major-mode bindings, including Org's `TAB` cycling.
Clipboard uploads (`yank-media`) and `zr-erc-media-upload-file` also work, using the
conversation's upload settings. Completed links are inserted at the position
where uploading started, even when the cursor or selected buffer has moved.
`zr-erc-media-auto-send` is ignored in compose buffers so links remain in the
draft. Wait for pending uploads or use `zr-erc-media-cancel` before finishing
or switching methods; cancelling or closing the editor cancels its uploads.

The module negotiates IRCv3 `batch` and `draft/multiline`, matching Ergo's
implementation. Sending is enabled per buffer; receiving is necessarily shared
by every buffer on the same connection. Other connections keep their own
capability state. Unsupported servers use ERC's normal sending behavior.
Disabling the last enabled buffer releases `draft/multiline`; the shared
`batch` capability remains available to other modules.

Explicit newlines, blank lines, trailing blank lines, and whitespace are retained.
Long lines split at encoded character boundaries and use
`draft/multiline-concat` so the receiver joins them without adding a newline.
The whole batch occupies one ERC send-queue entry, after any older messages.
The server's advertised `max-bytes` and `max-lines` limits are checked before
clearing prompt input; exceeding a limit leaves the input available for editing.
Ergo counts `max-lines` as wire fragments, including long-line continuations.

A slash command on the first line retains its normal ERC meaning, including
`/me`; slash-prefixed lines later in a chat message are literal text. Multiline
CTCP sending is not supported. With `zr-reply` enabled, `zr-erc-reply` also sends
multiline replies and places the reply tag on the opening batch. Incoming messages
retain the batch's message ID, timestamp and reply tags. The module does not
request `echo-message`; when it is active, batched messages appear on server echo.

Incomplete, invalid or oversized incoming batches display their original
fragments. Incoming resource limits are set in the server buffer:
`zr-erc-multiline-timeout` (30 seconds), `zr-erc-multiline-max-bytes` (65536),
`zr-erc-multiline-max-fragments` (256), and `zr-erc-multiline-max-batches` (16).

```sh
make test TEST_FILE=erc/test/zr-erc-multiline-test.el
# Against an isolated local Ergo with multiline enabled:
ZR_ERC_MULTILINE_TEST_PORT=6667 make test TEST_FILE=erc/test/zr-erc-multiline-test.el
```

## Clipped messages

```elisp
(require 'zr-erc-stitch)
(erc-zr-stitch-mode 1)
;; These options also support setq-local in an ERC buffer.
(setq zr-erc-stitch-rules
      '((:selector (:sender "bridge\\|onebot")
         :end " <clipped message>\\'"
         :start "\\`<clipped message> " :separator "")))
```

`zr-erc-stitch-rules` defaults to nil. Rules without `:selector` work for
any sender.
`:selector` optionally selects a sender, target, server, network, body, or tags.
It is evaluated by `zr-erc-selector-match-p`.
For example, `:selector (:tags (("+bridge" . "^onebot$")))` requires that tag value.
`:more-tag ("+continued" . "^1$")` can replace `:end`; `:group-tag "+group"`
prevents merging different groups from the same sender.

Fragments wait up to `zr-erc-stitch-timeout` seconds (default 5).
Interruption by another speaker, timeout, disabling the module, or exceeding
`zr-erc-stitch-max-fragments` / `zr-erc-stitch-max-length` displays the originals.
Complete sequences preserve all original message IDs for reply navigation.
CTCP actions are not collected.

## Relay name completion

```elisp
(require 'zr-erc-completion)
(erc-zr-completion-mode 1)
;; These options also support setq-local in an ERC buffer.
(setq zr-erc-completion-rules
      '((:source sender
         :regexp "\\`\\(.+\\)-\\([0-9]+\\)/onebot\\'" :groups (1 2) :break t)
        (:source rendered :regexp "^<\\(.+\\)-\\([0-9]+\\)/onebot> " :groups (1 2) :break t)
        (:source rendered :regexp "^<\\([^>]+\\)> " :groups (1))))
```

`zr-erc-completion-rules` defaults to nil. With rules configured, for
`<白雪-17225180/onebot> ...`, typing `@白 TAB` completes `@白雪`;
`@17 TAB` completes `@17225180`. Other input uses ordinary ERC completion.
Candidates come from this buffer's retained history, including history that
predates enabling the module. Wrapped continuation lines do not add candidates.

All parts are configurable with buffer-local options:

```elisp
(setq-local zr-erc-completion-rules
            '((:source (:tag "+display-name"))
              (:source sender
               :regexp "\\`\\(.+\\)-\\([0-9]+\\)/onebot\\'" :groups (1 2) :break t)
              (:source rendered :regexp "^<\\([^>]+\\)> " :groups (1))))
```

Rules collect candidates in order, removing duplicates while keeping the first
occurrence. By default, matching continues (`:break nil`). A rule with `:break t`
stops further rules for that message once it yields valid candidates, even if
they duplicate earlier candidates. Rules yielding no valid candidates are skipped.
In the examples, `:break t` keeps a successful relay extraction from also adding
the raw nickname through the fallback. The second example combines a tag display
name with the sender's name and numeric ID. `:groups (2)` extracts only the ID.
`:source body` extracts from the message body; `:selector` accepts the same
selectors as stitching. `zr-erc-completion-input-regexp` and
`zr-erc-completion-input-group` control the trigger and the portion replaced.
`zr-erc-completion-history-limit` bounds the amount of history scanned.

`:source` accepts one source or an ordered list, including nested tag sources:

```elisp
(setq-local zr-erc-completion-rules
            '((:source ((:tag "+display-name") sender))))
```

Each source is matched independently using the same regexp, groups and
templates. Candidates retain rule, source and capture-group order, with
duplicates removed. A rule with `:break t` processes all of its sources
before stopping later rules; missing sources and unsuccessful matches are
skipped. Sources are never concatenated, and captures from one source do
not carry over to another.

The formatted message source is named `rendered`, and remains the default
when `:source` is omitted. Its context and selector key is `:rendered`.
Use these names in place of the former `text` source and `:text` context key.

Candidates match without regard to case. Optional `:insert` and `:label`
templates use regexp backreferences, preserving the original case. `:groups`
still selects the names used for matching; `:insert` determines the text
inserted once a candidate is confirmed, and `:label` saves nickname metadata
on that text. Without `:insert`, the selected candidate itself is inserted.
For example:

```elisp
(setq-local zr-erc-completion-rules
            '((:source sender
               :regexp "\\`\\(.+\\)-\\([0-9A-Z]+\\)/qqofficial\\'"
               :groups (1 2) :insert "{\\2}" :label "\\1")))
```

For `xxxxx-BB1E5A2E42781334X778FB2BCA7354C9/qqofficial`, both `@xxxx TAB`
and `@bb1e5a2 TAB` insert `@{BB1E5A2E42781334X778FB2BCA7354C9}`. Completing
only a shared prefix leaves the name unchanged until a candidate is confirmed.
The default input replacement excludes `@`, so the template supplies only
`{ID}`. Duplicate candidates keep the first entry's insertion text and label,
following the same rule order and newest-first history order as ordinary names.

## Local display rules

`zr-erc-display` changes local presentation with overlays: replace the speaker
name, replace selected text, or hide it by replacing it with an empty string.
Rules default to nil. Loading the file does not enable the buffer-local mode.
With `zr-notifications` enabled, these rules also format notification
nicknames and bodies for the conversation.
To enable it during ERC setup:

```elisp
(require 'zr-erc-display)
(add-to-list 'erc-modules 'zr-display)
```

Input is unchanged by default. To display the completed mentions from the
example above as `@xxxxx`, explicitly add a `:source input` rule:

```elisp
(setq-local zr-erc-display-rules
            '((:source input :regexp "{[0-9A-Z]+}"
               :replace-text (lambda (context) (plist-get context :label)))))
(erc-zr-display-mode 1)
```

The input source matches the complete input after `erc-input-marker`.
Only sources explicitly listed in a rule are processed; including `input`
enables input handling, while the other sources continue to match history.
For example, one rule can replace links in both history bodies and input:

```elisp
(setq-local zr-erc-display-rules
            '((:source (body input)
               :regexp "https?://[^[:space:]]+" :replace-text "[链接]")))
```

Input replacements use the same strings, functions, rule order and `:break`
behavior as history text replacements. Callbacks receive `:label` when the
entire regexp match is a completed token with valid nickname metadata.
Manually typed tokens without metadata remain literal in this example.

Overlays keep the real `{ID}` text for sending and copying. Point movement
does not expand it, and no `post-command-hook` is installed. Only buffers
with explicit input rules install a local `after-change-functions` hook to
refresh input overlays after edits. Editing an ID invalidates its saved label.
Disabling `erc-zr-display-mode` shows the real text; enabling it restores
valid nickname displays without another completion. After changing rules,
call `zr-erc-display-refresh` to update overlays and the input change hook.
These labels are local completion metadata; they do not travel with IRC messages.

To extract a relay name and hide its duplicate body prefix, evaluate this in
the conversation buffer; no rejoin is needed:

```elisp
(setq-local zr-erc-display-rules
            '((:selector (:sender "\\`nichi_bot\\'")
               :source body :regexp "\\`\\[\\([^]]+\\)\\][ \t]*"
               :replace-sender "\\1" :replace-text "")))
(erc-zr-display-mode 1)
```

For `<nichi_bot> [nami.yti] 强大v5`, the nickname becomes `nami.yti` and
the matched prefix `[nami.yti] ` is hidden, leaving `<nami.yti> 强大v5`.
Both `:replace-sender` and `:replace-text` are optional: nil or omitted means
no change, while an empty string hides that part. Rules are evaluated in order.
Each rule processes its sources in order, matching every source independently.
Regexp matches within a source are processed from left to right against the
original value. For example, a URL rule replaces every URL in
the message. Use an anchored regexp when only a message prefix should match.
By default, matching rules continue to be evaluated (`:break nil`), allowing
separate rules for speaker renaming and text replacement. Specify `:break t` on
a rule to stop evaluating further rules after processing all of its sources
and matches, if it yields a replacement. The first effective sender replacement
sets the nickname; text replacements follow rule, source and match order,
skipping overlapping
ranges. When multiple sources map to the same buffer range, the first
successfully mapped replacement wins. Matching rules with neither action
are skipped.

String replacements use Emacs `replace-match` backreferences: `"\\1"` selects
group 1, `"\\&"` selects the full match, and `"user: \\1"` adds a prefix.
Case is preserved. `:replace-sender` replaces the displayed nickname;
`:replace-text` replaces the **entire regexp match**, not just a capture.
Use captures to preserve or rearrange parts of that match:

```elisp
(setq-local zr-erc-display-rules
            '((:selector (:sender "\\`nichi_bot\\'")
               :source body :regexp "\\`\\[\\([^]]+\\)\\] *\\(.*\\)"
               :replace-sender "\\1" :replace-text "\\2")))
(zr-erc-display-refresh)
```

Either replacement may instead be a function receiving a context plist. It
contains the original `:sender`, `:body`, `:rendered`, `:tags`, `:target`, `:server`
and `:network`, plus `:source` (the selected source), `:value` (its full string),
and `:groups` (a vector of captures, starting with the complete match at 0).
The callback's `:source` is the concrete source being matched, even when
the rule specifies a source list.
Unmatched optional groups are nil. Callbacks run for each match, using that
match's captures. Each callback receives its own context copy and need not
depend on dynamic match data. Return nil for no change or
a string for literal display; backreferences in returned strings are not
expanded. For example:

```elisp
(setq-local zr-erc-display-rules
            '((:source body :regexp "\\[\\([^]]+\\)\\]"
               :replace-sender
               (lambda (context)
                 (concat (plist-get context :sender) "/"
                         (aref (plist-get context :groups) 1)))
               :replace-text "")))
```

Sender and text replacements are independent. Nonempty sender replacements
containing control characters or only whitespace are rejected. Rules retain
the full source and match offsets; replacement never searches for another
occurrence of the matched fragment. Position mapping depends on the source:

- `rendered`: use offsets in the complete retained formatted message, including
  wrapped lines, after verifying that it still matches the buffer text.
- `body`: verify the complete raw body at the end of the rendered message,
  either as-is or with IRC controls removed, before mapping its offsets.
  ERC trailing timestamp fields and their padding are excluded from this
  comparison; timestamps and original message text remain unchanged.
  Whitespace runs may change during ERC filling; the complete body must
  still match. Matches splitting a control sequence or a changed whitespace
  run are not replaced.
- Reply previews: verify the visible excerpt against the corresponding
  prefix of the original body, using the reply module's control conversion.
  A match extending beyond the truncated excerpt is not replaced. `rendered`
  offsets are usable when the original raw body is an exact suffix of that
  source text.

If formatting prevents that correspondence, preserve the display.
Old history without retained
message boundaries supports only its fallback line. Tag and sender sources
support nickname replacement, not body text replacement. Empty matches do
not insert text. All text replacements stay after the nickname and within
their own message or excerpt.

Tag-based names are opt-in. Without `:regexp`, the entire source is group 0:

```elisp
(setq zr-erc-display-rules
      '((:source (:tag "+display-name") :replace-sender "\\&")))
```

The default `zr-erc-message-tag-receive-remap` still maps
`+draft/display-name` to `+display-name`. Reception decodes tags, applies
remapping, then builds rule contexts for all modules. A canonical tag in the
message wins over its alias, even when empty. Remapping is applied once,
without chaining, and does not modify the raw IRC message.

The extraction sources are distinct; `:selector` uses the same selectors as
the other modules:

| Source | Contents |
| --- | --- |
| `body` | Original message body, possibly with IRC formatting controls; no sender or tags. |
| `rendered` (default) | ERC's formatted buffer text, usually nickname and body, without display overlays; no protocol tags. |
| `input` | Current input after `erc-input-marker`; only used when explicitly included in display rules. |
| `sender` | Original IRC nickname, without the user/host suffix. |
| `(:tag "+display-name")` | The decoded tag value after receive remapping. |

Use `rendered` for history whose original body metadata is no longer available.
For such history, the fallback text is the retained line containing the
speaker; formatting, timestamps and wrapping may affect its contents.
History without ERC speaker properties cannot be transformed.

Reply previews apply nickname and text rules to the original message's saved
context. The saved excerpt remains available if ERC truncates the original.

Toggle with `M-x erc-zr-display-mode`; disabling restores names and body text.
Enabling refreshes retained history. After changing rules, run
`M-x zr-erc-display-refresh` to update existing messages.
Original text, sender identities, tags and shared rule contexts remain
unchanged: completion, replies, stitching and media match the actual message.
Copying and logging buffer text retain the originals; reply navigation is
unchanged. Hovering over a replaced nickname shows its IRC nickname.

### Wrapping displayed messages

Use ERC's `fill-wrap` module with display rules. It wraps at the window's
width without inserting newlines, so hidden body prefixes and replacement
text take their displayed width. `zr-display` remeasures the first-line
indentation after applying overlays. Refreshing rules or disabling display
also updates indentation.
With `zr-multiline` or `zr-display`, physical continuation lines align with
the body column as well, preserving blank lines and the original indentation.
This alignment survives ERC's native refilling and indentation adjustments.

Configure this before connecting:

```elisp
(require 'zr-erc-display)
(setq erc-fill-wrap-merge nil)
(add-to-list 'erc-modules 'fill-wrap)
(add-to-list 'erc-modules 'zr-display)
```

Keep `fill` enabled: `fill-wrap` uses it. Disable `erc-fill-wrap-merge`
because it groups messages by the original IRC nickname; different people
relayed through the same bot must keep their speaker labels. The display
module does not change these settings automatically.

In an existing conversation, enable wrapping explicitly:

```elisp
(setq-local erc-fill-wrap-merge nil)
(erc-fill-wrap-mode 1)
(erc-zr-display-mode 1)
```

This applies to new messages. Old hard-filled history retains its inserted
newlines; use a fresh buffer for a completely wrapped history. If the buffer
already used `fill-wrap` with merging enabled, run
`C-u M-x erc-fill-wrap-refill-buffer` to restore merged speaker labels.

`erc-fill-static-center` controls the common body column. `fill-wrap` places
timestamps in the window margins; `erc-fill-wrap-margin-width` controls
their reserved width. Use `erc-fill-wrap-nudge` for interactive adjustments
and `erc-fill-wrap-refill-buffer` after font-size changes. Ordinary
`erc-fill-variable` and `erc-fill-static` still insert hard breaks before
display replacements and do not get this alignment update.

## File paths

`M-x zr-erc-media-insert-file` selects a regular file with ordinary Emacs file
completion and inserts its full path at point in the draft, including any
TRAMP prefix. For example, selecting a WebDAV file inserts
`/webdavs:alice@example.org:/dav/upload/photos/cat.png`. The command works
without enabling the module; invoked from history, it appends to the input
area. File selection queries metadata without reading file content.

`zr-erc-media-directory` optionally sets the initial selection directory.
The default, nil, uses the originating conversation's `default-directory`.
The configured directory is a starting point; any regular file can be selected.
For WebDAV paths, load `zr-tramp-webdav`:

```elisp
(require 'zr-tramp-webdav)
(require 'zr-erc-media)
(setq zr-erc-media-directory "/webdavs:alice@example.org:/dav/upload/")
```

The directory and link formatter can be buffer-local in each conversation.
Multiline compose editors use the originating conversation's settings.
`zr-erc-media-link-format` can transform the full path before insertion, as
shown below. WebDAV uses its existing authentication and listing cache;
configure `auth-source` or browse the directory first to establish credentials.

```sh
make test TEST_FILE=erc/test/zr-erc-media-test.el
make check-parens byte-compile FILE=erc/zr-erc-media.el
```

## Media uploads and link formatting

The same `erc-zr-media-mode` enables clipboard uploads through the independent
[`zr-upload`](../README.md#文件上传) library. In a connected channel or query,
`M-x yank-media` uploads a clipboard image or local files copied from a file
manager, then appends each formatted link to the draft, adding a space when
needed. Supported file selections include `text/uri-list` and GNOME, KDE and
MATE copied files. A clipboard cut uploads a copy and leaves the source intact.
`M-x zr-erc-media-upload-file` selects a local file directly and works without
enabling the module. With a prefix argument, select only one upload backend.

`zr-erc-media-link-format` defaults to nil, preserving uploaded URLs and
selected file paths unchanged. A function receives the URL or full path and
the original filename, including its directory and any TRAMP prefix, and
returns the text to insert. It can convert remote paths to public URLs or
format links, for example:

```elisp
(setq zr-erc-media-link-format
      (lambda (url file)
        (format "[%s](%s)" (file-name-nondirectory file) url)))
```

A list supplies ordinary `format` arguments:

```elisp
(setq zr-erc-media-link-format '("[](%s)" url))
```

The first element is the control string. In the remaining arguments, `url`
stands for the uploaded URL or selected full path, and `file` stands for the
original full filename. Other arguments pass through literally, without
being evaluated. Standard `format` directives, including `%s`, `%d`, `%%`
and positional arguments, work as usual. The result must be a nonempty single
line. `zr-erc-media-format-link` also exposes this formatting as a function.

Set `zr-erc-media-auto-send` to non-nil to send uploaded links as literal chat
messages through ERC's normal pipeline, preserving draft input. Selected file
paths stay in the draft. Compose editors also keep uploaded links in their
draft. If the connection or conversation target changes
while uploading, the URL is reported instead of being inserted or sent.

```elisp
(require 'zr-erc-media)
(erc-zr-media-mode 1)
(setq zr-upload-backend-rules
      '(("\\`image/" litterbox tempfile tmp0 beacon)
        ("\\`application/pdf\\'" tempfile beacon litterbox tmp0)
        (".*" litterbox tempfile tmp0 beacon)))
(setq zr-upload-expiry-hours 24)
(setq zr-upload-http-options '(:timeout 120 :proxy "http://127.0.0.1:7890"))
(setq zr-erc-media-auto-send t) ; Optional: send uploaded links directly.
```

All settings support buffer-local values in the originating conversation.
The upload library captures backend functions, retention and HTTP options;
ERC captures the formatter and auto-send setting. Multiline compose editors
use their source conversation's settings. `M-x zr-erc-media-cancel` cancels
uploads belonging to the current input buffer. Closing that buffer or disabling
the module also cancels them. Owned clipboard images and HTTP resources are
released on completion, cancellation and failure.

```sh
make test TEST_FILE='erc/test/zr-erc-media-test.el erc/test/zr-erc-media-upload-test.el'
make check-parens byte-compile FILE=erc/zr-erc-media.el
```

## Link rules, files and downloads

```elisp
(require 'zr-erc-link)
(erc-zr-link-mode 1)
```

`zr-erc-link-rules` matches displayed message text with `:regexp` and turns
matches into buttons. Rules run in order; earlier rules win overlapping
ranges. A rule can match multiple occurrences. Empty matches are ignored,
and nil rules disable this module's recognition. Unmatched text keeps ERC's
native buttons, controlled by `erc-button-mode` and `erc-button-alist`.
`:selector` uses the same message selectors as the other modules. `:replace`
expands regexp backreferences with case preserved; without it, the matched
text is the action target. The displayed text remains unchanged. There is
no automatic punctuation trimming.

A default entry has `:type` and parameters, with neither `:regexp` nor
`:url-tag`. It supplies defaults to later matching rules of the same type,
without recognizing text itself. Default entries respect `:selector` and
merge in order: later entries override earlier entries one key at a time.
The matching rule's own parameters override those defaults. An omitted key
inherits its value; an explicit nil overrides it. Values such as `:headers`
and `:auth-source` are replaced as a whole. Defaults only affect rules that
follow them. Parameters are captured when the message button is created.

For example, prepend file defaults to the recognition rules:

```elisp
(setq-local zr-erc-link-rules
            (cons
             '(:type file
               :headers (("X-Client" . "erc"))
               :auth-source (:user "bridge") :auth-scheme bearer
               :proxy inherit :dir "~/downloads/")
             zr-erc-link-rules))
```

This entry configures all subsequent file rules in this buffer, including
images. A later rule can use `:auth-source nil` to disable inherited
credentials for its matches. Org and command rules do not inherit file
settings. Keep matching rules in the list: a list containing only default
entries does not create buttons.

| `:type` | `erc-callback` | Action on RET/mouse-2 |
| --- | --- | --- |
| `file` | `zr-erc-link--file-callback` | Fetch an HTTP(S) target and open it in a separate Emacs buffer |
| `command` | `zr-erc-link--command-callback` | Execute the target as one ERC slash command in the clicked buffer |
| `org` | `zr-erc-link--org-callback` | Pass the target to `org-link-open-from-string` from `ol` |

The default file rule recognizes common image and other file extensions.
Ordinary URLs, including `file:` links, use ERC's native buttons and
`browse-url`. Org links need an explicit `org` rule and use the existing Org
configuration; this module does not install or modify `org-link-parameters`.
All actions require explicit activation; receiving a message never fetches
or opens its links.

For a bridge's merged-forward message, put a command rule before the defaults:

```elisp
(setq-local zr-erc-link-rules
            (cons
             '(:regexp "\\[查看合并转发：ircs?://[^/[:space:]]+/\\(#[^?[:space:]]+\\)\\?\\([^][:space:]]+\\)\\]"
               :replace "/join \\1 \\2"
               :type command)
             zr-erc-link-rules))
```

This turns `[查看合并转发：ircs://host:6697/#channel?key]` into a button
that executes `/join #channel key`. It uses the current connection; the URL
host does not select or establish a different connection. Use `:selector` to
scope a bridge rule to the appropriate server/channel. Command targets must
start with a slash command and cannot contain newlines.

An Org rule can also extract a target from surrounding text:

```elisp
'(:regexp "文档(\\([^)]*\\))" :replace "\\1" :type org)
```

`M-x zr-erc-link-open` activates the rule or native ERC button at point, or
searches backward for the nearest one with an allowed `erc-callback`.
`zr-erc-link-open-callbacks` defaults to `browse-url-button-open-url` and all
three typed callbacks above, so it opens native URLs and rule links while
skipping nickname popups and other callbacks. Rule links
store their action in `erc-callback` and its arguments in `erc-data`, and use
the same action for RET/mouse-2.

For example, to open only native URLs through the command in a buffer:

```elisp
(setq-local zr-erc-link-open-callbacks '(browse-url-button-open-url))
```

Add other callback functions to the list to allow them. Setting it to nil
disables single-link activation through `zr-erc-link-open`. This setting applies
to opening at or before point; direct RET/mouse-2 activation and the file-range
operations below use their usual actions.

File links fetch the original data asynchronously into a temporary file and
open it with Emacs's native file logic. Emacs chooses the mode and displays
images in that file's buffer. Nothing is inserted into the ERC buffer.

With an active region, `zr-erc-link-open` fetches every overlapping file link.
With a prefix argument, it uses the selected window's visible range instead,
even when the region is active. Command, Org and native ERC buttons are skipped
in ranges. After all requests finish, only the first successfully fetched file
in message order opens in a buffer. The other files stay on disk without
creating buffers. Expired links and failed requests do not stop the remaining
files.

All fetched files share one dedicated temporary directory for the Emacs
session. In Image mode, native `n`/`p` browse images in this directory and skip
non-image filenames. Other files can be opened manually from its Dired buffer.
Cached filenames start with the message's UTC timestamp, including fractional
seconds, so navigation follows message time even when files are fetched out of
order. A sequence number preserves request order for equal timestamps.
If a cached image lacks a recognizable image extension, Emacs's content
detection supplies its suffix, so URLs ending in `download` can also be
browsed. File contents and explicit download destinations are preserved.

`M-x zr-erc-link-download` saves the file link at point, including images,
without opening it. Downloads run asynchronously, and overwriting a file
requires confirmation.

Set `:max-age` to an age limit in seconds in a default entry or matching rule
to avoid requesting expired links. The default is nil (unlimited). An
explicit `:max-age nil` disables an inherited limit for that rule. For
example, only request these files for one hour:

```elisp
(setq-local zr-erc-link-rules
            '((:regexp "https://multimedia\\.nt\\.qq\\.com\\.cn/download\\?[^[:space:]]+"
               :type file :max-age 3600)))
```

Age uses the IRC `time` tag supplied by servers with `server-time`, falling
back to local receipt time when the tag is absent or invalid. Without that
tag, the original age of replayed history cannot be determined. Expired
links remain buttons; opening and downloading report expiration before
starting a request or asking for a save destination. Age is checked again
for each request. Open buffers and requests already in progress are retained.
This is separate from `:timeout`, which limits how long a request may run.

Use `:proxy` to select an HTTP proxy for opening and downloading files:

```elisp
(setq-local zr-erc-link-rules
            (cons '(:type file :proxy "http://127.0.0.1:7890")
                  zr-erc-link-rules))
```

The default, `inherit`, uses curl's proxy environment variables. A nil
value forces a direct connection, including `:proxy nil` in a rule.
`:proxy inherit` restores environment routing for a rule. Proxy addresses
accept curl proxy URLs or HTTP `host:port`, including bracketed IPv6 hosts;
credentials and paths in proxy URLs are not supported. Explicit proxies
bypass `no_proxy` exclusions. HTTP links use the proxy directly, and HTTPS
links use CONNECT tunnels. These settings affect only file requests and
do not alter the proxy configuration used by other Emacs packages.

Example for an authenticated file proxy, including images:

```elisp
(setq-local zr-erc-link-rules
            '((:regexp "https://cdn\\.example/images/\\([^[:space:]]+\\)"
               :replace "https://gateway.example/media/\\1"
               :type file
               :headers (("X-Client" . "erc"))
               :auth-source (:user "bridge")
               :auth-scheme bearer)
              (:regexp "https?://[^[:space:]]+\\.\\(?:pdf\\|zip\\)\\(?:[?#][^[:space:]]*\\)?" :type file)))
```

The visible label keeps the original link; requests use the rewritten URL.
Credentials are looked up for the **rewritten** host and port. For example,
an entry in an `auth-sources` file could be:

```text
machine gateway.example port 443 login bridge password YOUR_TOKEN
```

`:auth-source t` searches by host/port; a plist can add or override search
criteria. `:auth-scheme basic` is the default; `bearer` sends the secret as a
Bearer token. `:auth-header` changes the header name. Credentials are resolved
at request time, not stored in the message button. Redirects are rejected;
use a rewrite to the final resource URL.

As with the other modules, `:selector` accepts message selectors. A URL can also
come from a tag rather than the body:

```elisp
(setq-local zr-erc-link-rules
            '((:selector (:tags (("+media-kind" . "^image$")))
               :url-tag "+media-url" :regexp "\\`https://" :type file)))
```

HTTP requests use `zr-http-default-options`, overridden by
`zr-erc-link-http-options` and then individual rules. Other file settings
live in `zr-erc-link-rules`. Omitted settings use these defaults:

| Key | Default | Meaning |
| --- | --- | --- |
| `:max-age` | nil | Maximum message age in seconds; nil means unlimited |
| `:proxy` | inherited | curl proxy environment; nil connects directly |
| `:timeout` | inherited (30) | Maximum seconds for each HTTP request |
| `:max-bytes` | 67108864 | Maximum response body size in bytes (64 MiB) |
| `:dir` | `"~/Downloads/"` | Initial directory offered when downloading |

Responses larger than `:max-bytes` are rejected. Failures report the underlying
request or file error, or the HTTP status code, in the echo area and `*Messages*`.
Pending requests are canceled when the module is disabled or the ERC buffer is
killed. Successfully fetched files remain independent of ERC scrollback and are
retained when their file buffers are closed or replaced during image navigation.
The shared temporary
directory is created on first use and removed when Emacs exits. Saved downloads
are retained.

## Configuration scope

The stitch, completion, display and link options are ordinary `defcustom` variables
with global defaults. Loading or enabling these modules does not create local
bindings for their options. Use `setq` or `setopt` for global configuration,
or `setq-local` in an ERC buffer to override an option for that buffer only.
The modules' buffer-local internal state is separate from these user options.

On Emacs 32, the native
[`erc-settings`](https://github.com/emacs-mirror/emacs/blob/master/lisp/erc/erc-settings.el)
module can also assign these options per buffer. It skips any variable that
already has a local binding, even if the local value is nil or equals the
global default; neither `:eval` nor `:custom` forces an override. If using
`erc-settings`, let it create the local bindings instead of copying defaults
into buffers with `setq-local` or `make-local-variable` beforehand. Declaring
a variable with `defvar-local` or `make-variable-buffer-local` alone does not
create a local binding in each buffer; assigning it locally does.

These modules do not require `erc-settings`. Configure that option and enable
the `settings` module before connecting if you use it. Its upstream guidance
is to destroy and reopen affected sessions to apply changes to `erc-settings`.

Message-tag selectors require the server to send those tags; on Emacs 30,
enabling `erc-zr-reply-mode` negotiates `message-tags`. The regexp-only paths
work independently of the reply module.

Run all ERC tests with `make test TEST_FILE="$(echo erc/test/*-test.el)"`.
The link tests start a temporary loopback HTTP server when Python 3 is
available and check batch fetching, native file opening, image navigation,
temporary-directory cleanup and downloads.
Proxy tests use a loopback HTTP proxy; HTTPS CONNECT tests also require
OpenSSL and Emacs GnuTLS support.
