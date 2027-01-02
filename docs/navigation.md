# End-of-Year Retrospective
This reflection is motivated by a very active and personally exciting year in terms of my Emacs
configuration files. During the year, I made a bunch of significant changes and experimented with
several workflow ideas, from menuing systems to DAPE debugging and weather dashboards, but the one I
decided to focus on as the most interesting and significant on a daily basis is the evolution of my
window and buffer navigation.

# Status Quo Ante

For most of my history with Emacs I have preferred a single window and later a single frame and
window when GUI Emacs was introduced (I have a long past with Emacs). At the same time I primarily
used the basic window management commands to manage buffers. 

- `C-x 1` `delete-other-windows`
- `C-x 0` `delete-window`
- `C-x b` `switch-to-buffer`
- `C-x o` `other-window`

I would also tend to pop up Emacs as needed within a terminal or keep a GUI Emacs instance running
that was maybe 100x40 alongside my terminals and swap back and forth during the day.

# Consult and Project for buffer switching

This began to shift/improve semi-recently when I moved away from `switch-to-buffer` in favor of either
`project-find-file` or `consult-buffer`. The former is great for finding files that have not been
opened recently within a large project and the latter is better at buffer switches than the built-in
function particularly due to the way it integrates the recent-file list and orderless
completion.

# Growing Friction
Nowadays, though, this original workflow has become a bit awkward due to several factors.
The biggest is all the popup windows that need to be dismissed like *Warnings*, *Help* etc.
Secondly, I often have a side window open running ilist-plus navigation, and doing C-x 1 would remove
it and then I would have to set it up again with an extra keystroke.

# Winner Mode
Historically adopting [Winner
mode](https://www.gnu.org/software/emacs/manual/html_node/emacs/Window-Convenience.html) was a huge
advance for handling the popup problem. Now I could just press `C-c <left>` `winner-undo` and go
back to the prior windowing state after a popup window appeared. To this day, this is my go-to
backup if I mess up a layout and only in rare cases will I delete all the windows and rebuild my
working state from scratch.

# Popup Window Focus
The next, more recent step forward for me was improving the flow for help windows via the built-in
options.

```
(setq help-window-select t)
(setq quit-window-kill-buffer t)
```

The first setting makes the whole help family of buffers switch focus to the window when it
appears, and the second makes the q command (`quit-window`) kill rather than bury the buffer, in
help and elsewhere. That's nice because it
involves fewer keystrokes. You presumably pull up a help window to read it, including scrolling to
the end, and once you dismiss it, you don't need to see it again or have it remain in the buffer list.

I like this flow enough that I have added config for other non-help popups to duplicate that
behavior where practical.

```
;; Keep the default placement but dedicate the window, so `q' (special-mode's
;; `quit-window', which kills per `quit-window-kill-buffer') also deletes it
;; rather than showing some other buffer in it.
(add-to-list 'display-buffer-alist
             '("\\`\\*Warnings\\*\\'" nil (dedicated . t)))
```

# WindMove

Recently I have been experimenting with maximizing my Emacs window so there is enough room to split
it either horizontally or vertically. The idea is usually to have both a ghostel terminal and a
related file buffer open at the same time along with an ilist-plus outline still on the left-hand
side. 

![](../images/split-layout.png)

Once that happens `other-window` becomes less useful because half the time it picks the wrong buffer
and you have to cycle through all of them. Windmove makes this much more predictable by providing
`windmove-left`, `windmove-right` etc. Now I can move focus deliberately to the desired window.


# Dedicated windows 

Also very recently I have found out about the window parameter `no-delete-other-windows`. This can be set on
sidebars so `delete-other-windows` doesn't affect them. This makes C-x 1 much more useful again. Now
with ilist-plus on the left if I trigger a popup or perhaps accumulate more than one, I can
typically run `delete-other-windows` and not disturb my general layout.


# Window maximizing

The latest change I have made is to add a toggle when clicking the modeline to toggle maximizing the
current window. Note that another option here would be to do a `delete-other-windows` and then use winner
mode to come back, but the mouse motion is often convenient. That allows me to easily work in a
large space and then bring back the other windows which is more convenient than tab or view swapping
if you are going back and forth. This is particularly helpful when one of the windows is a file
buffer and the second is a terminal.

![](../images/split-toggle.gif) 

# Splitting deliberately 

Many of these scenarios start with opening a ghostel terminal, which by default just switches the
current buffer. That's appropriate sometimes but often I want a terminal on the side of what I am
editing. So I also made a new command `my-ghostel-quake-dwim` for scenarios where I want a split
first.

```
  (defun my-ghostel-quake-dwim (&optional arg)
    "Like `my-ghostel-dwim' move to or create the project linked terminal but split first,
ARG is passed through."
    (interactive "P")
    ;; check if we already are a terminal and skip splitting.
    (unless (eq major-mode 'ghostel-mode)
      (split-window))
    (my-ghostel-dwim arg))
```

In practice, about half the time I need a terminal with a split so I can refer to something, usually
my notes about what I'm doing. The other times I am doing something more intensive, and a normal
full-screen terminal, which I had before, makes more sense. In a way, I have come full circle here
because I am now once again trying to work with a single screen and outline on the side and only use
window splits when I am actively viewing both buffers. Switching between file buffers is once again
done via tabs for my active file set or consult for everything else. 

# Using my tab views and projects more aggressively 
The other working habit that helps here is to continue leaning into project.el. For several years
I've had a custom version of tab-line that also integrates named views for window layouts. Nowadays
I am being strict about keeping my views cleanly focused on a project and switching views when I
move between working on them. For example, I keep one view around for emacs init files and if I need
to twiddle a setting I switch there. Then for real work there is a primary view on a particular
workspace where I am implementing a feature and often a secondary one where another is being
patched, for example.

For more details, I have a larger [demo video](https://youtu.be/7okzjW_fZGg) showing the integration
of tab-line and how it works.


# Leverage notifications

One of the other buffer management issues that I also tried to ease is how to handle long-running
commands. The paradigmatic example for me is long builds during which I will switch away to do
something else but need to return when it's finally finished. Ghostel offered a new tool to help here
in the form of [OSC 777](https://docs.otty.sh/vt/osc/osc-777) notification support. I decided to add
a modeline segment that indicates when a ghostel terminal sends this code and a script in my bashrc
that allows me to plumb it in where needed. 

```
# Usage: osc_needs_prompt "Message explaining what is needed" [app_name]
osc_needs_prompt() {
  local msg="${1:-Waiting for input}"
  local app="${2:-bash}"

  # OSC 777 / notify
  printf '\e]777;notify;%s;%s\e\\' "$app" "$msg"
}
```

So for example, I often have longer builds going on which now notify me when they finish.

```
# shortcut for a minimal build - usage gwmin [subproject]. For example: gwmin project
function gwmin() {
    ./gradlew -i :$*:build -x test -x warResources -x compileTestJava -x runJavadocCommand -x logBuildStartTime  -x codeSigning -PSkipAnnotate=true 2>&1 | tee out
    osc_needs_prompt "build is done"
}

```

This allows me to keep working elsewhere and then click on the modeline status icon to go back to
the terminal once its long-running job is finished.

![](../images/notification.png)


# Conclusion 

Overall I am very happy with the current state of navigation. I experience less buffer management
friction in my day-to-day work. That said, for me, smoothing the buffer switches and movement has
been more of a process than a one-time set of changes. Even now there are occasional, although less
frequent, moments when I mistype and mess up a layout. So I expect I will keep tinkering as I think
of ideas given how fundamental all of this is to using Emacs. 




