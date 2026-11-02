;;; Example Gliver Configuration
;;; ~/.config/gliver/init.scm
;;;
;;; This file is loaded by Gliver at startup.  It is a Guile Scheme
;;; program with access to all Gliver APIs.

(use-modules (gliver core)
             (gliver commands)
             (gliver render)
			 (gliver contrib which-key)
			 (gliver contrib systemd))

;;; ============================================================
;;; Appearance
;;; ============================================================
(message "Loading Configuration")
(log-level-set! 'debug)
(which-key-enable!)
(font-set! "Iosevka 20")

;; Gaps between containers (0 for classic StumpWM look)
;; (manager-container-gap-set! *manager* 8)
;; (manager-container-outer-gap-set! *manager* 8)

;; To enable gaps, uncomment:
;; (use-modules (gliver contrib gaps))
;; (gap-inner-set! 6)
;; (gap-outer-set! 8)

;;; ============================================================
;;; General Settings
;;; ============================================================

;; define keys and keymaps
;; clear existing keybindings first so we start fresh
;; use only *top-map* and *root-map*
(keybindings-clear!)

;; Prefix key — C-t matches StumpWM default
(manager-config-set! 'prefix-key (make-gliver-key '(Control) 't))

;; How long to wait for next key after prefix (milliseconds)
(manager-config-set! 'prefix-timeout 1000)

;; How long messages stay visible (seconds)
(manager-config-set! 'message-timeout 5)

;; Default terminal
(set! *terminal* "alacritty")
(message (format #f "terminal now is ~a" *terminal*))

;;; ============================================================
;;; Keybindings
;;; ============================================================

;;; Root map (after prefix key)
;;; The defaults match StumpWM — customize below.

;; Terminal
(message (format #f "define terminal command with 'exec ~a'" *terminal*))
(define-key *root-map* "c" 'terminal-spawn)
(define-key *root-map* "C-c" 'terminal-spawn)

(define-key *root-map* "C-r" 'config-reload)

;; Application launcher (using fuzzel, bemenu, or wofi)
(define-key *root-map* "o" "exec fuzzel")

;;; Top map (no prefix needed)
;; Super+Return for terminal
(define-key *top-map* "s-Return" 'terminal-spawn)
(define-key *top-map* "C-Return" 'terminal-spawn)

(define-key *top-map* "s-h" (format #f "exec ~a" *terminal*))
(define-key *top-map* "s-j" (format #f "exec ~a" *terminal*))
(define-key *top-map* "s-k" (format #f "exec ~a" *terminal*))
(define-key *top-map* "s-l" (format #f "exec ~a" *terminal*))

;; window maps
(define window-map (make-gliver-keymap "window"))
(define-key *root-map* "w" window-map)

(define-key window-map "n" 'window-focus-next)
(define-key window-map "p" 'window-focus-prev)
(define-key window-map "o" 'window-focus-other-window)
(define-key window-map "o" 'window-focus-next)
(define-key window-map "D" 'window-kill-window)
(define-key window-map "f" 'window-float-toggle-float)
(define-key window-map "F" 'window-fullscreen)
(define-key window-map "m" 'window-mark)
(define-key window-map "l" 'window-list)
(define-key window-map "i" 'window-properties-show)
(define-key window-map "w" 'window-workspace-move)

(define-key window-map "v" 'container-split-vertical)
(define-key window-map "s" 'container-split-horizontal)
(define-key window-map "d" 'container-split-destroy)
(define-key window-map "O" 'container-destory-others)
(define-key window-map "N" 'container-focus-next)
(define-key window-map "P" 'container-focus-prev)
(define-key window-map "=" 'container-balance)

;; Super+number for direct workspace switching
;; (for-each (lambda (n)
;;             (define-key *top-map*
;;               (format #f "s-~a" n)
;;               (lambda () (workspace-switch-to-by-number! n))))
;;           '(1 2 3 4 5 6 7 8 9))

;; Move window to workspace with Super+Shift+number
;; (define-key *top-map* "s-S-1"
;;   (lambda () (let ((w (window-current)))
;;                (when w (window-move-to-workspace! w ...)))))

;; Volume keys (requires wpctl / PipeWire)
;; (use-modules (gliver contrib volume))
;; (define-key *top-map* "XF86AudioRaiseVolume" 'volume-up)
;; (define-key *top-map* "XF86AudioLowerVolume" 'volume-down)
;; (define-key *top-map* "XF86AudioMute" 'volume-mute-toggle)

;; Screenshots (requires grim/slurp)
;; (define-key *top-map* "Print"
;;   "exec grim ~/Pictures/screenshot-$(date +%Y%m%d-%H%M%S).png")
;; (define-key *top-map* "s-Print"
;;   "exec grim -g \"$(slurp)\" ~/Pictures/screenshot-$(date +%Y%m%d-%H%M%S).png")

;; Lock screen
;;(define-key *top-map* "s-l" "exec swaylock")

;;; ============================================================
;;; Workspaces (Virtual Desktops)
;;; ============================================================

;; Rename the default workspace
;; (set! *default-workspace-name* "main")
;; (let ((g (workspace-current)))
;;   (when g (workspace-name-set! g "main")))

;; Create additional workspaces
;; (Workspaces are created lazily — only create what you need)
;; (cmd-gnew "web")
;; (cmd-gnew "code")
;; (cmd-gnew "chat")
;; (cmd-gnew "media")

;;; ============================================================
;;; Window Rules
;;; ============================================================

;; Firefox goes to "web" workspace (if it exists)
;; (window-rule-add!
;;   #:match '((app-id . "firefox"))
;;   #:actions '((workspace . "web")))

;; Emacs goes to "code" workspace
;; (window-rule-add!
;;   #:match '((app-id . "emacs"))
;;   #:actions '((workspace . "code")))

;; Signal/Element float
(window-rule-add!
  #:match '((app-id . "signal"))
  #:actions '((float . #t)))

;; PulseAudio volume control floats
(window-rule-add!
  #:match '((app-id . "pavucontrol"))
  #:actions '((float . #t)))

;; mpv floats
(window-rule-add!
  #:match '((app-id . "mpv"))
  #:actions '((float . #t)))

;;; ============================================================
;;; Mode-Line
;;; ============================================================

;; Enable the status bar
;; (mode-line-enable!)
;; (mode-line-format-set! "%n | %W | %d")
;; (mode-line-position-set! 'bottom)
;; (mode-line-bg-set! "#1a1a2e")
;; (mode-line-fg-set! "#e0e0e0")
;; (mode-line-font-set! "Iosevka 11")

;; Battery (for laptops)
;; (use-modules (gliver contrib battery))
;; (mode-line-format-set! "%n | %W | B:%B | %d")

;;; ============================================================
;;; Scratchpad (dropdown terminal)
;;; ============================================================

;; (use-modules (gliver contrib scratchpad))
;; (scratchpad-add "term"
;;   #:command "foot --title=scratchpad-term"
;;   #:match '((title . "scratchpad-term"))
;;   #:width 0.8
;;   #:height 0.4
;;   #:position 'top)
;; (define-key *root-map* "grave" (lambda () (scratchpad-toggle "term")))

;;; ============================================================
;;; Hooks
;;; ============================================================

;; Show a message when a new window appears
;; (gliver-hook-add! *window-new-hook**
;;   (lambda (win)
;;     (message (format #f "New: ~a" (window-title win)))))

;; Log workspace switches
;; (gliver-hook-add! *workspace-switch-hook*
;;   (lambda (new old)
;;     (message (format #f "Workspace: ~a" (workspace-name new)))))

;;; ============================================================
;;; Startup Programs
;;; ============================================================

(gliver-hook-add! *startup-hook*
  (lambda ()
    ;; Notification daemon
    ;; (cmd-exec "mako")

    ;; Wallpaper
	(systemd-ensure-started "awww-daemon")
    (cmd-exec "awww img ~/dotfiles/.wallpapers/fixed/sotn.webp")

    ;; Monitor configuration
    ;; (cmd-exec "kanshi")

    ;; Idle / lock
    ;; (cmd-exec "swayidle -w timeout 300 'swaylock -f' before-sleep 'swaylock -f'")

    ;; Polkit agent
    ;; (cmd-exec "/usr/lib/polkit-gnome/polkit-gnome-authentication-agent-1")

    ;; Status bar (if using an external bar instead of mode-line)
    ;; (cmd-exec "waybar")

    #t))

;;; ============================================================
;;; Custom Commands
;;; ============================================================

;; Example: a command that opens a terminal in the current directory
;; (command-register! 'terminal-here
;;   (lambda ()
;;     (let ((win (window-current)))
;;       (if (and win (string-contains (window-app-id win) "foot"))
;;           ;; If in a foot terminal, try to get its CWD
;;           (cmd-exec (format #f "foot -D /proc/$(pgrep -P $(xdotool getactivewindow getwindowpid))/cwd" ))
;;           (cmd-exec *terminal*))))
;;   "Open terminal in current directory.")
