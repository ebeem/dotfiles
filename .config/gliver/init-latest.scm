;;; Example Gliver Configuration
;;; ~/.config/gliver/init.scm
;;;
;;; This file is loaded by Gliver at startup. It is a Guile Scheme
;;; program with access to all Gliver APIs.

(use-modules (gliver core)
             (gliver contrib commands)
			 (gliver contrib layout manual)
			 (gliver contrib keybindings gliver)
			 (gliver contrib ui container container-border)

			 ;; optional deps
			 (gliver contrib ui overlay which-key)
             (gliver contrib ui gleui)
             (gliver contrib ui statusbar)
			 (srfi srfi-1))

(set! *terminal* "foot")
(set! *theme-font* "Iosevka Nerd Font Bold")
(set! *wallpaper* "~/.wallpapers/fixed/flat-16.png")
(set! *wallpaper-mode* 'fill)

;; set log-level to 'debug (can also be 'info, 'warning, 'error)
(log-level-set! 'debug)
(log-info "Loading init.scm configuration")

;; install gliver default keybindings (you can try out sway, stumpwm, etc)
(keybindings-clear!)
(keybindings-gliver-install-default!)

;; enable container-border to add border to active container/window
;; highly recommended, considered a default in gliver
(container-border-enable!)

;; install gleui ui components
(gleui-install-all!)
;; enable which-key module for keybindings discovery
(which-key-enable!)

;; for each output, create 9 workspaces. it's a good idea to
;; set proper workspace names so you can refer to them easily later
;; statusbar module allows you to format/rename displayed workspace name
;; in this snippet each workspace name will be ws-{output-id}-{workspace-index}
(let ((workspace-names '("browser" "development" "databases"
						 "communication" "development" "gaming"
						 "mail" "development" "media")))
  (for-each
   (lambda (output)
	 (for-each
	  (lambda (i)
		(workspace-add!
		 (make-workspace #:name (format #f "~a~a-~a"
										(output-id output)
										i
										(list-ref workspace-names (- i 1)))
						 #:layout (layout-manual-make-config)
						 #:output output)
		 #:focus #f))
	  (iota 9 1))

	 ;; remove default workspace
	 (workspace-remove! (car (output-workspaces output))))
   (manager-outputs *manager*)))

;; Bar position and geometry
(set! *statusbar-position* 'top)
(set! *statusbar-height* 32)
(set! *statusbar-margin-top* 0)
(set! *statusbar-margin-left* 0)
(set! *statusbar-margin-right* 0)
(set! *statusbar-border-radius* 0)
(set! *statusbar-bg-color* "#181825f0")

;; Custom modules
(define custom-icons
  '(("browser"       . "")   ; nf-md-firefox_browser
    ("development"   . "")   ; nf-fa-code
    ("databases"     . "")   ; nf-md-database
    ("communication" . "")   ; nf-md-message_text
    ("gaming"        . "")   ; nf-md-controller
    ("mail"          . "")   ; nf-md-email
    ("media"         . "")))  ; nf-md-play_circle

(define (get-all-workspace-names)
  "Collect unique workspace names across all manager outputs."
  (delete-duplicates
   (append-map (lambda (output)
                 (map workspace-name (output-workspaces output)))
               (manager-outputs *manager*))))

(define (make-workspace-custom-labels custom-icons)
  "Generate (ws-name . \"icon ws-name\") alist for all current workspaces."
  (map (lambda (ws)
         (let* ((key  (if (> (string-length ws) 3) (substring ws 3) ws))
                (icon (assoc-ref custom-icons key)))
           (cons ws (if icon (string-append icon " " ws) ws))))
       (get-all-workspace-names)))

(define my-workspaces
  (make-module-workspaces
   #:active-fg *statusbar-fg-color*
   #:custom-labels (make-workspace-custom-labels custom-icons)
   #:active-only? #t))

(define my-cpu
  (make-module-cpu
   #:interval 2
   #:warning-threshold 70
   #:critical-threshold 90))

(define my-ram
  (make-module-ram #:interval 2))

(define my-date
  (make-module-date
   #:formats '(" %a %b %d   %H:%M:%S")))

(define my-weather
  (make-module-weather #:city "")) ;; Auto-detect location

(define my-volume
  (make-module-custom
   #:id 'volume
   #:name "Audio"
   #:interval 2
   #:icon ""
   #:exec "wpctl get-volume @DEFAULT_AUDIO_SINK@ 2>/dev/null | awk '{print int($2*100)\"%\"}'"
   #:on-click "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"))

(define my-cpu-temp
  (make-module-cpu-temp))

(define my-keyboard
  (make-module-keyboard))

(define my-mpd
  (make-module-mpd))

(define my-net-speed
  (make-module-net-speed))

;; Arrange sections
(set! *statusbar-modules-left* (list my-workspaces 'window my-mpd))
(set! *statusbar-modules-center* (list my-date my-weather))
(set! *statusbar-modules-right* (list my-net-speed my-cpu-temp my-cpu my-ram my-volume my-keyboard 'battery))

;; Launch statusbar
(statusbar-enable!)

