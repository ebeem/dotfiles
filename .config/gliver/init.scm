;;; Example Gliver Configuration
;;; ~/.config/gliver/init.scm
;;;
;;; This file is loaded by Gliver at startup. It is a Guile Scheme
;;; program with access to all Gliver APIs.

(use-modules (gliver core)
             (gliver contrib commands)
			 (gliver contrib layout manual)
			 (gliver contrib keybindings gliver)
			 (gliver contrib ui wallpaper wallpaper-basic)
			 (gliver contrib ui container container-border)
			 (gliver contrib ui container container-tab-indicator)

			 ;; optional deps
			 (gliver contrib ui overlay which-key)
             (gliver contrib ui gleui)
             (gliver contrib ui statusbar)
			 (gliver contrib workspaces workspace-group)
			 (srfi srfi-1)
			 (srfi srfi-2))

(set! *terminal* "foot")
(set! *theme-font* "Iosevka Nerd Font Bold")
(set! *wallpaper* "~/.wallpapers/fixed/flat-16.png")
(set! *wallpaper-mode* 'fill)
(set! *keyboard-layouts* '("us" "ara"))
(set! *workspace-grid-rows* 3)
(wallpaper-enable!)

;; set log-level to 'debug (can also be 'info, 'warning, 'error)
(log-level-set! 'debug)
(log-info "Loading init.scm configuration")
(spawn "/usr/lib/polkit-gnome/polkit-gnome-authentication-agent-1"
       '("polkit-gnome-authentication-agent-1"))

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
;; in this snippet each workspace name will be {output-id}{workspace-index}-{workspace-name}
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

(container-tab-indicator-enable!)

;; group workspaces by index
(workspace-group-enable!)

;; enable statusbar and select proper output after output creation
(define (on-output-created output)
  "Invoked when an <output> record is created.
Parameters: (OUTPUT)
  - OUTPUT: <output> record."
  (unless *statusbar-enabled*
	(statusbar-enable!)
	(let* ((outputs (manager-outputs *manager*))
		   (outputs-count (length outputs))
		   (primary-output (list-ref outputs
									 (quotient (- outputs-count 1) 2))))
	  (when primary-output
		;; custom modules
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

		(define mworkspaces
		  (make-module-workspaces
		   #:active-fg *statusbar-fg-color*
		   #:custom-labels (make-workspace-custom-labels custom-icons)
		   #:active-only? #t))

		(define bar-primary
		  (make-statusbar
		   #:position 'top
		   #:height 32
		   #:margin-top 0
		   #:margin-left 0
		   #:margin-right 0
		   #:border-radius 0
		   #:modules-left (list mworkspaces 'mpd)
		   #:modules-center (list 'date 'weather)
		   #:modules-right (list 'net-speed 'cpu-temp 'cpu 'ram 'volume 'keyboard 'battery)
		   #:output primary-output))

		(log-info "setting statusbar")))))
(gliver-hook-add! *output-created-hook* 'on-output-created 0)

