(define-module (ebeem packages window-management)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix git)
  #:use-module (guix utils)
  #:use-module (guix build-system gnu)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages wm)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages zig-xyz))

(define-public gliver
  (package
    (name "gliver")
    (version "latest")
    (source
     (git-checkout
      (url "https://codeberg.org/ebeem/gliver.git")
      (branch "master")))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
      #~(list (string-append "PREFIX=" #$output)
              "GUILE_AUTO_COMPILE=0")
      #:modules `(((guix build guile-build-system)
                   #:select (target-guile-effective-version))
                  ,@%default-gnu-modules)
      #:imported-modules `((guix build guile-build-system)
                           ,@%default-gnu-imported-modules)
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'install 'patch-desktop-file
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* (string-append #$output
                                          "/share/wayland-sessions/"
                                          "gliver.desktop")
                (("Exec=river -c gliver")
                 (string-append
                  "Exec=" (assoc-ref inputs "river") "/bin/river -c " #$output
                  "/bin/gliver")))))
          (add-after 'install 'wrap-program
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((bin (string-append #$output "/bin"))
                     (version (target-guile-effective-version))
                     (guile-load-path
                      (string-append "/share/guile/site/" version))
                     (guile-load-compiled-path
                      (string-append "/lib/guile/" version "/site-ccache"))
                     (gcairo (assoc-ref inputs "guile-cairo")))
                (for-each
                 (lambda (program)
                   (wrap-program (string-append bin program)
                     `("GUILE_LOAD_PATH" prefix
                       (,(string-append gcairo guile-load-path)))
                     `("GUILE_LOAD_COMPILED_PATH"
                       prefix
                       (,(string-append gcairo guile-load-compiled-path)))))
                 '("/gliver" "/gliver-repl"))))))))
    (native-inputs (list guile-3.0-latest
                         pkg-config))
    (inputs (list guile-3.0-latest
                  guile-cairo
                  librsvg
                  libxkbcommon
                  pango
                  river
                  wayland
                  wayland-protocols))
    (home-page "https://codeberg.org/ebeem/gliver")
    (synopsis "Guile Scheme Wayland window manager based on River")
    (description
     "Gliver is a keyboard-driven & manually tiling window manager using River
written in Guile Scheme. It attempts to be highly customizable while relying
 entirely on the keyboard for input.")
    (license license:gpl3+)))
