;;; init.el --- Emacs configuration entry point -*- lexical-binding: t; -*-

;; Emacs 31.1 では `emacs --init-directory=/path/to/config' で設定ディレクトリを
;; 差し替えられる。`emacs -q -l /path/to/init.el' のように直接読み込む場合にも
;; 対応するため、`load-file-name' から `user-emacs-directory' を設定しておく。
;;
;; 以降の設定ファイルでは `user-emacs-directory' の値を直接記述せず、
;; (locate-user-emacs-file "path/to/file.el") のように記述する。
(when load-file-name
  (setq user-emacs-directory (file-name-directory load-file-name)))

;; custom で定義される変数を書いておくファイル
;; 基本的に custom は使わずに、
;;   1) パッケージの設定は use-package の仕組みで行う
;;   2) Emacs 標準機能の設定は分割した init ファイルで行う
;; ただし、custom を使ったときに init.el が荒れないように対策として書いておく。
;; （package.el が package-selected-packages をここへ保存することがある）
(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file t)

;; ---------------------------------------------------------------------------
;; パッケージ管理
;;
;; Emacs 31.1 に組み込まれている package.el と use-package を使う。
;; straight.el のような外部ブートストラップは不要。
;;
;;   - ELPA / NonGNU ELPA / MELPA のパッケージ
;;       (use-package foo)          ; use-package-always-ensure で自動導入
;;       (use-package foo :ensure t)
;;   - Git リポジトリから直接導入 (package-vc)
;;       (use-package foo :vc (:url "https://github.com/...") :rev "...")
;;   - Emacs 組み込み / ローカルの elisp
;;       (use-package foo :ensure nil)
;;       ;; Emacs 31 の user-lisp/ に置いたローカルパッケージも :ensure nil。
;;       ;; user-lisp/ は起動時に load-path 登録・autoload 抽出される。
;;
;; 更新は M-x package-upgrade-all、不要パッケージの整理は
;; M-x package-autoremove で行う。
;; ---------------------------------------------------------------------------
(require 'package)
(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/")))

(require 'use-package)
(require 'use-package-ensure)

;; 明示的に :ensure nil や :ensure <package> と書かない限り、
;; use-package で宣言したパッケージを package.el で自動導入する。
;; （組み込みパッケージは package-installed-p が t を返すので何もしない）
(setq use-package-always-ensure t)

;; ---------------------------------------------------------------------------
;; 設定ファイルの読み込み
;;
;; `inits/' 以下のファイルを旧 init-loader と同じ規約で読み込む。
;;   - NN-*.el                              : 番号順に読み込む
;;   - windows-*.el / cocoa-emacs-*.el / linux-*.el : 対応 OS でのみ読み込む
;; ---------------------------------------------------------------------------
(defun my-load-init-files ()
  "Load configuration files from the `inits' directory."
  (let* ((dir (locate-user-emacs-file "inits/"))
         (platform-regexp
          (pcase system-type
            ('windows-nt "\\`windows-")
            ('darwin     "\\`cocoa-emacs-")
            ('gnu/linux  "\\`linux-")
            (_ nil)))
         (regexps (delq nil (list "\\`[[:digit:]]\\{2\\}-" platform-regexp))))
    (dolist (regexp regexps)
      (let (loaded)
        (dolist (file (directory-files dir t regexp))
          ;; 同じ名前の .el と .elc が並んでいても一度だけ読み込む。
          ;; 拡張子を除いて load すると `load-prefer-newer' に従って
          ;; .elc / .el の適切な方が選ばれる。
          (let ((base (file-name-sans-extension file)))
            (unless (member base loaded)
              (push base loaded)
              (condition-case err
                  (load base nil 'nomessage)
                (error
                 (display-warning 'init
                                  (format "Error loading %s: %s"
                                          file (error-message-string err))
                                  :error))))))))))

(my-load-init-files)

;; Emacs サーバーを起動し、emacsclient から既存の Emacs を利用できるようにする。
;; デーモンとして起動した場合やバッチモードでは不要なので起動しない。
(require 'server)
(unless (or noninteractive (daemonp) (server-running-p))
  (server-start))

(provide 'init)
;;; init.el ends here
