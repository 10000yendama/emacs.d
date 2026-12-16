;;; early-init.el --- Early initialization -*- lexical-binding: t; -*-

;; Emacs 31 は最初のフレームを作る前にこのファイルを読み込む。
;; GUI 部品をここで無効にして、起動時のちらつきを防ぐ。
;; （`-q -l init.el' のように直接 init.el を読む場合は inits/20-common.el 側でも設定する）
(tool-bar-mode -1)
(menu-bar-mode -1)

;; user-lisp/ や inits/ の .el を編集したときに、古い .elc が
;; 読み込まれないようにする。
(setq load-prefer-newer t)
