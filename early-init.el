;;; early-init.el --- Basic settings for Emacs -*- lexical-binding: t -*-
;;; Commentary:
;;;
;;; This file is not a part of GNU Emacs.

;;; Code:

(setopt
  gc-cons-threshold (* 800000 20)           ;; Увеличим размер памяти для сборщика мусора в 20 раз
  inhibit-splash-screen t                   ;; Не показывать заставку
  inhibit-startup-buffer-menu t             ;; Выключить меню буферов при запуске
  inhibit-startup-screen t                  ;; Не показывать приветственный экран
  load-prefer-newer t                       ;; Если есть файл elc, но el новее, загрузить el-файл.
  read-process-output-max (* 10 1024 1024)) ;; 10 МБ для LSP, по умолчанию 65536 байт

(add-to-list 'default-frame-alist '(horisontal-scroll-bars . nil))
(add-to-list 'default-frame-alist '(menu-bar-lines . 0))
(add-to-list 'default-frame-alist '(tool-bar-lines . 0))
(add-to-list 'default-frame-alist '(vertical-scroll-bars . nil))

(when (fboundp 'menu-bar-mode)
  (setopt menu-bar-mode nil))

(when (fboundp 'tool-bar-mode)
  (setopt tool-bar-mode nil))

(provide 'early-init)
;;; early-init.el ends here
