;;; early-init.el --- Basic settings for Emacs -*- lexical-binding: t -*-
;;; Commentary:
;;;
;;; This file is not a part of GNU Emacs.

;;; Code:

;; Меню не нужно
(setopt menu-bar-mode nil)

;; Полосы прокрутки не нужны
(setopt scroll-bar-mode nil)

;; Панель инструментов не нужна
(when (fboundp 'tool-bar-mode)
  (setopt tool-bar-mode nil))

;; Вывод подсказок в графической среде не нужен
(when (fboundp 'tooltip-mode)
  (setopt tooltip-mode nil)) ;; Отключить использование GUI для вывода подсказок

;; Настроим архивы:
(require 'package)
(add-to-list 'package-archives '("gnu" . "https://elpa.gnu.org/packages/") t)
(add-to-list 'package-archives '("nongnu" . "https://elpa.nongnu.org/nongnu/") t)
(setopt package-archive-priorities ;; Приоритеты архивов: чем выше, тем лучше.
  '(
     ("gnu" . 2)
     ("nongnu" . 1))
  package-native-compile t ;; Компиляция пакетов в нативный код при установке
  package-vc-register-as-project nil)
(package-initialize)


;; Всякое разное
(setopt
  gc-cons-threshold (* 800000 20)           ;; Увеличим размер памяти для сборщика мусора в 20 раз
  inhibit-splash-screen t                   ;; Не показывать заставку
  inhibit-startup-buffer-menu t             ;; Выключить меню буферов при запуске
  inhibit-startup-screen t                  ;; Не показывать приветственный экран
  load-prefer-newer t                       ;; Если есть файл elc, но el новее, загрузить el-файл.
  read-process-output-max (* 10 1024 1024)) ;; 10 МБ для LSP, по умолчанию 65536 байт

(provide 'early-init)
;;; early-init.el ends here
