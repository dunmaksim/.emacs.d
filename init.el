;;; init.el --- Dunaevsky Maxim GNU EMACS config -*- lexical-binding: t; -*-
;;; Commentary:
;;; Настройки EMACS для работы техническим писателем.

;;; Code:

;;; Здесь находятся настройки базовой функциональности Emacs.
;;; Даже если будут какие-то проблемы со сторонними пакетами, этот код всё
;;; равно будет выполнен.
;;; По этой же причине здесь нет ничего, что могло бы сломаться.


;; Кастомные настройки загрузим сразу же, чтобы потом переопределить
(require 'custom)
(setopt custom-file
  (expand-file-name
    (convert-standard-filename "custom.el")
    user-emacs-directory)) ;; Файл для сохранения пользовательских настроек, сделанных в customize.
(when (file-exists-p custom-file)
  (load custom-file))


(when (fboundp 'tooltip-mode)
  (setopt tooltip-mode nil)) ;; Вывод подсказок в графической среде не нужен


(set-face-attribute 'default nil :height 180) ;; Размер шрифта в типографских пунктах

(defconst init-el-preferred-fonts
  '("Lilex"
    "SauceCodePro NFP"
    "FiraCode Nerd Font Mono"
    "Fira Code"
    "DejaVu Sans Mono Nerd"
    "DejaVu Sans Mono"
    "Source Code Pro"
    "Consolas"))

(defun init-el-set-fonts (&optional frame)
  "Настройки для работы Emacs в графическом режиме.
FRAME — название настраиваемого фрейма."
  (when (display-graphic-p frame)
    (let* ((font-families (font-family-list))
            (preferred-font-family
              (seq-find (lambda (font) (member font font-families))
                init-el-preferred-fonts)))
      (when preferred-font-family
        (set-face-attribute
          'default  ;; Font Face по умолчанию
          nil       ;; Применить ко всем фреймам
          :family preferred-font-family)))))

;; Правильный способ определить, что EMACS запущен в графическом режиме. Подробнее здесь:
;; https://emacsredux.com/blog/2022/06/03/detecting-whether-emacs-is-running-in-terminal-or-gui-mode/
(add-to-list 'after-make-frame-functions 'init-el-set-fonts)
(add-hook 'after-init-hook 'init-el-set-fonts)

;; Отображать шрифты красиво, используя Font Face's
(global-font-lock-mode t)


;; Определение пути к каталогу с исходным кодом
;; Исходный код нужен для тех случаев, когда хочется посмотреть код пакета
;; или ядра Emacs.
(when (string-equal system-type "gnu/linux")
  (message "Используется ОС на базе GNU/Linux")
  ;; Поищем исходный код в /usr/share/emacs/X.Y/src/, где X и Y мажорная и
  ;; минорная версия Emacs соответственно.
  (let ((emacs-source-path (format "/usr/share/emacs/%d.%d/src/"
                             emacs-major-version
                             emacs-minor-version)))
    ;; Проверим, существует ли каталог
    (if (file-directory-p emacs-source-path)
      ;; Проверяем, пуст ли каталог
      (if (directory-empty-p emacs-source-path)
        ;; Каталог пуст
        (message "Каталог %s пуст." emacs-source-path)
        ;; Каталог не пуст
        (progn
          (setopt source-directory emacs-source-path)
          (message "Исходный код обнаружен в каталоге %s" emacs-source-path)))
      ;; Каталог не существует
      (message "Каталог %s не существует." emacs-source-path))))

;; Настраиваем порядок выравнивания для текста слева направо
;; Это должно увеличить производительность на больших буферах.
(setq-default
  bidi-display-reordering 'left-to-right
  bidi-paragraph-direction 'left-to-right)

(setopt
  bidi-inhibit-bpa t                                ;; Выключить поддержку двунаправленных текстов
  case-fold-search t                                ;; Игнорировать регистр при поиске.
  completion-ignore-case t                          ;; Игнорировать регистр при автодополнении
  create-lockfiles nil                              ;; Не создавать lock-файлы
  cursor-in-non-selected-windows nil                ;; Отключить курсор в неактивных окнах
  cursor-type 'bar                                  ;; Курсор в виде вертикальной черты
  default-input-method "russian-computer"           ;; Метод ввода по умолчанию
  default-transient-input-method "russian-computer" ;; Временный метод ввода
  delete-by-moving-to-trash t                       ;; Удалять файлы в Корзину
  highlight-nonselected-windows nil                 ;; Не подсвечивать неактивные окна
  inhibit-compacting-font-caches t                  ;; Не сжимать шрифты в памяти
  inhibit-startup-echo-area-message user-login-name
  initial-scratch-message nil                       ;; Пустой буфер *scratch*
  initial-major-mode 'text-mode                     ;; Режим по умолчанию
  kill-buffer-delete-auto-save-files t              ;; Удалять файлы автосохранения при закрытии буфера
  long-line-threshold (* 50000 2)                   ;; Вдвое увеличим порог, 50000 — это по умолчанию
  major-mode 'text-mode                             ;; Текстовый режим для новых буферов по умолчанию.
  read-answer-short t                               ;; Быстрый ввод ответов на вопросы (не аналог yes-or-no-p
  read-buffer-completion-ignore-case t              ;; Игнорировать регистр при вводе названия буфера
  read-extended-command-predicate #'command-completion-default-include-p ;; Скрыть команды, которые нельзя выполнить в буфере
  read-file-name-completion-ignore-case t           ;; Игнорировать регистр при вводе имён файлов
  redisplay-skip-fontification-on-input t           ;; Не обновлять буфер, если происходит ввод
  sentence-end-double-space nil                     ;; Устаревшее требование
  standard-indent 4                                 ;; Отступ по умолчанию
  tab-always-indent 'complete                       ;; Если можно — выровнять текст, иначе — автодополнение.
  use-dialog-box nil                                ;; Диалоговые окна ОС не нужны
  use-file-dialog nil                               ;; Файловые диалоги тоже не нужны
  use-short-answers t                               ;; Краткие ответы вместо длинных
  user-full-name "Dunaevsky Maxim"                  ;; Имя пользователя
  user-mail-address "dunmaksim@yandex.ru"           ;; Адрес электронной почты
  vc-follow-symlinks t)                             ;; Переходить по ссылкам без лишних вопросов


;; Буфер *scratch* не нужен, если вы не программист Emacs Lisp
(defun init-el-kill-scratch (&optional _frame)
  "Закрыть буфер FRAME при запуске редактора или подключении клиента.
На самом деле всё равно есть FRAME или нет: мы будем убивать *scratch*."
  (when (get-buffer "*scratch*")
    (kill-buffer "*scratch*")))
(add-hook 'after-init-hook 'init-el-kill-scratch)
(add-hook 'server-after-make-frame-hook 'init-el-kill-scratch)

;; Уменьшим значение для сборщика мусора
(add-hook 'after-init-hook (lambda () (setopt gc-cons-threshold (* 800000 10))))


;; Изменим некоторые привязки клавиш по умолчанию
(require 'keymap)
(keymap-global-unset "M-,")     ;; Такие маркеры не нужны
(keymap-global-unset "C-z")     ;; Такой Ctrl+Z нам не нужен
(keymap-global-unset "C-x C-z") ;; `suspend-emacs' тоже не нужен
(keymap-global-unset "C-x C-p") ;; `mark-page' не нужна, часто конфликтует с Projectile

;; Отключим Ctrl+PgUp и Ctrl+PgDn
(keymap-global-unset "C-<next>")
(keymap-global-unset "C-<prior>")


;; Включим вставку знаков через C-x C-8.
(keymap-global-set "C-x C-8" 'insert-char)

;; Вставка длинного тире по нажатию [C-x 8 d] (dash)
(keymap-global-set "C-x 8 d" (lambda () (interactive) (insert "—")))


;; Настройка источников пакетов и компиляции
(require 'package)
(add-to-list 'package-archives '("gnu" . "https://elpa.gnu.org/packages/") t)
(add-to-list 'package-archives '("nongnu" . "https://elpa.nongnu.org/nongnu/") t)
(setopt
  package-archive-priorities '(("gnu" . 2)  ;; Приоритеты архивов: чем выше, тем лучше.
                               ("nongnu" . 1))
  package-native-compile t ;; Компиляция пакетов в нативный код при установке
  package-vc-register-as-project nil) ;; Если пакет установлен через VC, не надо добавлять его в проекты
(package-initialize)


(unless package-archive-contents
  (with-demoted-errors "Ошибка обновления списка пакетов: %s."
    (package-refresh-contents)))


(defun init-el-upgrade-builtin-package (package)
  "Обновление встроенного пакета PACKAGE."
  (message "Package %s" package)
  (when (and
          (package-built-in-p package)
          (alist-get package package-alist))
    (message "Obsolete builtin package %s" package)
    (with-demoted-errors "Ошибка обновления встроенного пакета %S:"
      (message "Update obsolete package %s" package)
      (package-upgrade package))))


;; Проверяем наличие пакета `use-package'.
;; В новых версиях Emacs он встроенный, но в старых его может не быть.
(unless (package-installed-p 'use-package)
  (with-demoted-errors "Ошибка установки `use-package': %s"
    (package-install 'use-package t)))

(init-el-upgrade-builtin-package 'use-package)

;; ;; Если `use-package' встроенный, обновим из архива GNU ELPA.
;; (unless (alist-get 'use-package package-alist)
;;   (with-demoted-errors "Ошибка обновления `use-package': %s"
;;     (package-upgrade 'use-package)))

(require 'use-package)

;; Настройки отладочного режима
(when init-file-debug
  (setopt
    debug-on-error t                 ;; Автоматически перейти в режим отладки при ошибках.
    use-package-compute-statistics t ;; Сбор статистики `use-package'
    use-package-expand-minimally t   ;; Минимальное раскрытие кода.
    use-package-verbose t))          ;; Подробный режим работы `use-package'.


;; 📦 ABBREV-MODE
;; Встроенный пакет.
;; Использование аббревиатур -- фрагментов текста, которые при вводе
;; определённой последовательности символов заменяются на другую.
(use-package abbrev
  :hook
  (asciidoc-ts-mode . abbrev-mode)
  (markdown-mode . abbrev-mode)
  (rst-mode . abbrev-mode))


;; 📦 ANSI-COLOR
(use-package ansi-color
  :custom
  (ansi-color-for-compilation-mode t "Расцветка буфера *compile*")
  :hook
  (compilation-filter . ansi-color-compilation-filter))


;; 📦 AUTOREVERT
;; Встроенный пакет.
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Auto-Revert.html
;; Автоматическое обновление буферов.
;; По умолчанию `global-auto-revert-mode' работает только с файловыми
;; буферами.
(use-package autorevert
  :custom
  (auto-revert-check-vc-info t "Автоматически обновлять статусную строку при использовании VCS")
  (global-auto-revert-non-file-buffers t "Не только файловые буферы, но и IBuffer, Dired и т. д.")
  :config (global-auto-revert-mode t))


;; 📦 CALENDAR
;; Встроенный пакет
(use-package calendar
  :custom
  (calendar-week-start-day 1 "Начнём неделю с понедельника."))


;; 📦 CHECKDOC
;; Встроенный пакет для проверки строк документации.
(use-package checkdoc
  :custom
  (checkdoc-minor-mode-string " CheckDoc")
  :hook
  (lisp-data-mode . checkdoc-minor-mode))


;; 📦 COMP-RUN
;; Встроенный пакет для управления настройками компиляции
(use-package comp-run
  :custom
  (native-comp-async-report-warnings-errors 'silent "Проблемы нативной компиляции — не мои проблемы, не надо их показывать."))


;; 📦 COMPAT
;; Встроенный пакет, реализующий новый API для старых версий Emacs
(use-package compat
  :pin gnu
  :init
  (unless (alist-get 'compat package-alist)
    (with-demoted-errors "Ошибка обновления пакета `compat': %s"
      (package-upgrade 'compat))))


;; 📦 COMPILE
;; Всё, что связано с компиляцией.
(use-package compile
  :custom
  (compilation-read-command nil "Будем запрашивать команду только один раз.")
  (compilation-scroll-output 'first-error "Остановимся на первой ошибке."))


;; ;; 📦 COMPLETION-PREVIEW
;; ;; Встроенный пакет, показывающий вариант автозавершения прямо в строке
;; (when (package-installed-p 'completion-preview) ;; В старых версиях этого пакета ещё нет
;;   (use-package completion-preview
;;     :config (global-completion-preview-mode t)))


;; 📦 CONF-MODE
;; Встроенный пакет.
;; Основной режим для редактирования конфигурационных файлов INI/CONF
(use-package conf-mode
  :mode
  ("\\.env\\'" . conf-mode)
  ("\\.flake8\\'" . conf-mode)
  ("\\.pylintrc\\'" . conf-mode))


;; 📦 CUS-EDIT
;; Встроенный пакет для управления настройками кастомизации
(use-package cus-edit
  :custom
  (custom-buffer-done-kill t "Закрывать буферы customize при выходе из них"))


;; 📦 CUSTOM
;; Встроенный пакет для управления настройками кастомизации
(use-package custom
  :custom
  (custom-safe-themes t "Все темы считаем безопасными"))


;; 📦 DELSEL
;; Встроенный пакет для управления удалением выделенного текста.
(use-package delsel
  :config (delete-selection-mode t)) ;; Удалять выделенный фрагмент при вводе текста


;; 📦 DESKTOP
;; Сохранение состояния Emacs между сессиями.
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Saving-Emacs-Sessions.html
(use-package desktop
  :custom
  (desktop-load-locked-desktop t "Загрузка файла .desktop даже если он заблокирован.")
  (desktop-save t "Сохранять список открытых буферов, файлов и т. д. без лишних вопросов.")
  :config
  ;; Буферы с этими режимами мы сохранять не будем
  (add-to-list 'desktop-modes-not-to-save 'dired-mode)
  (add-to-list 'desktop-modes-not-to-save 'image-mode)
  (add-to-list 'desktop-modes-not-to-save 'treesit-explore-mode)
  (desktop-save-mode t))


;; 📦 DIRED
;; Встроенный пакет для работы с файлами и каталогами.
(use-package dired
  :custom
  (dired-auto-revert-buffer t "Обновлять содержимое при повторном переходе в каталог")
  (dired-free-space 'separate "Информация о занятом и свободном месте в отдельной строке")
  ;; Без этой настройки при каждой смене каталога Dired будет создавать новый буфер
  (dired-kill-when-opening-new-dired-buffer t "Удалять буфер при переходе в другой каталог")
  ;; Дополнительные параметры вызова команды ls
  (dired-listing-switches "-l --human-readable --all --group-directories-first --dired")
  (dired-recursive-copies 'always "Всегда копировать каталоги рекурсивно.")
  (dired-recursive-deletes 'always "Не задавать лишних вопросов при удалении не-пустых каталогов")
  :hook
  (dired-mode . dired-hide-details-mode))


;; 📦 DISPLAY-LINE-NUMBERS-MODE
;; Встроенный пакет для показа номеров строк
(use-package display-line-numbers
  :hook
  (asciidoc-ts-mode . display-line-numbers-mode)
  (c-mode . display-line-numbers-mode)
  (conf-mode . display-line-numbers-mode)
  (css-base-mode . display-line-numbers-mode)
  (csv-mode . display-line-numbers-mode)
  (dockerfile-ts-mode . display-line-numbers-mode)
  (haml-mode . display-line-numbers-mode)
  (js-base-mode . display-line-numbers-mode)
  (json-ts-mode . display-line-numbers-mode)
  (lisp-data-mode . display-line-numbers-mode)
  (makefile-mode . display-line-numbers-mode)
  (markdown-mode . display-line-numbers-mode)
  (nxml-mode . display-line-numbers-mode)
  (po-mode . display-line-numbers-mode)
  (python-base-mode . display-line-numbers-mode)
  (rst-mode . display-line-numbers-mode)
  (ruby-base-mode . display-line-numbers-mode)
  (rust-mode . display-line-numbers-mode)
  (sed-mode . display-line-numbers-mode)
  (sgml-mode . display-line-numbers-mode)
  (sh-base-mode . display-line-numbers-mode)
  (tex-mode . display-line-numbers-mode)
  (yaml-ts-mode . display-line-numbers-mode))


;; 📦 DOCKERFILE-TS-MODE
;; Встроенный пакет на базе TreeSitter для работы с Dockerfile.
(use-package dockerfile-ts-mode
  :defer t
  :mode ("Containerfile\\'" . dockerfile-ts-mode))


;; 📦 ELECTRIC-INDENT MODE
;; Встроенный пакет для управления автоматическими отступами.
;; ЖЫЗНЬ БЕЗ ELECTRIC-INDENT-MODE:
;; (use-package name
;; :ensure t
;; :pin gnu)
;;
;; ЖЫЗНЬ С ELECTRIC-INDENT-MODE:
;; (use-package name
;;   :ensure t
;;   :pin gnu)
;;
;; Примечание: локальный режим нужно включать с аргументом
(use-package electric
  :config
  (defun init-el-electric-indent-local-mode ()
    (electric-indent-local-mode t))
  :hook
  (lisp-data-mode . init-el-electric-indent-local-mode)
  (markdown-mode . init-el-electric-indent-local-mode)
  (nxml-mode . init-el-electric-indent-local-mode)
  (python-base-mode . init-el-electric-indent-local-mode)
  (rst-mode . init-el-electric-indent-local-mode)
  (ruby-base-mode . init-el-electric-indent-local-mode)
  (rust-mode . init-el-electric-indent-local-mode)
  (sgml-mode . init-el-electric-indent-local-mode)
  (typescript-base-mode . init-el-electric-indent-local-mode))


;; 📦 ELEC-PAIR MODE
;; Встроенный пакет.
;; Автоматически вставляет при вводе одной скобки или кавычки парную ей. Если
;; выделен регион, то в скобки обрамляется он.
(use-package elec-pair
  :config
  (add-to-list 'electric-pair-pairs '(?\( . ?\))) ;; ()
  (add-to-list 'electric-pair-pairs '(?\[ . ?\])) ;; []
  (add-to-list 'electric-pair-pairs '(?{ . ?}))   ;; {}
  (add-to-list 'electric-pair-pairs '(?« . ?»))   ;; «»
  (add-to-list 'electric-pair-pairs '(?‘ . ?’))   ;; ‘’
  (add-to-list 'electric-pair-pairs '(?‚ . ?‘))   ;; ‚‘
  (add-to-list 'electric-pair-pairs '(?“ . ?”))   ;; “”)
  (defun init-el-electric-pair-local-mode ()
    (electric-pair-local-mode t))
  :hook
  (asciidoc-ts-mode . init-el-electric-pair-local-mode)
  (conf-mode . init-el-electric-pair-local-mode)
  (css-base-mode . init-el-electric-pair-local-mode)
  (js-base-mode . init-el-electric-pair-local-mode)
  (json-ts-mode . init-el-electric-pair-local-mode)
  (lisp-data-mode . init-el-electric-pair-local-mode)
  (markdown-mode . init-el-electric-pair-local-mode)
  (nxml-mode . init-el-electric-pair-local-mode)
  (org-mode . init-el-electric-pair-local-mode)
  (python-base-mode . init-el-electric-pair-local-mode)
  (ruby-base-mode . init-el-electric-pair-local-mode)
  (rust-mode . init-el-electric-pair-local-mode)
  (sed-mode . init-el-electric-pair-local-mode)
  (sgml-mode . init-el-electric-pair-local-mode)
  (tex-mode . init-el-electric-pair-local-mode)
  (yaml-ts-mode . init-el-electric-pair-local-mode))


;; 📦 FACE-REMAP
;; Встроенный пакет.
;; Отображение шрифтов в графическом режиме.
(use-package face-remap
  :custom
  (text-scale-mode-step 1.1 "Шаг увеличения масштаба"))


;; 📦 FILES
;; Это встроенный пакет для управления файлами
(use-package files
  :custom
  (backup-inhibited t "Отключить создание резервных копий на уровне буфера.")
  (confirm-kill-processes nil "Прерывать процессы без лишних вопросов.")
  (delete-old-versions t "Удалять старые резервные копии файлов без лишних вопросов")
  (enable-local-variables :all "Считать все переменные из файлов `.dir-locals.el' безопасными")
  (large-file-warning-threshold (* 100 1024 1024) "Предупреждение при открытии файлов больше 100 МБ (по умолчанию — 10 МБ)")
  (make-backup-files nil "Резервные копии не нужны, у нас есть VCS")
  (require-final-newline t "Требовать новую строку в конце файлов")
  (save-abbrevs 'silently "Сохранять аббревиатуры без лишних вопросов"))


;; 📦 FILL-COLUMN
;; Встроенный пакет.
;; Отображение рекомендуемой границы символов.
(use-package display-fill-column-indicator
  :custom
  (fill-column 120 "По умолчанию 70, что мало")
  :hook
  (js-base-mode . display-fill-column-indicator-mode)
  (lisp-data-mode . display-fill-column-indicator-mode)
  (python-base-mode . display-fill-column-indicator-mode)
  (rust-mode . display-fill-column-indicator-mode)
  (yaml-ts-mode . display-fill-column-indicator-mode))


;; 📦 FLYMAKE
;; Встроенный пакет для работы со статическими анализаторами.
(use-package flymake
  :pin gnu
  :init
  (unless (alist-get 'flymake package-alist)
    (with-demoted-errors "Ошибка обновления Flymake: %s"
      (package-upgrade 'flymake)))
  :bind
  (:map emacs-lisp-mode-map
    ("M-n" . flymake-goto-next-error)
    ("M-p" . flymake-goto-prev-error))
  :hook
  (lisp-data-mode . flymake-mode))


;; 📦 FRAME
;; Встроенный пакет для управления фреймами.
(use-package frame
  :custom
  (window-divider-default-places 't "Разделители окон со всех сторон (по умолчанию только справа)")
  (window-divider-default-right-width 3  "Ширина в пикселях для линии-разделителя окон")
  (frame-resize-pixelwise t "Размер фреймов считать по пикселям а не по символам")
  :bind
  (:map global-map
    ("C-x O" . previous-window-any-frame) ;; Перейти в предыдущее окно
    ;; Перейти в следующее окно
    ("C-x o" . next-window-any-frame)
    ("M-O" . previous-window-any-frame)
    ("M-o" . next-window-any-frame))
  :config
  (undelete-frame-mode t)  ;; Разрешаем отменять закрытие фреймов
  (window-divider-mode t)) ;; Разделитель между окнами


;; 📦 GO-TS-MODE
;; Встроенный пакет для поддержки языка Golang
(use-package go-ts-mode
  :defer t)


;; 📦 GOTO-ADDRESS-MODE
;; Встроенный пакет.
;; Подсвечивает ссылки и позволяет переходить по ним с помощью [C-c RET].
;; Возможны варианты (зависит от основного режима).
(use-package goto-addr
  :hook
  (asciidoc-ts-mode . goto-address-mode)
  (lisp-data-mode . goto-address-mode)
  (markdown-mode . goto-address-mode)
  (rst-mode . goto-address-mode)
  (sgml-mode . goto-address-mode))


;; 📦 GREP
;; Встроенный пакет для поиска с помощью `grep'.
(use-package grep
  :config
  (add-to-list 'grep-find-ignored-directories "node_modules")
  :bind
  (:map global-map ("<f6>" . find-grep)))


;; 📦 HL-LINE-MODE
;; Подсветка активной строки.
(use-package hl-line
  :config (global-hl-line-mode t))


;; 📦 HTML-TS-MODE
;; Встроенный пакет для работы с HTML и SGML.
(use-package html-ts-mode
  :defer t)


;; 📦 IBUFFER
;; Встроенный пакет для удобной работы с буферами.
;; По нажатию F2 выводит список открытых буферов.
(use-package ibuffer
  :custom
  (ibuffer-formats '((
                       mark      ;; Отметка
                       modified  ;; Буфер изменён?
                       read-only ;; Только чтение?
                       locked    ;; Заблокирован?
                       " "
                       (name 30 40 :left :elide) ;; Имя буфера
                       " "
                       (mode 8 -1 :left)         ;; Активный режим: от 8 знаков по умолчанию, при необходимости увеличить
                       " "
                       filename-and-process)     ;; Имя файла и процесс
                      ;; Сокращённый формат
                      (mark      ;; Отметка?
                        " "
                        (name 30 -1) ;; Имя буфера: 30 знака, при необходимости — расширить на сколько нужно
                        " "
                        filename)))  ;; Имя файла
  (ibuffer-default-sorting-mode 'major-mode "Сортировать файлы по основному режиму")
  (ibuffer-display-summary nil "Не показывать строку ИТОГО")
  (ibuffer-eliding-string "…" "Если строка не уместилась, показать этот знак")
  (ibuffer-expert t "Не запрашивать подтверждение для опасных операций")
  (ibuffer-shrink-to-minimum-size t "Минимальный размер буфера по умолчанию")
  (ibuffer-truncate-lines nil "Не обкусывать длинные строки")
  (ibuffer-use-other-window t "Открывать буфер *Ibuffer* в отдельном окне")
  :init
  (defalias 'list-buffers 'ibuffer "Замена стандартной функции на ibuffer.")
  :bind
  (:map global-map ("<f2>" . ibuffer)))


;; 📦 IBUF-EXT
;; Встроенный пакет с дополнительными настройками `ibuffer'.
(use-package ibuf-ext
  :functions ibuffer-switch-to-saved-filter-groups
  :custom
  (ibuffer-saved-filter-groups ;; Группы по умолчанию
    '(("default"
        ("Dired" (mode . dired-mode))
        ("Emacs Lisp" (derived-mode . lisp-data-mode))
        ("Org" (mode . org-mode))
        ("AsciiDoc" (mode . asciidoc-ts-mode))
        ("Markdown" (derived-mode . markdown-mode))
        ("ReStructured Text" (mode . rst-mode))
        ("CONF / INI" (derived-mode . conf-mode))
        ("XML" (mode . nxml-mode))
        ("YAML" (mode . yaml-ts-mode))
        ("Makefile" (derived-mode . makefile-mode))
        ("Python" (derived-mode . python-base-mode))
        ("Ruby" (derived-mode . ruby-base-mode))
        ("Rust" (derived-mode . rust-mode))
        ("SSH keys" (name . "\\.pub\\'"))
        ("Shell-script" (derived-mode . sh-base-mode))
        ("SQL" (mode . sql-mode))
        ("Web" (or
                 (derived-mode . sgml-mode)
                 (mode . json-ts-mode)
                 (derived-mode . js-base-mode)))
        ("Magit" (or
                   (mode . magit-diff-mode)
                   (mode . magit-log-mode)
                   (mode . magit-status-mode)
                   (name . "\\*magit\\*")
                   (name . "git-monitor")))
        ("Commands" (or
                      (derived-mode . compilation-mode)
                      (mode . eshell-mode)
                      (mode . shell-mode)
                      (mode . term-mode)))
        ("Emacs" (or
                   (name . "\\*scratch\\*")
                   (name . "\\*Messages\\*")
                   (name . "\\*Customize\\*")
                   (name . "\\*Help\\*")
                   (name . "\\*Echo\\*")
                   (name . "\\*Minibuf\\*"))))))
  (ibuffer-show-empty-filter-groups nil) ;; Не показывать пустые группы
  :hook
  (ibuffer-mode . ibuffer-auto-mode)
  (ibuffer-mode . (lambda () (ibuffer-switch-to-saved-filter-groups "default"))))


;; 📦 IMENU
(use-package imenu
  :custom
  (imenu-auto-rescan t)) ;; Всегда пересканировать буферы для обнаружения новых элементов


;; 📦 JAVA
;; Встроенный пакет для работы с Java.
(use-package java-ts-mode
  :defer t)


;; 📦 JS-MODE
;; Встроенный пакет для работы с JavaScript.
(use-package js
  :defer t
  :custom
  (js-chain-indent t "Выравнивание при цепочке вызовов через точку.")
  (js-indent-level 2 "Отступ в 2 пробела, а не 4 (по умолчанию).")
  (js-switch-indent-offset 2 "Отступ в 2 пробела для switch/case."))


;; 📦 JSONRPC
;; https://elpa.gnu.org/packages/jsonrpc.html
;; Пакет для работы с JSON. Зависимость Eglot.
(use-package jsonrpc
  :pin gnu
  :init
  (unless (alist-get 'jsonrpc package-alist)
    (with-demoted-errors "Ошибка обновления `json-rpc': %s"
      (package-upgrade 'jsonrpc))))


;; 📦 JSON-TS-MODE
;; Встроенный пакет для работы с JSON через TreeSitter
(use-package json-ts-mode
  :defer t
  :mode ("\\.json" . json-ts-mode))


;; 📦 MAKEFILE
;; Встроенный пакет для работы с `Makefile'.
(use-package make-mode
  :mode ("Makefile\\'" . makefile-mode))


;; 📦 MINIBUFFER
;; Встроенный пакет для управления поведением минибуфера.
(use-package minibuffer
  :custom
  (completions-detailed t "Подробные подсказки в минибуфере")
  (completions-format 'one-column "Вертикальные подсказки в одну колонку"))


;; 📦 nXML
;; Встроенный пакет для работы с диалектами XML
(use-package nxml-mode
  :custom
  (nxml-attribute-indent 4 "Выравнивание атрибутов")
  (nxml-auto-insert-xml-declaration-flag nil "Не вставлять декларацию")
  (nxml-bind-meta-tab-to-complete-flag t "Использовать TAB для завершения ввода")
  (nxml-child-indent 4 "Выравнивание дочерних элементов")
  (nxml-slash-auto-complete-flag t "Закрывать теги по вводу /")
  :mode
  ("\\.pom\\'" . nxml-mode)
  ("\\.xml\\'" . nxml-mode))


;; 📦 PAREN
;; Подсветка парных скобок.
(use-package paren
  :config (show-paren-mode t))


;; 📦 OUTLINE
;; Управление видимостью блоков кода
(use-package outline
  :hook
  (asciidoc-ts-mode . outline-minor-mode)
  (lisp-data-mode . outline-minor-mode)
  (markdown-mode . outline-minor-mode)
  (rst-mode . outline-minor-mode)
  (sh-base-mode . outline-minor-mode))


;; 📦 PEG
;; Встроенный пакет, который мы просто обновим из GNU ELPA
(use-package peg
  :pin gnu
  :init
  (unless (alist-get 'peg package-alist)
    (with-demoted-errors "Ошибка обновления `peg': %s"
      (package-upgrade 'peg))))


;; 📦 PIXEL-SCROLL
;; Встроенный пакет, позволяет плавно прокручивать текст
(use-package pixel-scroll
  :config (pixel-scroll-precision-mode t))


;; 📦 PROG-MODE
;; Встроенный пакет, предоставляющий предка для всех программистских режимов.
(use-package prog-mode
  :hook
  ;; Будем показывать глифы вместо некоторых конструкций
  (js-base-mode . prettify-symbols-mode)
  (lisp-data-mode . prettify-symbols-mode)
  (rust-mode . prettify-symbols-mode))


;; 📦 PROJECT
;; Управление проектами на самом базовом уровне.
;; [C-x p p] — переключение.
;; [C-x p D] — Dired.
;; [C-x p d] — выбрать каталог.
;; [C-x p f] — выбрать файл.
;; [C-x p k] — закрыть открытые файлы проекта.
;; [C-x p C-b] — показать список буферов проекта.
;; [C-x p b] — переключение буферов в рамках проекта.
;; [C-x p c] — компиляция проекта.
;; [C-x p s] — Shell в текущем проекте.
;; [C-x p e] — EShell в текущем проекте.
(use-package project
  :pin gnu
  :init
  (unless (alist-get 'project package-alist)
    (with-demoted-errors "Ошибка обновления `project': %s"
      (package-upgrade 'project))))


;; 📦 PYTHON-MODE
;; Встроенный пакет для работы с Python через TreeSitter
(use-package python
  :pin gnu
  :init
  (unless (alist-get 'python package-alist)
    (with-demoted-errors "Ошибка обновления `python': %s"
      (package-upgrade 'python)))
  :interpreter
  ("python[0-9]" . python-mode)
  :custom
  (python-indent-guess-indent-offset-verbose nil "Выключить уведомления")
  (python-indent-offset 4 "Отступ по умолчанию — 4 пробела"))


;; 📦 RECENTF-MODE
;; Встроенный пакет, позволяет просматривать и быстро переходить к последним
;; открытым файлам
(use-package recentf
  :custom
  (recentf-max-saved-items 100 "Помнить последние 100 файлов")
  :config
  (recentf-mode t))


;; 📦 REPEAT-MODE
;; Встроенный пакет для повторения типовых действий
(use-package repeat
  :config
  (repeat-mode t))


;; 📦 RST-MODE
;; Встроенный пакет для редактирования reStructutedText
;; https://www.writethedocs.org/guide/writing/reStructuredText/
(use-package rst
  :custom
  (rst-default-indent 3)
  (rst-indent-comment 3)
  (rst-indent-field 3)
  (rst-indent-literal-minimized 3)
  (rst-indent-width 3)
  (rst-preferred-adornments '((?# over-and-under 1)
                               (?* over-and-under 1)
                               (?= simple 0)
                               (?- simple 0)
                               (?^ simple 0)
                               (?\" simple 0)))
  (rst-toc-indent 3))


;; 📦 RUBY-TS-MODE
;; Встроенный пакет для работы с Ruby.
(use-package ruby-ts-mode
  :interpreter
  ("bundler" . ruby-ts-mode)
  ("ruby" . ruby-ts-mode)
  :mode
  ("\\.rb\\'" . ruby-ts-mode)
  ("Vagrantfile\\'" . ruby-ts-mode))


;; 📦 SAVEPLACE
;; Запоминание позиции курсора в посещённых файлах.
(use-package saveplace
  :custom
  (save-place-forget-unreadable-files t "Не запоминать положение в нечитаемых файлах.")
  :config (save-place-mode t))


;; 📦 SAVEHIST
;; Встроенный пакет для запоминания истории команд
(use-package savehist
  :custom
  (savehist-additional-variables
    '(compile-history
       regexp-search-ring
       search-ring
       shell-command-history))
  :config (savehist-mode t))


;; 📦 SH-SCRIPT
;; Встроенный пакет для работы со скриптами Shell.
(use-package sh-script
  :interpreter
  ("sh" . sh-mode)
  ("bash" . sh-mode)
  :mode
  ("\\.bash_aliases\\'" . bash-mode)
  ("\\.bashrc\\'" . bash-mode)
  ("\\.envrc\\'" . bash-mode)
  ("\\.profile\\'" . bash-mode)
  ("\\.sh\\'" . sh-mode))


;; 📦 SHELL-MODE
;; Встроенный пакет.
;; Оболочка командной строки внутри Emacs
(use-package shell
  :custom
  (shell-kill-buffer-on-exit t "Закрыть буфер, если работа завершена."))


;; 📦 SIMPLE
;; Встроенный пакет.
;; Разные настройки управления элементарным редактированием текста.
(use-package simple
  :custom
  (backward-delete-char-untabify-method 'hungry "Удалять все символы выравнивания при нажатии [Backspace]")
  (blink-matching-paren t "Мигать, когда скобки парные")
  (kill-do-not-save-duplicates t "Не добавлять строку в kill-ring, если там уже есть такая же")
  (kill-whole-line t "Удалять логическую строку, а не видимую.")
  (next-line-add-newlines nil "Не добавлять пустую строку при прокрутке")
  (save-interprogram-paste-before-kill t "Сохранять данные в kill ring перед попаданием нового фрагмента")
  (size-indication-mode nil "Не показывать размера буфера в mode-line")
  (suggest-key-bindings t "Показывать подсказку клавиатурной комбинации для команды")
  :config
  (keymap-global-unset "<insert>" t) ;; Режим перезаписи не нужен
  (put 'overwrite-mode 'disabled t) ;; Выключить `overwrite-mode'.
  (column-number-mode t) ;; Номер колонки в mode-line
  (line-number-mode t)   ;; Номер строки в mode-line
  :hook
  (compilation-mode . visual-line-mode)
  (messages-buffer-mode . visual-line-mode)
  (prog-mode . visual-line-mode)
  (text-mode . visual-line-mode))


;; 📦 SORT
;; Встроенный пакет для сортировки всякого разного
(use-package sort
  :bind
  (:map global-map
    ("<f7>" . sort-lines)))


;; 📦 SVG
;; Встроенный пакет, который мы просто обновим из GNU ELPA
(use-package svg
  :pin gnu
  :init
  (unless (alist-get 'svg package-alist)
    (with-demoted-errors "Ошибка обновления `svg': %s"
      (package-upgrade 'svg))))


;; 📦 TAB-BAR-MODE
;; Встроенный пакет для управления вкладками
(use-package tab-bar
  :config (tab-bar-mode t))


;; 📦 TEXINFO
;; Встроенный пакет для работы с файлами Texinfo
(use-package texinfo
  :mode
  ("\\.texi\\'" . texinfo-mode))


;; 📦 TEXT-MODE
;; Базовые настройки для всех режимов на базе `text-mode'.
(use-package text-mode
  :custom
  (text-mode-ispell-word-completion nil "Конфликтует с CORFU, поэтому выключаем.")
  :mode
  ("Jenkinsfile\\'" . text-mode))


;; TOML-TS-MODE
;; Встроенный пакет на базе TreeSitter для работы с TOML-файлами
(use-package toml-ts-mode)


;; 📦 TRACK-CHANGES
;; Встроенный пакет, который мы просто обновим из GNU ELPA
(use-package track-changes
  :pin gnu
  :init
  (unless (alist-get 'track-changes package-alist)
    (with-demoted-errors "Ошибка обновления `track-changes': %s"
      (package-upgrade 'track-changes))))


;; 📦 TRAMP
;; Встроенный пакет, который мы просто обновим из GNU ELPA
(use-package tramp
  :pin gnu
  :init
  (unless (alist-get 'tramp package-alist)
    (with-demoted-errors "Ошибка обновления `tramp': %s"
      (package-upgrade 'tramp))))


;; 📦 TRANSIENT
;; Встроенный пакет, который нужно обновить, чтобы нормально работал MAGIT.
(use-package transient
  :pin gnu
  :init
  (unless (alist-get 'transient package-alist)
    (with-demoted-errors "Ошибка обновления `transient': %s"
      (package-upgrade 'transient))))


;; 📦 TREESIT
;; Встроенный пакет для работы с TreeSitter
(use-package treesit
  :config
  ;; Грамматики
  ;; ASCIIDOC
  (setq treesit-language-source-alist
    '(
       (asciidoc
         "https://github.com/cathaysia/tree-sitter-asciidoc.git"
         ;; "v0.7.0" ;; ABI v15
         "v0.6.0" ;; ABI v14
         "tree-sitter-asciidoc/src/")
       (asciidoc-inline
         "https://github.com/cathaysia/tree-sitter-asciidoc.git"
         ;; "v0.7.0" ;; ABI v15
         "v0.6.0" ;; ABI v14
         "tree-sitter-asciidoc_inline/src/")
       (bash
         "https://github.com/tree-sitter/tree-sitter-bash.git"
         ;; "v0.25.1" ;; ABI v15
         "v0.23.3")
       (c
         "https://github.com/tree-sitter/tree-sitter-c.git"
         ;; "v0.24.1" ;; ABI v15
         "v0.23.5")
       (cpp
         "https://github.com/tree-sitter/tree-sitter-cpp.git"
         "v0.23.4")
       (c-sharp
         "https://github.com/tree-sitter/tree-sitter-c-sharp.git"
         ;; "v0.23.5" ;; ABI v15
         "v0.23.1")    ;; ABI v14
       (css
         "https://github.com/tree-sitter/tree-sitter-css.git"
         ;; "v0.25.0" ;; ABI v15
         "v0.23.2")
       (dockerfile
         "https://github.com/camdencheek/tree-sitter-dockerfile.git"
         "v0.2.0"
         "src/")
       (go
         "https://github.com/tree-sitter/tree-sitter-go.git"
         ;; "v0.25.0" ;; ABI v15
         "v0.23.4")
       (gomod
         "https://github.com/camdencheek/tree-sitter-go-mod.git"
         "v1.1.0")
       (html
         "https://github.com/tree-sitter/tree-sitter-html.git"
         "v0.23.2")
       (java
         "https://github.com/tree-sitter/tree-sitter-java.git"
         "v0.23.5")
       (javascript
         "https://github.com/tree-sitter/tree-sitter-javascript.git"
         "v0.23.1"
         "src/")
       (json
         "https://github.com/tree-sitter/tree-sitter-json.git"
         "v0.24.8")
       (make
         "https://github.com/tree-sitter-grammars/tree-sitter-make.git"
         "v1.1.1"
         "src/")
       (markdown
         "https://github.com/tree-sitter-grammars/tree-sitter-markdown.git"
         ;; "v0.5.3"
         ;; "v0.5.2"
         ;; "v0.5.1"
         ;; "v0.5.0" ;; ABI 15
         "v0.4.1"
         "tree-sitter-markdown/src")
       (markdown-inline
         "https://github.com/tree-sitter-grammars/tree-sitter-markdown.git"
         ;; "v0.5.3"
         ;; "v0.5.2"
         ;; "v0.5.1"
         ;; "v0.5.0" ;; ABI 15
         "v0.4.1"
         "tree-sitter-markdown-inline/src")
       (python
         "https://github.com/tree-sitter/tree-sitter-python.git"
         "v0.23.6"
         "src/")
       (ruby
         "https://github.com/tree-sitter/tree-sitter-ruby.git"
         "v0.23.1"
         "src/")
       (rust
         "https://github.com/tree-sitter/tree-sitter-rust.git"
         "v0.23.3")
       (toml
         "https://github.com/tree-sitter-grammars/tree-sitter-toml.git"
         "v0.7.0")
       (tsx
         "https://github.com/tree-sitter/tree-sitter-typescript.git"
         "v0.23.2"
         "tsx/src/")
       (typescript
         "https://github.com/tree-sitter/tree-sitter-typescript.git"
         "v0.23.2"
         "typescript/src/")
       (typst
         "https://github.com/uben0/tree-sitter-typst.git"
         "v0.11.0"
         "src/")       (yaml
         "https://github.com/tree-sitter-grammars/tree-sitter-yaml.git"
         "v0.7.2"
         "src/")))
  ;; Сборка и установка грамматик
  (defun init-el-install-treesit-grammars ()
    (interactive)
    (dolist (source treesit-language-source-alist)
      (let ((lang (car source)))
        (unless (treesit-ready-p lang t)
          (with-demoted-errors "Treesit: ошибка установки грамматики: %s"
            (treesit-install-language-grammar lang))))))
  (add-to-list 'major-mode-remap-alist '(bash-mode . bash-ts-mode))
  (add-to-list 'major-mode-remap-alist '(c++-mode . c++-ts-mode))
  (add-to-list 'major-mode-remap-alist '(c-mode . c-ts-mode))
  (add-to-list 'major-mode-remap-alist '(csharp-mode . csharp-ts-mode))
  (add-to-list 'major-mode-remap-alist '(css-mode . css-ts-mode))
  (add-to-list 'major-mode-remap-alist '(dockerfile-mode . dockerfile-ts-mode))
  (add-to-list 'major-mode-remap-alist '(go-mode . go-ts-mode))
  (add-to-list 'major-mode-remap-alist '(html-mode . html-ts-mode))
  (add-to-list 'major-mode-remap-alist '(java-mode . java-ts-mode))
  (add-to-list 'major-mode-remap-alist '(js-mode . js-ts-mode))
  (add-to-list 'major-mode-remap-alist '(json-mode . json-ts-mode))
  (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode))
  (add-to-list 'major-mode-remap-alist '(ruby-mode . ruby-ts-mode))
  (add-to-list 'major-mode-remap-alist '(yaml-mode . yaml-ts-mode)))


;; 📦 TSX-TS-MODE
;; Встроенный пакет для работы с TSX
(use-package tsx-ts-mode
  :defer t)


;; 📦 TYPESCRIPT-TS-MODE
;; Встроенный пакет для работы с TypeScript
(use-package typescript-ts-mode
  :defer t)


;; 📦 UNIQUIFY
;; Встроенный пакет для поддержания уникальности названий буферов, путей и т. д.
(use-package uniquify
  :custom
  (uniquify-buffer-name-style 'forward "Показывать каталог перед именем файла, если буферы одинаковые (по умолчанию имя<каталог>)")
  (uniquify-separator "/" "Разделять буферы с похожими именами, используя /"))


;; 📦 VERILOG-MODE
;; Встроенный пакет. Просто обновим его из GNU ELPA
(use-package verilog-mode
  :pin gnu
  :init
  (unless (alist-get 'verilog-mode package-alist)
    (with-demoted-errors "Ошибка обновления `verilog-mode': %s"
      (package-upgrade 'verilog-mode))))


;; 📦 WHITESPACE MODE
;; Встроенный пакет.
;; Отображение невидимых символов.
(use-package whitespace
  :custom
  (whitespace-display-mappings ;; Отображение нечитаемых символов
    '((space-mark   ?\    [?\xB7]     [?.])        ;; Пробел
       (space-mark   ?\xA0 [?\xA4]     [?_])        ;; Неразрывный пробел
       (newline-mark ?\n   [?¶ ?\n]    [?$ ?\n])    ;; Конец строки
       (tab-mark     ?\t   [?\xBB ?\t] [?\\ ?\t]))) ;; TAB
  (whitespace-line-column nil "Используем значение fill-column")
  :hook
  (asciidoc-ts-mode . whitespace-mode)
  (conf-mode . whitespace-mode)
  (css-base-mode . whitespace-mode)
  (dockerfile-ts-mode . whitespace-mode)
  (haml-mode . whitespace-mode)
  (js-base-mode . whitespace-mode)
  (json-ts-mode . whitespace-mode)
  (lisp-data-mode . whitespace-mode)
  (makefile-mode . whitespace-mode)
  (markdown-mode . whitespace-mode)
  (nxml-mode . whitespace-mode)
  (org-mode . whitespace-mode)
  (po-mode . whitespace-mode)
  (python-base-mode . whitespace-mode)
  (rst-mode . whitespace-mode)
  (ruby-base-mode . whitespace-mode)
  (rust-mode . whitespace-mode)
  (sed-mode . whitespace-mode)
  (sgml-mode . whitespace-mode)
  (sh-mode . whitespace-mode)
  (snippet-mode . whitespace-mode)
  (sql-mode . whitespace-mode)
  (tex-mode . whitespace-mode)
  (texinfo-mode . whitespace-mode)
  (yaml-ts-mode . whitespace-mode))


;; 📦 WINDOW
;; Встроенный пакет, отвечает за управление размерами окон
(use-package window
  :custom
  (window-resize-pixelwise t "Делить окна по пикселям, а не по символам."))


;; 📦 WINDOW-TOOL-BAR
;; Встроенный пакет, который просто обновим из GNU ELPA
(use-package window-tool-bar
  :pin gnu
  :init
  (unless (alist-get 'window-tool-bar package-alist)
    (with-demoted-errors "Ошибка обновления `window-tool-bar': %s"
      (package-upgrade 'window-tool-bar))))


;; 📦 XREF
;; Встроенный пакет, который просто обновим из GNU ELPA
(use-package xref
  :pin gnu
  :init
  (unless (alist-get 'xref package-alist)
    (with-demoted-errors "Ошибка обновления `xref': %s"
      (package-upgrade 'xref))))


;; 📦 YAML-TS-MODE
;; Встроенный пакет для работы с YAML через TreeSitter
(use-package yaml-ts-mode
  :mode
  ("\\.ansible\\-lint\\'" . yaml-ts-mode)
  ("\\.clang\\-tidy\\'" . yaml-ts-mode)
  ("\\.ya?ml\\'" . yaml-ts-mode)
  ("\\.yamllint\\'" . yaml-ts-mode)
  ("\\.yfm\\'" . yaml-ts-mode))


;;;;;; Здесь заканчиваются настройки встроенных пакетов и начинаются
;;;;;; настройки пакетов, полученных от чертей из интернета.


;; 📦 AUCTEX
;; IDE для работы с TeX
;; https://www.gnu.org/software/auctex/index.html
(use-package auctex
  :pin gnu
  :ensure t)


;; 📦 ALL
;; https://elpa.gnu.org/packages/all.html
;; Это аналог `occur', только все найденные строки помещаются в отдельный буфер,
;; где их можно отредактировать, не прыгая по всему буферу. После изменений
;; достаточно нажать C-c C-c, и изменения отразятся в основном буфере
(use-package all
  :ensure t
  :pin gnu)


;; 📦 ASCIIDOC-TS-MODE
(let ((asciidoc-repo-dir (expand-file-name "~/repo/asciidoc-ts-mode/")))
  (when (file-directory-p asciidoc-repo-dir)
    (add-to-list 'load-path asciidoc-repo-dir)
    (require 'asciidoc-ts-mode nil t))) ;; Загрузка без ошибок


;; 📦 AVY
;; https://github.com/abo-abo/avy
;; Множество функций для быстрого перехода к нужной строке, слову, символу и
;; так далее.
(use-package avy
  :pin gnu
  :ensure t
  :bind
  (:map global-map
    ("M-g f" . avy-goto-line)
    ("M-g w" . avy-goto-word-0)
    ("C-'" . avy-goto-char)))


;; 📦 BIND-KEY
;; Часть `use-package', но мы будем обновлять его из архивов.
(use-package bind-key
  :pin gnu
  :ensure t
  :init
  (unless (alist-get 'bind-key package-alist)
    (with-demoted-errors "Ошибка обновления `bind-key': %s"
      (package-upgrade 'bind-key))))


;; 📦 BREADCRUMB
;; https://elpa.gnu.org/packages/breadcrumb.html
;; Вывод пути к файлу в верхней части окна
(use-package breadcrumb
  :pin gnu
  :ensure t
  :config (breadcrumb-mode t))


;; 📦 BUFFER-ENV
;; https://github.com/astoff/buffer-env
;; Переменные окружения для отдельного буфера.
(use-package buffer-env
  :pin gnu
  :ensure t
  :hook
  (hack-local-variables . buffer-env-update)
  (comint-mode . buffer-env-update))


;; 📦 CAPE
;; https://github.com/minad/cape
;; Бэкенды для CORFU
(use-package cape
  :pin gnu
  :ensure t
  :init
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-elisp-block))


;; 📦 CATPPUCCIN-THEME
;; https://github.com/catppuccin/emacs
;; Набор тем
(use-package catppuccin-theme
  :vc
  (
    :url "https://github.com/catppuccin/emacs.git"
    :rev :newest)
  :custom
  ;; Возможные значения:
  ;; latte — светлая
  ;; frappe — темнее
  ;; macchiato — тёмная
  ;; mocha — самая тёмная
  (catppuccin-flavor 'mocha))


;; 📦 COLORFUL-MODE
;; https://github.com/DevelopmentCool2449/colorful-mode
;; Отображение цветов прямо в буфере. Наследник `raibow-mode.el'.
;; TODO: выбрать что-то одно: `rainbow-mode' или этот пакет.
(use-package colorful-mode
  :pin gnu
  :ensure t
  :hook
  (haml-mode . colorful-mode)
  (json-ts-mode . colorful-mode)
  (lisp-data-mode . colorful-mode)
  (sgml-mode . colorful-mode)
  (yaml-ts-mode . colorful-mode))


;; 📦 CONSULT
;; https://github.com/minad/consult
;; Поиск и навигация на базе встроенной функции `completing-read'.
(use-package consult
  :pin gnu
  :ensure t
  :bind
  (:map global-map
    ("C-c M-x" . consult-mode-command)
    ("C-c h" . consult-history)
    ("C-c i" . consult-info)
    ("C-c m" . consult-man)
    ("C-s" . consult-line)
    ("C-x 4 b" . consult-buffer-other-window)
    ("C-x 5 b" . consult-buffer-other-frame)
    ("C-x b" . consult-buffer)
    ("C-x p b" . consult-project-buffer)
    ("C-x r b" . consult-bookmark)
    ("C-x t b" . consult-buffer-other-tab)
    ("M-g g" . consult-goto-line)
    ("M-g i" . consult-imenu)
    ("M-s l" . consult-line)
    ("M-s L" . consult-line-multi)
    ("M-g o" . consult-outline)
    ("M-y" . consult-yank-pop))
  :hook
  (consult-after-jump . pulsar-pulse-line))


;; 📦 CORFU
;; https://elpa.gnu.org/packages/corfu.html
;; Расширение для автодополнения в буфере.
(use-package corfu
  :pin gnu
  :ensure t
  :custom
  (corfu-auto-prefix 2 "По умолчанию — 3, это много.")
  (corfu-auto-delay 0.3 "Немного увеличим задержку, чтобы не тормозило.")
  :config
  (global-corfu-mode t) ;; Включим глобально
  :hook
  (corfu-mode . corfu-indexed-mode)) ;; Номера возле вариантов завершения


;; 📦 CSV-MODE
;; https://elpa.gnu.org/packages/csv-mode.html
;; Поддержка CSV
(use-package csv-mode
  :pin gnu
  :ensure t
  :hook
  (csv-mode . csv-guess-set-separator)) ;; Попытаемся угадать `csv-separator' на основе содержимого файла.


;; 📦 DENOTE
;; https://protesilaos.com/emacs/denote
;; Режим для управления заметками
(use-package denote
  :pin gnu
  :ensure t
  :custom
  (denote-directory (expand-file-name "~/Документы/Notes/") "Каталог для хранения заметок."))


;; 📦 DIFF-HL
;; https://github.com/dgutov/diff-hl
;; Показывает небольшие маркеры рядом с незафиксированными изменениями.
;; Дополняет функциональность git-gutter, который показывает изменения только в
;; обычных буферах. Этот пакет умеет работать с dired и другими режимами.
(use-package diff-hl
  :pin gnu
  :ensure t
  :demand t
  :custom (diff-hl-update-async t "Асинхронное обновление состояния.")
  :config
  (global-diff-hl-mode t)
  (diff-hl-flydiff-mode t) ;; Обновлять маркеры автоматически
  :hook
  (dired-mode . diff-hl-dired-mode)
  (magit-pre-refresh . diff-hl-magit-pre-refresh)
  (magit-post-refresh . diff-hl-magit-post-refresh))


;; 📦 DORIC-THEMES
;; https://github.com/protesilaos/doric-themes
;; Темы от Protesilaos с упором на типографию (что бы это ни значило)
(use-package doric-themes
  :pin gnu
  :ensure t)


;; 📦 EDIT-INDIRECT
;; https://github.com/Fanael/edit-indirect
;; Позволяет редактировать выделенный регион в отдельном буфере.
;; Это может быть полезно в том случае, когда, например, нужно
;; отредактировать код программы, вставленный как пример в документацию.
;; Самая полезная команда — edit-indirect-region:
;; 1. Выделяем область.
;; 2. Нажимаем [C-c '].
;; 3. Редактируем.
;; 4. Нажимаем [C-c], чтобы вернуться в основной буфер и подтвердить изменения,
;; либо [C-c C-k], чтобы отменить правки.
(use-package edit-indirect
  :pin nongnu
  :ensure t
  :bind
  (:map global-map
    ("C-c '" . edit-indirect-region)))


;; 📦 EDITORCONFIG
;; Поддержка https://editorconfig.org/
;; https://github.com/editorconfig/editorconfig-emacs
(use-package editorconfig
  :pin nongnu
  :ensure t
  :init
  (unless (alist-get 'editorconfig package-alist)
    (with-demoted-errors "Ошибка обновления `editorconfig': %s"
      (package-upgrade 'editorconfig)))
  :config (editorconfig-mode t))


;; 📦 EF-THEMES
;; https://github.com/protesilaos/ef-themes.git
(use-package ef-themes
  :pin gnu
  :ensure t)


;; 📦 EGLOT
;; Пакет для поддержки LSP.
;; https://elpa.gnu.org/packages/eglot.html
;;
;; ПОДГОТОВКА К РАБОТЕ
;; Установка серверов:
;; - Ansible:    sudo npm -g install @ansible/ansible-language-server
;; - Dockerfile: sudo npm -g install dockerfile-language-server-nodejs
;; - HTML:       sudo npm -g install vscode-langservers-extracted
;; - Markdown:   sudo snap install marksman
;; - Python:     pip3 install jedi-language-server
;; - ReST:       pip3 install esbonio
;;               Создать в корне проекта файл .dir-locals.el и задать значение
;;               переменной `eglot-workspace-configuration'.
;; - Ruby:       sudo gem install ruby-lsp
;;               sudo gem install solargraph
;; - Rust:       rustup component add rust-analyzer
;; - YAML:       sudo npm -g install yaml-language-server
(use-package eglot
  :pin gnu
  :ensure t
  :init
  (unless (alist-get 'eglot package-alist)
    (with-demoted-errors "Ошибка обновления `eglot': %s"
      (package-upgrade 'eglot)))
  :custom
  (eglot-autoshutdown t "Автоматически выключить сервер при закрытии последнего буфера")
  (eglot-events-buffer-config '(
                                 :size 0 ;; Выключить ведение буфера событий
                                 :format lisp ;; Формат Lisp для логов
                                 )
    "Настройки буфера событий Eglot")
  :config
  (add-to-list 'eglot-server-programs '(dockerfile-ts-mode . ("docker-langserver" "--stdio")))
  ;; (add-to-list 'eglot-server-programs '(markdown-mode . ("marksman")))
  (add-to-list 'eglot-server-programs '(python-base-mode . ("jedi-language-server")))
  (add-to-list 'eglot-server-programs '(ruby-base-mode . ("bundle" "exec" "solargraph" "stdio")))
  ;; (add-to-list 'eglot-server-programs '(ruby-base-mode . ("bundle" "exec" "ruby-lsp")))
  (add-to-list 'eglot-server-programs '(yaml-ts-mode . ("yaml-language-server" "--stdio")))
  :bind
  (:map eglot-mode-map
    ;; ("C-c C-d" . eldoc)
    ("C-c C-r" . refactor-rename)
    ("C-c C-f" . eglot-format-buffer))
  :hook
  (dockerfile-ts-mode . eglot-ensure)
  (python-base-mode . eglot-ensure)
  (ruby-base-mode . eglot-ensure)
  (rust-mode . eglot-ensure)
  (yaml-ts-mode . eglot-ensure))


;; 📦 ELDOC-MODE
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Programming-Language-Doc.html
;; Отображение подсказок при работе с Emacs Lisp
(use-package eldoc
  :pin gnu
  :ensure t
  :init
  (unless (alist-get 'eldoc package-alist)
    (with-demoted-errors "Ошибка обновления `eldoc-mode': %s"
      (package-upgrade 'eldoc)))
  :custom
  (eldoc-minor-mode-string "" "Не надо показывать ничего в строке статуса.")
  :hook
  (lisp-data-mode . eldoc-mode)
  (lisp-interaction-mode . eldoc-mode))


;; 📦 FLYCHECK
;; https://www.flycheck.org/
;; Проверка синтаксиса на лету с помощью статических анализаторов
(use-package flycheck
  :pin nongnu
  :ensure t
  :custom
  (flycheck-check-syntax-automatically '(mode-enabled save new-line))
  (flycheck-highlighting-mode 'lines "Стиль отображения проблемных мест — вся строка")
  (flycheck-indication-mode 'left-fringe "Место размещения маркера ошибки — левая граница")
  (flycheck-sphinx-warn-on-missing-references t "Предупреждать о некорректных ссылках в Sphinx")
  (flycheck-textlint-config ".textlintrc.yaml" "Файл настроек Textlint")
  :hook
  (conf-mode . flycheck-mode)
  (css-base-mode . flycheck-mode)
  (haml-mode . flycheck-mode)
  (js-base-mode . flycheck-mode)
  (json-ts-mode . flycheck-mode)
  (lisp-data-mode . flycheck-mode)
  (makefile-mode . flycheck-mode)
  (nxml-mode . flycheck-mode)
  (rst-mode . flycheck-mode)
  (sgml-mode . flycheck-mode)
  (sh-base-mode . flycheck-mode)
  (sql-mode . flycheck-mode)
  (tex-mode . flycheck-mode)
  (typescript-ts-base-mode . flycheck-mode))


;; 📦 INDENT-BARS
;; https://github.com/jdtsmith/indent-bars
;; Красивая подсветка отступов
(use-package indent-bars
  :pin gnu
  :ensure t
  :hook
  (css-base-mode . indent-bars-mode)
  (haml-mode . indent-bars-mode)
  (js-base-mode . indent-bars-mode)
  (lisp-data-mode . indent-bars-mode)
  (makefile-mode . indent-bars-mode)
  (markdown-mode . indent-bars-mode)
  (python-base-mode . indent-bars-mode)
  (rst-mode . indent-bars-mode)
  (ruby-base-mode . indent-bars-mode)
  (rust-mode . indent-bars-mode)
  (typescript-ts-base-mode . indent-bars-mode)
  (yaml-ts-mode . indent-bars-mode))


;; 📦 JINJA2-MODE
;; https://elpa.nongnu.org/nongnu/jinja2-mode.html
;; Режим для работы с шаблонами Jinja2
(use-package jinja2-mode
  :pin nongnu
  :ensure t
  :defer t)


;; 📦 JINX
;; https://github.com/minad/jinx
;; Проверка орфографии не только для слова под курсором, как во `flyspell',
;; а вообще во всём буфере.
;; В Debian требует для работы пакеты `libenchant2-dev' и `pkgconf'.
(use-package jinx
  :pin gnu
  :ensure t
  :custom
  (jinx-languages "ru_RU en_US")
  :hook
  (asciidoc-ts-mode . jinx-mode)
  (dockerfile-ts-mode . jinx-mode)
  (lisp-data-mode . jinx-mode)
  (markdown-mode . jinx-mode)
  (rst-mode . jinx-mode)
  (tex-mode . jinx-mode)
  :bind
  (:map jinx-mode-map
    ("M-$" . jinx-correct)
    ("C-M-$" . jinx-languages)
    ("M-n" . jinx-next)
    ("M-p" . jinx-previous)))


;; 📦 MAGIT
;; https://magit.vc/
;; Magic + Git + Diff-HL.
;; Лучшее средство для работы с Git.
(use-package magit
  :pin nongnu
  :ensure t
  :after magit-section
  :custom
  (magit-auto-revert-mode t "Автоматическое обновление буферов при смене ветки.")
  (magit-define-global-key-bindings 'default "Включить глобальные сочетания Magit.")
  :config
  ;; Добавим Magit в список действий Project
  (add-to-list 'project-switch-commands '(magit-project-status "Magit" ?m) t))


;; 📦 MAGIT-SECTION
;; https://magit.vc/
;; Зависимость Magit, которая не ставится сама по себе
(use-package magit-section
  :pin nongnu
  :ensure t)


;; 📦 MARKDOWN MODE
;; https://github.com/jrblevin/markdown-mode
;; Режим для работы с файлами в формате Markdown
(use-package markdown-mode
  :pin nongnu
  :ensure t
  :custom
  (markdown-fontify-code-blocks-natively t "Подсвечивать синтаксис в примерах кода")
  (markdown-header-scaling-values '(1.0 1.0 1.0 1.0 1.0 1.0) "Все заголовки одной высоты")
  (markdown-list-indent-width 4 "Размер отступа для выравнивания вложенных списков")
  :bind
  (:map markdown-mode-map
    ("M-." . markdown-follow-thing-at-point)))


;; 📦 MINIMAP
;; https://elpa.gnu.org/packages/minimap.html
;; Мини-карта с содержимым буфера
(use-package minimap
  :pin gnu
  :ensure t)


;; NANO-MODELINE
;; https://elpa.gnu.org/packages/nano-modeline.html
;; Минималистичная строка статуса
(use-package nano-modeline
  :ensure t
  :custom
  (nano-modeline-position 'nano-modeline-footer "Показывать внизу")
  :hook
  (doc-view-mode . nano-modeline-pdf-mode)
  (messages-buffer-mode . nano-modeline-message-mode)
  (org-agenda-mode . nano-modeline-org-agenda-mode)
  (org-capture-mode . nano-modeline-org-capture-mode)
  (org-mode . nano-modeline-org-mode)
  (prog-mode . nano-modeline-prog-mode)
  (term-mode . nano-modeline-term-mode)
  (text-mode . nano-modeline-text-mode))


;; 📦 ORDERLESS
;; https://github.com/oantolin/orderless
;; Добавляет собственный стиль автодополнения, при котором части шаблона
;; делятся на части, а в результатах выводятся все варианты, в которых
;; они могут идти в любом порядке
(use-package orderless
  :pin gnu
  :ensure t
  :after minibuffer
  :config
  (add-to-list 'completion-styles 'orderless))


;; 📦 ORG-MODE
;; https://orgmode.org/
;; Органайзер, заметки и так далее
(use-package org
  :pin gnu
  :ensure t
  :defer t
  :init
  (unless (alist-get 'org package-alist)
    (with-demoted-errors "Ошибка обновления ORG: %s"
      (package-upgrade 'org)))
  :custom
  (org-agenda-files '("~/Документы/Notes/")))


;; 📦 PO-MODE
;; https://elpa.gnu.org/packages/po-mode.html
;; Пакет для работы с файлами переводов в формате `.po'.
(use-package po-mode
  :pin gnu
  :ensure t
  :defer t)


;; 📦 PROJECTILE
;; https://projectile.mx/
;; Улучшенный Project
(use-package projectile
  :ensure t
  :config (projectile-mode t)
  :bind (:map projectile-mode-map
          ("C-c p" . projectile-command-map)))


;; 📦 PULSAR
;; Вспыхивание строки, к которой переместился курсор
;; https://github.com/protesilaos/pulsar
;; Этот пакет требует Emacs 27.1 или новее
(use-package pulsar
  :pin gnu
  :ensure t
  :custom
  (ring-bell-function 'pulsar-pulse-line "Вместо звонка подсветить строку")
  :hook
  (next-error . pulsar-pulse-line-red)
  :config
  (pulsar-global-mode t)
  (when (fboundp 'flycheck-next-error)
    (add-to-list 'pulsar-pulse-functions 'flycheck-next-error)))


;; 📦 RAINBOW-DELIMITERS
;; https://github.com/Fanael/rainbow-delimiters
;; Подсветка парных скобок одним цветом
(use-package rainbow-delimiters
  :pin nongnu
  :ensure t
  :hook
  (prog-mode . rainbow-delimiters-mode)
  (text-mode . rainbow-delimiters-mode))


;; 📦 RAINBOW-MODE
;; https://elpa.gnu.org/packages/rainbow-mode.html
;; Подсветка цветов в буфере.
;; TODO: выяснить чем это лучше `colorful-mode', помимо рейтинга в GNU ELPA
(use-package rainbow-mode
  :pin gnu
  :ensure t
  :hook
  (css-base-mode . rainbow-mode))


;; 📦 REFORMAT
;; https://github.com/purcell/emacs-reformatter
;; Форматирование буферов с помощь специальных команд
(use-package reformatter
  :pin nongnu
  :ensure t
  :config
  (reformatter-define sh-format
    :program "shfmt")
  (reformatter-define sql-format
    :program "pg_format"
    :args '("-")))


;; 📦 RUSSIAN-TECHWRITER
;; Метод ввода для технических писателей.
;; В отличие от russian-computer, позволяет использовать лигатуры.
;; https://github.com/dunmaksim/emacs-russian-techwriter-input-method
(use-package russian-techwriter
  :vc (
        :url "https://github.com/dunmaksim/emacs-russian-techwriter-input-method.git"
        :rev :newest)
  :custom
  (default-input-method "russian-techwriter" "Метод ввода по умолчанию.")
  (default-transient-input-method "russian-techwriter" "Временный метод ввода"))


;; 📦 RUST-MODE
;; https://github.com/rust-lang/rust-mode
;; Поддержка языка Rust: расширяет стандартный `rust-ts-mode' дополнительными функциями.
(use-package rust-mode
  :pin nongnu
  :ensure t
  :custom
  (rust-mode-treesitter-derive t "Наследование от `rust-ts-mode'.")
  :mode ("\\.rs\\'" . rust-mode))


;; 📦 SASS-MODE
;; https://github.com/nex3/haml-mode
;; Таблицы стилей, созданные с помощью SASS
(use-package sass-mode
  :pin nongnu
  :ensure t
  :defer t)


;; 📦 SED-MODE
;; Режим для работы с файлами команд `sed'.
(use-package sed-mode
  :pin gnu
  :ensure t)


;; 📦 SENDAI-THEME
;; Синяя тема
(use-package sendai-theme
  :pin gnu
  :ensure t)


;; 📦 SOLARIZED-THEME
;; Набор тем от bbatsov
;; https://github.com/bbatsov/solarized-emacs
(use-package solarized-theme
  :pin nongnu
  :ensure t)


;; 📦 STANDARD THEMES
;; https://github.com/protesilaos/standard-themes
;; Темы на базе стандартных, но лучше
(use-package standard-themes
  :pin gnu
  :ensure t)


;; 📦 TEMPEL
;; https://elpa.gnu.org/packages/doc/tempel.html
;; Сниппеты
(use-package tempel
  :pin gnu
  :ensure t
  :bind
  (:map global-map
    ("M-+" . tempel-complete)
    ("M-*" . tempel-insert))
  :custom
  (tempel-path `(,(expand-file-name "templates/asciidoc-ts.eld" user-emacs-directory)
                  ,(expand-file-name "templates/emacs-lisp.eld" user-emacs-directory)
                  ,(expand-file-name "templates/markdown.eld" user-emacs-directory)
                  ,(expand-file-name "templates/rst.eld" user-emacs-directory))))


;; 📦 TYPST-TS-MODE
;; https://codeberg.org/meow_king/typst-ts-mode/
;; Поддержка формата Typst с помощью TreeSitter
(use-package typst-ts-mode
  :pin nongnu
  :ensure t
  :defer t)


;; VERTICO
;; https://github.com/minad/vertico
;; Автодополнение в минибуфере, основанное на встроенном механизме `completing-read'.
(use-package vertico
  :pin gnu
  :ensure t
  :config (vertico-mode t))


;; VUNDO
;; https://github.com/casouri/vundo
;; Визуализация отмен.
;; C-z -- запуск.
;; f -- вперёд
;; b -- назад
;; n -- другая ветка
;; p -- предыдущая ветка
;; a -- назад к ближайшей развилке
;; w -- вперёд к ближайшей развилке
;; e -- в конец ветки
;; l -- к последнему сохранённому узлу
;; r -- к следующему сохранённому узлу
;; m -- выбрать узел для просмотра diff
;; u -- снять выделение
;; d -- показать diff между текущим и отмеченным (или родительским) узлом
;; q -- закрыть
;; C-c C-s -- сохранить изменения
(use-package vundo
  :pin gnu
  :ensure t
  :bind
  (:map global-map
    ("C-z" . vundo)))


;; 📦 WHICH-KEY
;; https://elpa.gnu.org/packages/which-key.html
;; Показывает подсказки к сочетаниям клавиш.
(use-package which-key
  :pin gnu
  :ensure t
  :init
  (unless (alist-get 'which-key package-alist)
    (with-demoted-errors "Ошибка обновления `which-key': %s"
      (package-upgrade 'which-key)))
  :custom
  (which-key-use-C-h-commands t "Страницы which-key вместо describe-prefix-bindings.")
  (which-key-popup-type 'minibuffer "Будем показывать подсказки прямо в минибуфере")
  (which-key-compute-remaps t "Выводить актуальные сочетания клавиш, а не «как должно быть»")
  (which-key-dont-use-unicode nil "Используем Unicode")
  (which-key-lighter nil "Справимся и так, не надо ничего показывать в строке статуса.")
  (which-key-separator " → " "Разделитель сочетаний и команд")
  :config
  (which-key-mode t))


(load-theme 'ef-autumn t)

(provide 'init)

;; Local Variables:
;; indent-tabs-mode: nil
;; lisp-indent-offset: 2
;; End:

;;; init.el ends here
