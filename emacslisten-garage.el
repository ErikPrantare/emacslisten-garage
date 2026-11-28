;;; emacslisten-garage.el --- Emacslisten-related functionality -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Erik Präntare

;; Author: Erik Präntare <erik@prantare.xyz>
;; Keywords: convenience
;; Version: 0.0.0
;; Homepage: https://github.com/ErikPrantare/emacslisten-garage.el
;; Created: 28 Nov 2026

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU Affero General Public License
;; as published by the Free Software Foundation, either version 3 of
;; the License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public
;; License along with this program.  If not, see
;; <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This package contains disparate Emacslisten-related functionality.
;; This repository makes no promises on stability.  Use at your own
;; risk!

;;; Code:

(require 'phony)
(require 'cursorfree)
(require 'hatty)

(defvar my/isearch-passthrough-functions nil
  "List of functions for which isearch shouldn't exit when invoked.")

(require 'emacslisten-garage-ordinals)
(require 'emacslisten-garage-directions)
(require 'emacslisten-garage-keys)
(require 'emacslisten-garage-text)
(require 'emacslisten-garage-navigation)
(require 'emacslisten-garage-template)
(require 'emacslisten-garage-elisp)
(require 'emacslisten-garage-magit)
(require 'emacslisten-garage-window)
(require 'emacslisten-garage-paredit)
(require 'emacslisten-garage-describe-symbol)
(require 'emacslisten-garage-sleep)
(require 'emacslisten-garage-dictation)
(require 'emacslisten-garage-other)

(phony-defun interactive-command "command"
  (call-interactively #'execute-extended-command))

(phony-defun emulate-abort "abort"
  (push ? unread-command-events))

(provide 'emacslisten-garage)
;;; emacslisten-garage.el ends here
