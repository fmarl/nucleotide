;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Florian Marrero Liestmann <f.m.liestmann@fx-ttr.de>

(in-package #:nucleotide)

(define-protocol "river-window-management-v1.xml")
(define-protocol "river-xkb-bindings-v1.xml")
(define-protocol "river-layer-shell-v1.xml")
(define-protocol "river-input-management-v1.xml")
(define-protocol "river-libinput-config-v1.xml")
;; Keymap upload needs file descriptors, which our client cannot send yet.
(define-protocol "river-xkb-config-v1.xml"
    :omit-requests ("river_xkb_config_v1.create_keymap"))
