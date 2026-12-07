;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Florian Margaine <florian@platform.sh>

(in-package #:nucleotide)

(defstruct keyboard
  proxy
  layout-index
  layout-name)

(define-handler (wm (config river-xkb-config-v1) :xkb-keyboard) (proxy)
  (let ((keyboard (make-keyboard :proxy proxy)))
    (push keyboard (wm-keyboards wm))
    (forward-events wm proxy keyboard)))

(define-handler (wm (keyboard keyboard) :removed) ()
  (setf (wm-keyboards wm) (remove keyboard (wm-keyboards wm)))
  (river-xkb-keyboard-v1.destroy (keyboard-proxy keyboard))
  (mark-dirty wm))

(define-handler (wm (keyboard keyboard) :layout) (index name)
  (setf (keyboard-layout-index keyboard) index
        (keyboard-layout-name keyboard) name)
  (mark-dirty wm))
