;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Florian Margaine <florian@platform.sh>

(in-package #:nucleotide/tests)

(def-suite keyboard :in :nucleotide)
(in-suite keyboard)

(defun connect-wm-with-keyboards (display socket &rest layouts)
  (let ((wm (connect-wm display socket)))
    (deliver display socket 2 "wl_registry" "global" 2 "river_xkb_config_v1" 3)
    (received socket display)
    (loop :for (index name) :in layouts
          :for id :from #xff000010
          :do (deliver display socket (w::proxy-id (n::wm-xkb-config wm))
                       "river_xkb_config_v1" "xkb_keyboard" id)
          (deliver display socket id "river_xkb_keyboard_v1" "input_device" 0)
          (deliver display socket id "river_xkb_keyboard_v1" "layout" index name))
    (received socket display)
    wm))

(test (river-keyboards-expose-their-reported-layouts :fixture fresh-config)
  (with-fake-server (display socket)
    (let* ((wm (connect-wm-with-keyboards display socket '(0 "English (US)") '(1 "French")))
           (keyboards (n:wm-keyboards wm)))
      (is (= 1 (w::proxy-version (n::wm-xkb-config wm))))
      (is (= 2 (length keyboards)))
      (is (every (lambda (keyboard) (typep keyboard 'n:keyboard)) keyboards))
      (is (equal '(1 0) (mapcar #'n:keyboard-layout-index keyboards)))
      (is (equal '("French" "English (US)") (mapcar #'n:keyboard-layout-name keyboards)))
      (is (= #xff000011 (w::proxy-id (n:keyboard-proxy (first keyboards)))))
      ;; Reports update only their own keyboard, without choosing a global layout.
      (deliver display socket #xff000010 "river_xkb_keyboard_v1" "layout" 2 "German")
      (is (equal '(1 2) (mapcar #'n:keyboard-layout-index keyboards)))
      (is (equal '("French" "German") (mapcar #'n:keyboard-layout-name keyboards)))
      (is (equal '(("river_window_manager_v1" "manage_dirty"))
                 (names (received socket display)))))))

(test (removed-keyboards-are-destroyed-and-no-longer-listed :fixture fresh-config)
  (with-fake-server (display socket)
    (let ((wm (connect-wm-with-keyboards display socket '(0 "English (US)") '(1 "French"))))
      (deliver display socket #xff000010 "river_xkb_keyboard_v1" "removed")
      (is (equal '("French") (mapcar #'n:keyboard-layout-name (n:wm-keyboards wm))))
      (is (equal '("destroy") (requests-to #xff000010 (received socket display))))
      (deliver display socket #xff000011 "river_xkb_keyboard_v1" "removed")
      (is (null (n:wm-keyboards wm))))))

(test (layout-reports-may-have-no-name :fixture fresh-config)
  (with-fake-server (display socket)
    (let ((wm (connect-wm-with-keyboards display socket '(0 "English (US)"))))
      (deliver display socket #xff000010 "river_xkb_keyboard_v1" "layout" 0 0)
      (is (zerop (n:keyboard-layout-index (first (n:wm-keyboards wm)))))
      (is (null (n:keyboard-layout-name (first (n:wm-keyboards wm))))))))

(test (keyboard-requests-use-the-original-protocol-opcodes :fixture fresh-config)
  (with-fake-server (display socket)
    (let* ((wm (connect-wm-with-keyboards display socket '(0 "English (US)")))
           (keyboard (first (n:wm-keyboards wm))))
      (n::river-xkb-keyboard-v1.set-layout-by-index (n:keyboard-proxy keyboard) 1)
      (let ((request (first (received socket display))))
        (is (equal "set_layout_by_index" (second request)))
        (is (= 1 (w::i32ref (fourth request) 0)))))))

(test (compositors-without-xkb-config-have-no-keyboards :fixture fresh-config)
  (with-fake-server (display socket)
    (is (null (n:wm-keyboards (connect-wm display socket))))))
