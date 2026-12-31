;;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-
;;; WebSocket: messages both ways over a connection that stays open. Written from the WebSockets standard (WHATWG). The connection itself is made by the host, by its function :SOCKET. Ours.
(in-package "WEB-OBJECTS")

(defstruct (web-socket (:include platform) (:copier nil)) url (state 0) (protocol "") (kind "blob") sender)
(defmethod kind-of ((x web-socket)) (declare (ignorable x)) "WebSocket")
(defun socket-heard (s what &rest l)
  (ecase what
    (:open (if (= (web-socket-state s) 0) (progn (setf (web-socket-state s) 1 (web-socket-protocol s) (first l)) (fire s "open"))))
    ((:text :octets) (if (= (web-socket-state s) 1) (fire s "message" :kind "MessageEvent" :init (list :data (if (eq what :text) (js-text (first l)) (if (string= (web-socket-kind s) "blob") (mirror (make-blob :bytes (first l) :type "")) (js:buffer-of-bytes (first l)))) :origin (socket-origin s)))))
    (:closed (destructuring-bind (code reason clean &optional why) l
	       (setf (web-socket-state s) 3) (if clean nil (progn (host-call :console "error" (format nil "The socket to ~A ended~@[: ~A~]" (web-socket-url s) (if (equal why "") nil why))) (fire s "error"))) (fire s "close" :kind "CloseEvent" :init (list :code code :reason reason :wasclean (and clean t)))))))
(defun socket-origin (s) (or (web-address:address-origin (web-address:parse-address (web-socket-url s))) ""))
(defun open-socket (url protocols)
  (let* ((text (or (resolved (base-address (realm-document (this-realm))) url) (refuse "SyntaxError" "~S isn't an address" url))) (i (position #\: text)) (kind (subseq text 0 i)) (new (cdr (assoc kind '(("http" . "ws") ("https" . "wss") ("ws" . "ws") ("wss" . "wss")) :test #'string=))) (l (if (listp protocols) protocols (list protocols))))
    (if (or (null new) (find #\# text)) (refuse "SyntaxError" "~S isn't a socket's address" url))
    (if (or (/= (length l) (length (remove-duplicates l :test #'string-equal))) (notevery #'header-name-p l)) (refuse "SyntaxError" "Those aren't protocols"))
    (let ((s (make-web-socket :url (concatenate 'string new (subseq text i))))) (setf (web-socket-sender s) (host-call :socket (web-socket-url s) l #'(lambda (&rest what) (apply #'socket-heard s what)))) s)))
(define-members "WebSocket" (:new (url protocols) (open-socket url protocols)) (:get "url" (s) (web-socket-url s)) (:get "readyState" (s) (web-socket-state s)) (:get "bufferedAmount" (s) (declare (ignore s)) 0) (:get "extensions" (s) (declare (ignore s)) "") (:get "protocol" (s) (web-socket-protocol s))
  (:get "binaryType" (s) (web-socket-kind s)) (:set "binaryType" (s v) (setf (web-socket-kind s) v))
  (:op "send" (s v) (if (= (web-socket-state s) 0) (refuse "InvalidStateError" "It isn't open yet")) (if (and (= (web-socket-state s) 1) (web-socket-sender s)) (if (stringp v) (funcall (web-socket-sender s) :text v) (funcall (web-socket-sender s) :octets (copy-seq (if (blob-p v) (blob-bytes v) (js:bytes-of v)))))) nil)
  (:op "close" (s code reason)
    (if (and code (/= code 1000) (not (<= 3000 code 4999))) (refuse "InvalidAccessError" "A script can't give that code")) (if (and reason (> (length (utf-8 reason)) 123)) (refuse "SyntaxError" "The reason is too long"))
    (if (< (web-socket-state s) 2) (progn (setf (web-socket-state s) 2) (if (web-socket-sender s) (funcall (web-socket-sender s) :close (or code (if reason 1000 nil)) (or reason ""))))) nil))
