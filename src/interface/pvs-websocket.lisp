;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; -*- Mode: Lisp -*- ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; pvs-websocket.lisp -- makes pvs a websocket over json-rpc server/client
;; Author          : Sam Owre
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Defines a websocket over json-rpc server for PVS.  The websocket protocol
;; basically provides bi-directional persistent connection and waits for one of four
;; possible events sent from clients:
;;   open: establish a new connection (many connections may be opened)
;;   message: a message is sent from the client
;;   error: an error was detected, e.g., the connection was interrupted
;;   close: the client wants to close the connection

;; Assume the client uses the Javascript ws module, then a typical
;; interaction is as follows:
;; JS: creates new WebSocket ---> PVS: gets open event, establishing connection
;; JS: sends message --> PVS: Gets message event \
;; PVS: sends message --> JS: Gets message event / any number, in any order
;; JS: closes connection --> PVS: gets close event, shuts down connection

;; Websocket error events should be handled on both sides, but are not normally sent

;; The JSON-RPC subprotocol is used only within Websocket messages.  It
;; consists of request objects and response objects; note that these may be
;; sent from either the server or the client.
;;   request: a JSON object of the form
;;            { "jsonrpc" : "2.0",
;;              "method" : "rpc.foo",
;;              "params" : [...],
;;              "id" : string }
;;            params may be an array or object, or omitted if the method doesn't require them
;;            id may be omitted, if no response is wanted/expected (a notification)
;;   response: a successful response is a JSON object of the form
;;             { "jsonrpc" : "2.0",
;;               "result" : JSON,
;;               "id" : "1234" }
;;             an error response is the same, but with "error" replacing "result"
;;             and its value has the form
;;               "error" : { "code" : integer,
;;                           "message" : string,
;;                           "data" : JSON }

;; When PVS receives a message, it first determines if it is a request or a notification.
;; Notifications are simply acted on by PVS, with no response given.
;; Requests need a response, but this should be done in such a way that
;; notifications may be given before the final response is provided.

;; 

;; Thus when a request is made, the current thread is associated with the
;; jsonrpc id. When PVS wants to issue a pvs-message on that thread, it sends a
;; websockets notification, which will be sent on the associated connection

;; See pvs-json-rpc.lisp for details on the protocol, and
;; pvs-json-methods.lisp for the methods provided by PVS.

;; Uses websocket-server (https://github.com/fukamachi/websocket-driver)
;; Designed to work with clack web application environment (https://github.com/fukamachi/clack)
;; Which builds on the Hunchentoot server by default (https://edicl.github.io/hunchentoot/)
;; All of these are loaded using quicklisp

;; (require :sb-cltl2 "~/sbcl/obj/sbcl-home/contrib/sb-cltl2")

(in-package :pvs-websocket)

;; Uses websocket-driver package, abbreviated :wsd

;; To stop then server, run (clack:stop *websocket-server*)
;;   (clack.handler::handler-acceptor *websocket-server*)
;; Doesn't seem to work completely, try
;;   (sb-thread:terminate-thread (fourth (sb-thread:list-all-threads)))
;;   where fourth here is then hunchentoot-listener

(defvar *websocket-server* nil)

(defvar *ws-thread-connections* nil
  "Keeps association between threads and connections")

(defvar *ws* nil "The websocket structure")

(defun port-availability-status (address port)
  (let (socket)
    (unwind-protect
	(handler-case
	    (progn
	      (setq socket (usocket:socket-listen address port :reuse-address t))
	      :available)
           (usocket:address-in-use-error () :in-use)
           (usocket:socket-error (e)
             (values :error e)))
      (when socket
        (usocket:socket-close socket)
        t))))

(defun start-pvs-server (&key (port 23456) (max-attempts 100))
  (when (minusp max-attempts)
    (error "Unable to find an open port for the PVS server starting at ~a" port))
  (multiple-value-bind (status condition)
      (port-availability-status "127.0.0.1" port)
    (case status
      (:available
       ;; Recent Clack looks up the slash spelling before the original dotted
       ;; spelling. Use the handler already loaded into the image in both cases.
       (unless (find-package "CLACK/HANDLER/HUNCHENTOOT")
         (let ((handler (or (find-package :clack.handler.hunchentoot)
                            (error "The bundled Clack Hunchentoot handler is missing"))))
           (rename-package handler (package-name handler)
                           (cons "CLACK/HANDLER/HUNCHENTOOT" (package-nicknames handler)))))
       (setq hunchentoot:*default-connection-timeout* 18000) ;; default 20
       (setq *websocket-server*
	     (clack:clackup #'websocket-pvs-server :server :hunchentoot :port port)))
      (:in-use
       (start-pvs-server :port (1+ port) :max-attempts (1- max-attempts)))
      (:error
       (error "Unable to start the PVS server on port ~a: ~a" port condition)))))

(defun stop-pvs-server ()
  (when *websocket-server*
    (clack:stop *websocket-server*)
    ;;(hunchentoot:stop *websocket-server*)
    ))

(defun websocket-pvs-server (env)
  (pushnew #'pvs-jsonrpc:pvs-message-hook pvs:*pvs-message-hook*)
  (pushnew #'ws-output-proofstate pvs:*success-proofstate-hooks*)
  (let ((ws (wsd:make-server env))
	(pvs:*pvs-message-hook* #'pvs-jsonrpc:pvs-message-hook))
    (wsd:on :open ws (lambda () (ws-open ws)))
    (wsd:on :message ws (lambda (msg) (ws-message ws msg)))
    (wsd:on :close ws (lambda (&key code reason) (ws-close ws code reason)))
    (wsd:on :error ws (lambda (errmsg) (ws-error ws errmsg)))
    ;;(set-pvs-hooks)
    (setq *ws* ws)
    (lambda (responder)
      (declare (ignore responder))
      (wsd:start-connection ws))))

(defun ws-output-proofstate (ps)
  ;; (format t "~&[ws-output-proofstate] outputting ps: id ~a rule ~a~%" (pvs:ps-display-id ps) (pvs:wish-current-rule ps)) ;; debug
  (let ((sess (pvs:current-session)))
    (if sess
	(when (not pvs:*in-apply*)
	  (pvs:session-output ps))
	(format t "~&[ws-output-proofstate] Warning: No current-session to report ps to~%"))))

;; (defun websocket-proof-server (env)
;;   (let ((ws (wsd:make-server env)))
;;     (wsd:on :open ws (lambda () (ws-proof-open ws)))
;;     (wsd:on :message ws (lambda (msg) (ws-proof-message ws msg)))
;;     (wsd:on :close ws (lambda (&key code reason) (ws-proof-close ws code reason)))
;;     (wsd:on :error ws (lambda (errmsg) (ws-proof-error ws errmsg)))
;;     (lambda (responder)
;;       (declare (ignore responder))
;;       (wsd:start-connection ws))))

(defun ws-open (conn)
  ;;(format t "~%ws-open called~%")
  (push (cons (bt:current-thread) conn) *ws-thread-connections*))

(defvar *debug-ws* t)

(defvar *ws-messages* nil)

;; (defun ws-message (conn message)
;;   (let ((f (lparallel.promise:future
;; 	    (let ((pvs:*pvs-emacs-interface* nil)
;; 		  (pvs:*pvs-websocket-interface* t))
;; 	      (format t "~%ws-message: ~s" message)
;; 	      (if *debug-ws*
;; 		  (pvs-jsonrpc:process-jsonrpc message conn)
;; 		  (handler-case
;; 		      (pvs-jsonrpc:process-jsonrpc message conn)
;; 		    (error (c) (format t "~a" c))))))))
;;     (loop until (lparallel.promise:fulfilledp f)
;; 	  do (lparallel.promise:force f))
;;    )
;;   )

(defun ws-message (conn message)
  ;;(format t "~%ws-message: ~s" message)
  (let ((pvs:*pvs-emacs-interface* nil)
	(pvs:*pvs-websocket-interface* t))
    (if *debug-ws*
	(pvs-jsonrpc:process-jsonrpc message conn)
	(handler-case
	    (pvs-jsonrpc:process-jsonrpc message conn)
	  (error (c) (format t "~a" c))))))

(defun ws-close (conn code reason)
  ;;(declare (ignore code reason))
  (declare (ignore conn))
  ;; usocket:socket-close
  ;; (wsd:close-connection conn)
  (let ((telt (assoc (bordeaux-threads:current-thread) *ws-thread-connections*)))
    (unless (equal code 1006)
      (format t "~%Closing PVS connection, code: ~a, reason: ~a~%" code reason))
    (when telt
      ;; (assert (eq (cdr telt) conn))
      ;; (format t "~%Closing PVS connection, code: ~a, reason: ~a~%" code reason)
      (finish-output)
      (setf *ws-thread-connections* (remove telt *ws-thread-connections*)))))

(defun ws-error (conn errmsg)
  (declare (ignore conn))
  (format t "Websocket error: ~a~%" errmsg)
  (finish-output)
  ;; Happens when the connection is dropped without sending close
  ;;(format t "~%Got error:~%  ~a" errmsg)
  ;; (defgeneric send (ws data &key start end type code callback))
  ;; (wsd:send conn errmsg)
  )

(defun ws-current-connection ()
  (cdr (assoc (bt:current-thread) *ws-thread-connections*)))

(defun remove-dead-thread-connections ()
  (setq *ws-thread-connections*
	(remove-if-not #'(lambda (elt) (bt:thread-alive-p (car elt)))
	  *ws-thread-connections*)))

;; (defvar *ws-proof-connections* nil)

;; (defun ws-proof-open (conn)
;;   (format t "~%ws-proof-open called~%")
;;   (push (cons conn (gentemp "conn-")) *ws-pvs-connections*)
;;   (push (cons (bordeaux-threads:current-thread) conn) *ws-thread-connections*))

;; (defun ws-proof-message (conn message)
;;   (format t "~%Got proof message of type ~a from ~a:~%  ~a"
;;     (type-of message) (assoc conn *ws-pvs-connections*) message)
;;   ;;(wsd:send conn (format nil "Got PVS message: ~a" message))
;;   (format t "~%Got proof request from ~a:~%  ~a" (assoc con *ws-proof-connections*) json-request)
;;   (if t
;;       (wsd:send con (format nil "Got proof request: ~a" json-request))
;;       (handler-case
;; 	  (let* ((json:*json-identifier-name-to-lisp* #'identity)
;; 		 (req-str (pvs:bytestring-to-string json-request))
;; 		 (request (json:decode-json-from-string req-str))
;; 		 (id (assoc conn *ws-proof-connections*))
;; 		 (method (cdr (assoc :method request :test #'string-equal)))
;; 		 (params (cdr (assoc :params request :test #'string-equal)))
;; 		 (*print-pretty* nil))
;; 	    ;; (setq *last-request* (list method params id client-url))
;; 	    ;; (apply #'pvs-json:process-json-request pvs-xml-rpc::*last-request*)
;; 	    ;; (format t "~%xmlrpc-pvs-request: current-process = ~a~%   request = ~a~%"
;; 	    ;;   mp:*current-process* request)
;; 	    (let* ((result (pvs-json:process-json-request method params id client-url))
;; 		   (jresult (json:encode-json-to-string result)))
;; 	      ;; (format t "~%xmlrpc-pvs-request end: current-process = ~a~%   result = ~s~%"
;; 	      ;;   mp:*current-process* jresult)
;; 	      (wsd:send con jresult)))
;; 	;; Note: id will not be available if this error is hit
;; 	(error (c) (-error (format nil "~a" c))))))

;; (defun ws-proof-close (conn code reason)
;;   (let ((elt (assoc conn *ws-proof-connections*)))
;;     (format t "~%Closing proof connection for ~a:~%  code: ~a~%  reason: ~a"
;;       (cdr elt) code reason)
;;     (setf *ws-proof-connections* (delete elt *ws-proof-connections*))))

;; (defun ws-proof-error (conn errmsg)
;;   ;; Happens when the connection is dropped
;;   (format t "~%Got proof error from ~a:~%  ~a"
;;     (cdr (assoc conn *ws-proof-connections*)) errmsg)
;;   ;; (defgeneric send (ws data &key start end type code callback))
;;   (wsd:send conn errmsg))

;; In websocket-driver, a WebSocket connection is an instance of the ws
;; class, which exposes an event-driven API. You register event handlers by
;; passing your WebSocket instance as the second argument to a method called
;; on. For example, calling (on :message my-websocket
;; #'some-message-handler) would invoke some-message-handler whenever a new
;; message arrives.

;; The websocket-driver API provides handlers for the following events:

;;  :open: When a connection is opened. Expects a handler with zero arguments.
;;  :message When a message arrives. Expects a handler with one argument, the message received.
;;  :close When a connection closes. Expects a handler with two keyword
;;         args, a “code” and a “reason” for the dropped connection.
;;  :error When some kind of protocol level error occurs. Expects a handler
;;         with one argument, the error message.

;; On open, we set up all the hooks for
;;  pvs-error (msg err &optional file-name place)
;;  pvs-message (str)
;;  pvs-warning (str)
;;  pvs-buffer (name contents &optional display? read-only? append? kind)
;;  pvs-y-or-n (msg &optional yesno-p timeout-p)
;;  pvs-query (prompt &rest args)
;;  pvs-dialog (prompt &rest args)
;; This is needed in order to send notifications, etc. to the corresponding WS connection.
;; so on open, we set up all the hooks, and remove them on close.

;; When a pvs-message is invoked, it needs to know which connection it's
;; associated with, if any. Since each connection is associated with a
;; unique thread, We store the (thread . connection) pair in
;; *ws-thread-connections* When, e.g., pvs-message is invoked, the hook looks
;; up the connection from the current-thread, and if it is there, uses it to
;; send a notification. Hence the server sets up the hooks, and open and close maintain
;; *ws-thread-connections*.

;; (defun set-pvs-hooks ()
;;   ;; (setf pvs:*pvs-message-hook* #'pvs-jsonrpc:pvs-message-hook)
;;   ;; (setf pvs:*pvs-warning-hook* #'ws-pvs-warning-hook)
;;   ;; (setf pvs:*pvs-buffer-hook* #'ws-pvs-buffer-hook)
;;   ;; (setf pvs:*pvs-y-or-n-hook* #'pvs-jsonrpc:pvs-y-or-n-hook)
;;   ;; (setf pvs:*pvs-query-hook* #'ws-pvs-query-hook)
;;   ;; (setf pvs:*pvs-dialog-hook* #'ws-pvs-dialog-hook)
;;   )
