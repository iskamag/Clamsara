;;;; src/client/roots.lisp -- paper-v14 root providers and snapshots.
;;;; No implicit global root map or provider fallback is installed.

(in-package #:clamsara)

(defgeneric register-root-provider (root-client provider-id capacity provider))
(defgeneric map-provider-roots (provider function))
;;; Provider-owned raw locations. The root service grants their generation
;;; protection; these entries do not independently grant mutator access.
(defgeneric provider-root-kind (location))
(defgeneric provider-root-load (location))
(defgeneric provider-root-store (location reference))
(defgeneric unregister-root-provider (root-client provider-token))
;;; Optional maintained nursery inputs. These producer hooks run in the root
;;; service's existing serialized entry; they do not grant a snapshot borrow.
(defgeneric root-provider-maintenance-mode (provider))
(defmethod root-provider-maintenance-mode ((provider t))
  (declare (ignore provider)) :unsupported)
(defgeneric %root-entry-initializing (client entry provider location))
(defmethod %root-entry-initializing ((client t) entry provider location)
  (declare (ignore client entry provider location)) (values))
(defgeneric %root-entry-retiring (client entry))
(defmethod %root-entry-retiring ((client t) entry)
  (declare (ignore client entry)) (values))
(defun %root-entry-producer-ack (&optional (value nil supplied-p) &rest excess)
  (declare (ignore value excess))
  (when supplied-p (error "Root-entry producer must return no values"))
  (values))
;;; Consumers retire their custody only after the entire generic invocation
;;; returns its exact zero-value acknowledgement, including every qualifier.
(defun %unregister-root-provider-with-ack (root-client provider-token)
  (multiple-value-call
      (lambda (&optional (unexpected nil supplied-p) &rest extra)
        (declare (ignore unexpected extra))
        (when supplied-p
          (error "UNREGISTER-ROOT-PROVIDER must return no values"))
        (values))
    (unregister-root-provider root-client provider-token)))
(defgeneric with-root-snapshot (root-client coverage function))
(defgeneric map-root-locations (snapshot function))
(defgeneric load-root (root-client location))
(defgeneric store-root (root-client location reference))
(defgeneric root-location-kind (root-client location))
;;; Optional bounded identity projection for staged root correction. Called only
;;; during a live snapshot borrow; returns ordinal, fixed domain bound, and
;;; interpretation generation. Retaining these values never retains a location.
(defgeneric root-location-identity (root-client location))
(defgeneric root-provider-load (root-client provider-token location))
(defgeneric root-provider-read (root-client context provider-token location))
(defgeneric root-provider-store
    (root-client context provider-token location reference))
