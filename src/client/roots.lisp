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
