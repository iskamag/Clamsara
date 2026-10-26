;;; Ordinary Lisp source, evaluated unchanged by native Lisp and Maclina.
;;; Keeps a long-lived tree, replaces a cached tree through an old pair, and
;;; checks both after every round of recursive temporary tree allocation.
(labels ((build (depth)
           (if (= depth 0) (cons 0 0)
               (cons (build (1- depth)) (build (1- depth)))))
         (nodes (tree)
           (if (consp (car tree)) (+ 1 (nodes (car tree)) (nodes (cdr tree))) 1)))
  (let* ((long-lived (build 5))
         (capture (lambda () long-lived))
         (cache (cons long-lived (build 6)))
         (alias cache)
         (round 0)
         (checksum 0)
         (fresh nil))
    (tagbody
     again
       (setq fresh (build 6))
       (rplacd cache fresh)
       (if (not (eq cache alias)) (error "Lost shared identity"))
       (if (not (= 63 (nodes (funcall capture)))) (error "Lost captured tree"))
       (if (not (= 63 (nodes (car cache)))) (error "Lost old tree"))
       (if (not (= 127 (nodes (cdr cache)))) (error "Lost cached tree"))
       (setq checksum (+ checksum (nodes (cdr alias))))
       (setq round (1+ round))
       (if (< round 200) (go again)))
    checksum))
