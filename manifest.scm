;; Guix environment for laboratory work No. 6.
;; Usage: guix shell -m manifest.scm -- ./run.sh
(use-modules (guix profiles)
             (gnu packages graphviz)
             (gnu packages lisp))

(packages->manifest
 (list sbcl
       graphviz))          ; optional: renders transitions.dot to SVG/PNG
