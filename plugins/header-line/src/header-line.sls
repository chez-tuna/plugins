#!tuna
(import (views) (layout) (ui) (web) (haml) (tables))

(tables:define-table segments
  "Where segments show: each segment's order number, a real number; smaller numbers draw further left.")

(define (%segment-html name view)
  (let ([content (ui:segment-content name view)])
    (and content (ui:segment-element name "header-line-segment" content))))

;; Equal numbers keep the order of tables:entries, the order first placed,
;; since list-sort is stable.
(define (%placed-segments)
  (map car (list-sort (lambda (a b) (< (cdr a) (cdr b))) (ui:placed-segments segments real?))))

(define (%number-text x)
  (if (integer? x)
      (number->string (exact x))
      (number->string (/ (round (* (inexact x) 10000.0)) 10000.0))))

;; The line's text starts where the view's does, so it carries the view's
;; gutter width and text scale, which views writes on the view's own
;; element, out of the line's reach.
(define (%line view client)
  (let ([shown (filter values (map (lambda (name) (%segment-html name view)) (%placed-segments)))])
    (and (pair? shown)
         (let-values ([(scale step) (views:with-view view (values (views:text-scale) (views:text-scale-step)))])
           (let ([gutter (string-append "--header-line-gutter: "
                                        (%number-text (if client (views:gutter-size view client) 0)) "em")])
             (haml (:div.header-line ([data-text-scale (not (fx= scale 0))]
                                      [style (if (fx= scale 0)
                                                 gutter
                                                 (string-append gutter "; --header-line-text-scale: "
                                                                (%number-text (expt step scale))))])
                     (:div.header-line-content shown))))))))

;; The view is drawn first, so its gutter for the client is this screen's.
(define (%add-header-line draw-view-atom node view client)
  (let ([content (draw-view-atom node view client)])
    (if (and (layout:view-node view) (not (layout:locked? node)) (views:buffer view))
        (let ([line (%line view client)])
          (if line (list line content) content))
        content)))

(tables:set! web:stylesheets 'header-line "header-line/header-line.css")
(tables:set! web:scripts 'header-line "header-line/header-line.js")
(advice-add! layout:draw-view-atom %add-header-line)
