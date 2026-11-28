;;; scene.fx: a scene of solid shapes in space, as a program describes one
;;; to be looked at: meshes of triangles, each of one colour, under a name.
;;;
;;; It says nothing of how it is written down or shown: glb.fx writes one as
;;; binary glTF, which Heist's viewer (front/viewer) and every browser's
;;; own tools read. Another format is another writer of the same scene.
;;;
;;; A mesh is built by adding shapes to a `shape` (balls, rods), which
;;; keeps its lists backwards, and is made a mesh at the end (`mesh-of`).
;;; Coordinates are f64, in whatever unit the program likes: a viewer fits
;;; what it is given. Right-handed, y up (glTF's).
;;;
;;; A module file of no state: (define scene (load-module "kit/scene.fx")).

(hide (define kit-macros (load-module "macros.fx"))
      (import-with-syntax kit-macros (only loop)))

(define-type f64s (listof f64 acyclic))
(define-type ints (listof int acyclic))
"A colour: red, green and blue, each 0 to 255."
(define-type colour (productof (#:r int) (#:g int) (#:b int)))
"Triangles of one colour: each vertex's place (x y z, one after another)
and the way its surface faces there (as long as 1), and the triangles, each
three vertices by number, counter-clockwise seen from outside."
(define-type mesh (productof (#:positions f64s) (#:normals f64s) (#:indices ints) (#:colour colour)))
(define-type meshes (listof mesh acyclic))
"A scene: its name (a viewer shown a scene of a name it already shows
puts the new in the old's place, the view kept) and its meshes."
(define-type scene (productof (#:name string) (#:meshes meshes)))

"A mesh being built: its lists backwards, and how many vertices so far."
(define-type shape (productof (#:positions f64s) (#:normals f64s) (#:indices ints) (#:count int)))
(define no-shape shape (product (#:positions nil) (#:normals nil) (#:indices nil) (#:count 0)))

(define rgb (subr pure (int int int) colour) (lambda (r g b) (product (#:r r) (#:g g) (#:b b))))

"`s`, finished, in colour `c`."
(define mesh-of (subr spin (shape colour) mesh)
  (lambda (s c)
    (product (#:positions (reverse (extract s #:positions))) (#:normals (reverse (extract s #:normals)))
             (#:indices (reverse (extract s #:indices))) (#:colour c))))

(hide (define pi f64 (f64-acos (f64-neg (int->f64 1)))))
(hide (define zero f64 (int->f64 0)))
(hide (define one f64 (int->f64 1)))

"`s` and a ball of radius `r` about (x, y, z): 8 rings of 12."
(define add-ball (subr spin (shape f64 f64 f64 f64) shape)
  (lambda (s x y z r)
    (let* ((rings 8) (around 12) (base (extract s #:count))
           ;; Vertices: ring i (0 the top, `rings` the bottom), j round it (the last over the first).
           (verts (loop go spin ((i int 0) (j int 0) (ps f64s (extract s #:positions)) (ns f64s (extract s #:normals)))
                         (productof (#:p f64s) (#:n f64s))
                    (cond ((> i rings) (product (#:p ps) (#:n ns)))
                          ((> j around) (go (+ i 1) 0 ps ns))
                          (else
                           (let* ((down (f64/ (f64* pi (int->f64 i)) (int->f64 rings)))
                                  (round (f64/ (f64* (f64* pi (int->f64 2)) (int->f64 j)) (int->f64 around)))
                                  (nx (f64* (f64-sin down) (f64-cos round)))
                                  (ny (f64-cos down))
                                  (nz (f64* (f64-sin down) (f64-sin round))))
                             (go i (+ j 1)
                                 (cons (f64+ z (f64* r nz)) (cons (f64+ y (f64* r ny)) (cons (f64+ x (f64* r nx)) ps)))
                                 (cons nz (cons ny (cons nx ns)))))))))
           (tris (loop go spin ((i int 0) (j int 0) (is ints (extract s #:indices))) ints
                   (cond ((>= i rings) is)
                         ((>= j around) (go (+ i 1) 0 is))
                         (else
                          (let* ((a (+ base (+ (* i (+ around 1)) j))) (b (+ a 1))
                                 (c (+ a (+ around 1))) (d (+ c 1)))
                            ;; a b over c d: two triangles, facing out.
                            (go i (+ j 1) (cons d (cons b (cons c (cons c (cons b (cons a is)))))))))))))
      (product (#:positions (extract verts #:p)) (#:normals (extract verts #:n)) (#:indices tris)
               (#:count (+ base (* (+ rings 1) (+ around 1))))))))

"`s` and a rod of radius `r` from (x1, y1, z1) to (x2, y2, z2): 8 sides,
its ends open (they are for inside a ball each). Nothing, if the two are
one place."
(define add-rod (subr spin (shape f64 f64 f64 f64 f64 f64 f64) shape)
  (lambda (s x1 y1 z1 x2 y2 z2 r)
    (let* ((dx (f64- x2 x1)) (dy (f64- y2 y1)) (dz (f64- z2 z1))
           (len (f64-sqrt (f64+ (f64+ (f64* dx dx) (f64* dy dy)) (f64* dz dz)))))
      (if (not (f64> len zero)) s
          (let* ((dx (f64/ dx len)) (dy (f64/ dy len)) (dz (f64/ dz len))
                 ;; u: across the rod, by the axis it is least along. v: across both.
                 (ax (f64-abs dx)) (ay (f64-abs dy)) (az (f64-abs dz))
                 (ex (if (and (f64<= ax ay) (f64<= ax az)) one zero))
                 (ey (if (and (f64= ex zero) (f64<= ay az)) one zero))
                 (ez (if (and (f64= ex zero) (f64= ey zero)) one zero))
                 (ux0 (f64- (f64* dy ez) (f64* dz ey))) (uy0 (f64- (f64* dz ex) (f64* dx ez))) (uz0 (f64- (f64* dx ey) (f64* dy ex)))
                 (ul (f64-sqrt (f64+ (f64+ (f64* ux0 ux0) (f64* uy0 uy0)) (f64* uz0 uz0))))
                 (ux (f64/ ux0 ul)) (uy (f64/ uy0 ul)) (uz (f64/ uz0 ul))
                 (vx (f64- (f64* dy uz) (f64* dz uy))) (vy (f64- (f64* dz ux) (f64* dx uz))) (vz (f64- (f64* dx uy) (f64* dy ux)))
                 (sides 8) (base (extract s #:count))
                 ;; Round the rod: a vertex at each end, the first side again at the last.
                 (verts (loop go spin ((j int 0) (ps f64s (extract s #:positions)) (ns f64s (extract s #:normals)))
                               (productof (#:p f64s) (#:n f64s))
                          (if (> j sides) (product (#:p ps) (#:n ns))
                              (let* ((a (f64/ (f64* (f64* pi (int->f64 2)) (int->f64 j)) (int->f64 sides)))
                                     (c (f64-cos a)) (sn (f64-sin a))
                                     (nx (f64+ (f64* c ux) (f64* sn vx))) (ny (f64+ (f64* c uy) (f64* sn vy))) (nz (f64+ (f64* c uz) (f64* sn vz))))
                                (go (+ j 1)
                                    (cons (f64+ z2 (f64* r nz)) (cons (f64+ y2 (f64* r ny)) (cons (f64+ x2 (f64* r nx))
                                      (cons (f64+ z1 (f64* r nz)) (cons (f64+ y1 (f64* r ny)) (cons (f64+ x1 (f64* r nx)) ps))))))
                                    (cons nz (cons ny (cons nx (cons nz (cons ny (cons nx ns)))))))))))
                 (tris (loop go spin ((j int 0) (is ints (extract s #:indices))) ints
                         (if (>= j sides) is
                             (let* ((a (+ base (* 2 j))) (b (+ a 1)) (c (+ a 2)) (d (+ a 3)))
                               ;; a (near end) b (far end) at this side, c d at the next.
                               (go (+ j 1) (cons d (cons c (cons b (cons b (cons c (cons a is))))))))))))
            (product (#:positions (extract verts #:p)) (#:normals (extract verts #:n)) (#:indices tris)
                     (#:count (+ base (* 2 (+ sides 1))))))))))
