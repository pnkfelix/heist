;;; glb.fx: a scene (scene.fx) written as binary glTF 2.0, a `.glb`: one
;;; file, a header, the scene's description as JSON, and its numbers as
;;; bytes (little-endian: 32-bit floats for places and facings, 32-bit
;;; whole numbers for triangles). Each mesh is a node, a mesh of one
;;; primitive and a material of its colour. The scene's name is the glTF
;;; scene's.
;;;
;;; Bytes are a string of characters below 256, as elsewhere in Heist.
;;; `glb-literal` is the file as a tagged literal, `#Lglb"..."`, its
;;; base64: what a program prints for a front end to show the scene.
;;;
;;; A module file of no state: (define glb (load-module "kit/glb.fx")).

(hide (define kit-macros (load-module "macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-scene (load-module "scene.fx"))
      (import kit-scene (type scene mesh meshes f64s ints colour)))
(hide (define kit-images (load-module "images.fx"))
      (import kit-images base64-encode))
(hide (define kit-literals (load-module "literals.fx"))
      (import kit-literals literal-written))

(define-type chars (listof char acyclic))

;; `n` (below 2^32) as four bytes, least first, onto `acc` (which is backwards).
(hide (define push-u32 (subr pure (int chars) chars)
  (lambda (n acc)
    (cons (integer->char (remainder (quotient n 16777216) 256))
          (cons (integer->char (remainder (quotient n 65536) 256))
                (cons (integer->char (remainder (quotient n 256) 256))
                      (cons (integer->char (remainder n 256)) acc)))))))
(hide (define push-f32 (subr pure (f64 chars) chars)
  (lambda (x acc) (push-u32 (u32->int (f32->bits (f64->f32 x))) acc))))
(hide (define push-text (subr spin (string chars) chars)
  (lambda (s acc)
    (loop go spin ((i int 0) (acc chars acc)) chars
      (if (>= i (string-length s)) acc (go (+ i 1) (cons (string-ref s i) acc)))))))

(hide (define count-f (subr spin (f64s) int)
  (lambda (l) (loop go spin ((l f64s l) (k int 0)) int (if (null? l) k (go (cdr l) (+ k 1)))))))
(hide (define count-i (subr spin (ints) int)
  (lambda (l) (loop go spin ((l ints l) (k int 0)) int (if (null? l) k (go (cdr l) (+ k 1)))))))

;; The least (`most` not) or the most of every third of `l` from its `k`th: a coordinate's bound.
(hide (define bound (subr spin (f64s int bool) f64)
  (lambda (l k most)
    (loop go spin ((l f64s l) (i int 0) (b f64 (int->f64 0)) (any bool #f)) f64
      (cond ((null? l) b)
            ((= (remainder i 3) k)
             (go (cdr l) (+ i 1) (if (or (not any) (if most (f64> (car l) b) (f64< (car l) b))) (car l) b) #t))
            (else (go (cdr l) (+ i 1) b any)))))))

;; A name as a JSON string: what would end it or is not plain ASCII left out.
(hide (define quoted (subr spin (string) string)
  (lambda (s)
    (list->string
     (cons #\" (loop go spin ((i int 0)) chars
                 (if (>= i (string-length s)) (list #\")
                     (let* ((c (string-ref s i)) (k (char->integer c)))
                       (if (or (< k 32) (> k 126) (char=? c #\") (char=? c #\\)) (go (+ i 1)) (cons c (go (+ i 1))))))))))))

"`sc` as a `.glb` file's bytes."
(define glb (subr spin (scene) string)
  (lambda (sc)
    (let* ((ms (extract sc #:meshes))
           (n (loop go spin ((l meshes ms) (k int 0)) int (if (null? l) k (go (cdr l) (+ k 1)))))
           (num (lambda ((k int)) (int->string k)))
           (real (lambda ((x f64)) (f64->string x)))
           ;; The numbers: for each mesh its places, its facings, its triangles. All in fours.
           (bin (loop go spin ((l meshes ms) (acc chars nil)) chars
                  (if (null? l) acc
                      (let* ((m (car l))
                             (a (loop f spin ((p f64s (extract m #:positions)) (acc chars acc)) chars (if (null? p) acc (f (cdr p) (push-f32 (car p) acc)))))
                             (b (loop f spin ((p f64s (extract m #:normals)) (acc chars a)) chars (if (null? p) acc (f (cdr p) (push-f32 (car p) acc)))))
                             (c (loop f spin ((p ints (extract m #:indices)) (acc chars b)) chars (if (null? p) acc (f (cdr p) (push-u32 (car p) acc))))))
                        (go (cdr l) c)))))
           (bin-length (loop go spin ((l meshes ms) (k int 0)) int
                         (if (null? l) k
                             (go (cdr l) (+ k (* 4 (+ (+ (count-f (extract (car l) #:positions)) (count-f (extract (car l) #:normals)))
                                                       (count-i (extract (car l) #:indices)))))))))
           (each (lambda ((what (subr spin (mesh int int) string)))
                   ;; `what` of each mesh, its number and where its bytes start; with commas.
                   (loop go spin ((l meshes ms) (i int 0) (at int 0) (acc string "")) string
                     (if (null? l) acc
                         (let ((m (car l)))
                           (go (cdr l) (+ i 1)
                               (+ at (* 4 (+ (+ (count-f (extract m #:positions)) (count-f (extract m #:normals))) (count-i (extract m #:indices)))))
                               (string-append acc (if (= i 0) "" ",") (what m i at))))))))
           (json (string-append
                  "{\"asset\":{\"version\":\"2.0\",\"generator\":\"heist kit/glb.fx\"},\"scene\":0,\"scenes\":[{\"name\":" (quoted (extract sc #:name))
                  ",\"nodes\":[" (each (lambda ((m mesh) (i int) (at int)) (num i))) "]}],\"nodes\":["
                  (each (lambda ((m mesh) (i int) (at int)) (string-append "{\"mesh\":" (num i) "}")))
                  "],\"meshes\":["
                  (each (lambda ((m mesh) (i int) (at int))
                          (string-append "{\"primitives\":[{\"attributes\":{\"POSITION\":" (num (* 3 i)) ",\"NORMAL\":" (num (+ (* 3 i) 1))
                                         "},\"indices\":" (num (+ (* 3 i) 2)) ",\"material\":" (num i) "}]}")))
                  "],\"materials\":["
                  (each (lambda ((m mesh) (i int) (at int))
                          (let ((c (extract m #:colour))
                                (part (lambda ((k int)) (real (f64/ (int->f64 k) (int->f64 255))))))
                            (string-append "{\"pbrMetallicRoughness\":{\"baseColorFactor\":[" (part (extract c #:r)) "," (part (extract c #:g)) ","
                                           (part (extract c #:b)) ",1],\"metallicFactor\":0,\"roughnessFactor\":0.6}}"))))
                  "],\"accessors\":["
                  (each (lambda ((m mesh) (i int) (at int))
                          (let* ((p (extract m #:positions)) (vs (quotient (count-f p) 3)))
                            (string-append
                             "{\"bufferView\":" (num (* 3 i)) ",\"componentType\":5126,\"count\":" (num vs) ",\"type\":\"VEC3\",\"min\":["
                             (real (bound p 0 #f)) "," (real (bound p 1 #f)) "," (real (bound p 2 #f)) "],\"max\":["
                             (real (bound p 0 #t)) "," (real (bound p 1 #t)) "," (real (bound p 2 #t)) "]},"
                             "{\"bufferView\":" (num (+ (* 3 i) 1)) ",\"componentType\":5126,\"count\":" (num vs) ",\"type\":\"VEC3\"},"
                             "{\"bufferView\":" (num (+ (* 3 i) 2)) ",\"componentType\":5125,\"count\":" (num (count-i (extract m #:indices))) ",\"type\":\"SCALAR\"}"))))
                  "],\"bufferViews\":["
                  (each (lambda ((m mesh) (i int) (at int))
                          (let ((pl (* 4 (count-f (extract m #:positions)))) (nl (* 4 (count-f (extract m #:normals)))) (il (* 4 (count-i (extract m #:indices)))))
                            (string-append
                             "{\"buffer\":0,\"byteOffset\":" (num at) ",\"byteLength\":" (num pl) ",\"target\":34962},"
                             "{\"buffer\":0,\"byteOffset\":" (num (+ at pl)) ",\"byteLength\":" (num nl) ",\"target\":34962},"
                             "{\"buffer\":0,\"byteOffset\":" (num (+ at (+ pl nl))) ",\"byteLength\":" (num il) ",\"target\":34963}"))))
                  "],\"buffers\":[{\"byteLength\":" (num bin-length) "}]}"))
           ;; The JSON, spaces after it to a length in fours.
           (pad (remainder (- 4 (remainder (string-length json) 4)) 4))
           (json-length (+ (string-length json) pad))
           (total (+ 12 (+ (+ 8 json-length) (if (= bin-length 0) 0 (+ 8 bin-length)))))
           (head (push-u32 1313821514 (push-u32 json-length (push-u32 total (push-u32 2 (push-u32 1179937895 nil))))))
           (with-json (loop go spin ((k int 0) (acc chars (push-text json head))) chars (if (>= k pad) acc (go (+ k 1) (cons #\space acc))))))
      (string-append (list->string (reverse with-json))
                     (if (= bin-length 0) ""
                         (string-append (list->string (reverse (push-u32 5130562 (push-u32 bin-length nil))))
                                        (list->string (reverse bin))))))))

"`sc` as a tagged literal, `#Lglb\"...\"`: the base64 of its `.glb`."
(define glb-literal (subr spin (scene) string)
  (lambda (sc) (literal-written "glb" (base64-encode (glb sc)))))
