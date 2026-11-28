;;; space.fx: ring's pure graphs in three dimensions, as a page a browser
;;; shows and its reader turns.
;;;
;;; `spread3` puts a graph's vertices in space by distance, as stress.fx
;;; does on the page: two vertices as far apart as the shortest way between
;;; them along edges, as nearly as may be (the nearer pairs counting for
;;; more). In floating point: nothing here is a pixel. It begins from a
;;; fixed arrangement (round a circle, up and down by a turn that never
;;; repeats), so the same graph always comes out the same.
;;;
;;; `space-page` is the picture: a whole HTML page, of itself (no file but
;;; it, nothing fetched), which draws the dots and lines on a canvas, the
;;; nearer darker and larger. Dragging turns it; the wheel brings it nearer
;;; or further; a click on a dot turns the graph about that dot from then
;;; on and marks its neighbours; a double click goes back to the whole.
;;; Its address may say where to begin, `#turn=YAW,PITCH` in degrees and
;;; `about=VERTEX` (so that a still of a given view can be taken). It is a
;;; page and not an image: an image is not given the mouse. `space-literal`
;;; is the page as an `#Lhtml` literal, which Heist's editor shows in a
;;; text and, if its user says so, runs. ASCII only.
;;;
;;; A module file of no state: (define space (load-module "ring/space.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define svg (load-module "../blueprint/svg.fx"))
      (import svg xml-escape))
(hide (define kit-images (load-module "../kit/images.fx"))
      (import kit-images html-literal))
(hide (define kit-scene (load-module "../kit/scene.fx"))
      (import kit-scene no-shape add-ball add-rod mesh-of rgb (type scene shape)))
(hide (define kit-glb (load-module "../kit/glb.fx"))
      (import kit-glb glb-literal))
(hide (define pure (load-module "pure.fx"))
      (import pure (type graph link links)))

(define-type ints (listof int acyclic))
"Where each vertex is in space: hundredths of an edge's length."
(define-type places3 (productof (#:x ints) (#:y ints) (#:z ints)))

"`g` in space, by distance, after `rounds` rounds from the beginning (0:
the beginning itself; 300 is as settled as it gets)."
(define spread3-after (subr spin (graph int) places3)
  (lambda (g rounds)
    (letregion r
      (let* ((n (extract g #:n)) (far 1000000) (zero (int->f64 0))
             (d (the (arrayof int r) (make-array (max 1 (* n n)) far)))
             (x (the (arrayof f64 r) (make-array (max n 1) zero)))
             (y (the (arrayof f64 r) (make-array (max n 1) zero)))
             (z (the (arrayof f64 r) (make-array (max n 1) zero)))
             (pi (f64-acos (f64-neg (int->f64 1))))
             (size (int->f64 (max 1 (quotient n 3))))
             (listed (lambda ((a (arrayof f64 r)))
                       (loop go (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
                         (if (< i 0) acc
                             (go (- i 1) (cons (f64->int (f64-round (f64* (int->f64 100) (array-ref a i)))) acc)))))))
        (begin
          ;; How far apart in the graph: the shortest way; not joined at all, one more than the most.
          (loop go (maxeff spin (write r)) ((i int 0)) unit
            (if (>= i n) #u (begin (array-set! d (+ (* i n) i) 0) (go (+ i 1)))))
          (loop go (maxeff spin (write r)) ((es links (extract g #:edges))) unit
            (if (null? es) #u
                (let ((a (extract (car es) #:a)) (b (extract (car es) #:b)))
                  (begin (array-set! d (+ (* a n) b) 1) (array-set! d (+ (* b n) a) 1) (go (cdr es))))))
          (loop by (maxeff spin (read r) (write r)) ((m int 0)) unit
            (if (>= m n) #u
                (begin
                  (loop from (maxeff spin (read r) (write r)) ((i int 0)) unit
                    (if (>= i n) #u
                        (begin
                          (loop to (maxeff spin (read r) (write r)) ((j int 0)) unit
                            (if (>= j n) #u
                                (let ((via (+ (array-ref d (+ (* i n) m)) (array-ref d (+ (* m n) j)))))
                                  (begin (if (< via (array-ref d (+ (* i n) j))) (array-set! d (+ (* i n) j) via) #u)
                                         (to (+ j 1))))))
                          (from (+ i 1)))))
                  (by (+ m 1)))))
          (let ((most (loop go (maxeff spin (read r)) ((i int 0) (m int 0)) int
                        (if (>= i (* n n)) m (go (+ i 1) (if (>= (array-ref d i) far) m (max m (array-ref d i))))))))
            (loop go (maxeff spin (read r) (write r)) ((i int 0)) unit
              (if (>= i (* n n)) #u
                  (begin (if (>= (array-ref d i) far) (array-set! d i (+ most 1)) #u) (go (+ i 1))))))
          ;; The beginning.
          (loop go (maxeff spin (write r)) ((i int 0)) unit
            (if (>= i n) #u
                (let ((a (f64/ (f64* (f64* pi (int->f64 2)) (int->f64 i)) (int->f64 (max n 1))))
                      (b (f64/ (f64* (int->f64 2399963) (int->f64 i)) (int->f64 1000000))))
                  (begin (array-set! x i (f64* size (f64-cos a)))
                         (array-set! y i (f64* size (f64-sin a)))
                         (array-set! z i (f64* size (f64-sin b)))
                         (go (+ i 1))))))
          ;; Each vertex in turn to where the others would have it.
          (loop round (maxeff spin (read r) (write r)) ((k int 0)) unit
            (if (>= k rounds) #u
                (begin
                  (loop each (maxeff spin (read r) (write r)) ((i int 0)) unit
                    (if (>= i n) #u
                        (begin
                          (loop go (maxeff spin (read r) (write r)) ((j int 0) (sx f64 zero) (sy f64 zero) (sz f64 zero) (sw f64 zero)) unit
                            (cond ((>= j n)
                                   (if (f64> sw zero)
                                       (begin (array-set! x i (f64/ sx sw)) (array-set! y i (f64/ sy sw)) (array-set! z i (f64/ sz sw)))
                                       #u))
                                  ((= j i) (go (+ j 1) sx sy sz sw))
                                  (else
                                   (let* ((want (int->f64 (array-ref d (+ (* i n) j))))
                                          (w (f64/ (int->f64 1) (f64* want want)))
                                          (dx (f64- (array-ref x i) (array-ref x j)))
                                          (dy (f64- (array-ref y i) (array-ref y j)))
                                          (dz (f64- (array-ref z i) (array-ref z j)))
                                          (here (f64-sqrt (f64+ (f64+ (f64* dx dx) (f64* dy dy)) (f64* dz dz))))
                                          (pull (if (f64> here zero) (f64/ want here) zero)))
                                     (go (+ j 1)
                                         (f64+ sx (f64* w (f64+ (array-ref x j) (f64* pull dx))))
                                         (f64+ sy (f64* w (f64+ (array-ref y j) (f64* pull dy))))
                                         (f64+ sz (f64* w (f64+ (array-ref z j) (f64* pull dz))))
                                         (f64+ sw w))))))
                          (each (+ i 1)))))
                  (round (+ k 1)))))
          (product (#:x (listed x)) (#:y (listed y)) (#:z (listed z))))))))

"`g` in space, by distance."
(define spread3 (subr spin (graph) places3) (lambda (g) (spread3-after g 300)))

(hide (define script string
"var c=document.getElementById('c'),g=c.getContext('2d');
var yaw=0.5,pitch=0.35,zoom=1,about=-1,W=0,H=0,down=null,moved=0,Q=[];
var m=/turn=(-?[0-9.]+),(-?[0-9.]+)/.exec(location.hash);
if(m){yaw=m[1]*Math.PI/180;pitch=m[2]*Math.PI/180;}
m=/about=([0-9]+)/.exec(location.hash);
if(m&&+m[1]<P.length)about=+m[1];
var C=[0,0,0],R=1,i,k;
for(i=0;i<P.length;i++)for(k=0;k<3;k++)C[k]+=P[i][k]/P.length;
for(i=0;i<P.length;i++){var q=0;for(k=0;k<3;k++)q+=(P[i][k]-C[k])*(P[i][k]-C[k]);R=Math.max(R,Math.sqrt(q));}
function place(i){
  var o=about<0?C:P[about],p=P[i],x=p[0]-o[0],y=p[1]-o[1],z=p[2]-o[2];
  var cy=Math.cos(yaw),sy=Math.sin(yaw),cp=Math.cos(pitch),sp=Math.sin(pitch);
  var x1=x*cy+z*sy,z1=z*cy-x*sy,y1=y*cp-z1*sp,z2=y*sp+z1*cp;
  var d=3*R,s=zoom*Math.min(W,H)*0.38/R*d/(d+z2);
  return [W/2+x1*s,H/2+y1*s,z2];
}
function near(z){var t=(R-z)/(2*R);return Math.max(0,Math.min(1,t));}
function joined(a,b){for(var i=0;i<E.length;i++)if((E[i][0]==a&&E[i][1]==b)||(E[i][0]==b&&E[i][1]==a))return true;return false;}
function draw(){
  var r=window.devicePixelRatio||1;W=c.clientWidth;H=c.clientHeight;
  c.width=W*r;c.height=H*r;g.setTransform(r,0,0,r,0,0);g.clearRect(0,0,W,H);
  Q=[];for(var i=0;i<P.length;i++)Q.push(place(i));
  var es=E.slice().sort(function(a,b){return (Q[b[0]][2]+Q[b[1]][2])-(Q[a[0]][2]+Q[a[1]][2]);});
  for(i=0;i<es.length;i++){
    var a=Q[es[i][0]],b=Q[es[i][1]],t=near((a[2]+b[2])/2);
    var hot=about>=0&&(es[i][0]==about||es[i][1]==about);
    g.strokeStyle=hot?'rgba(47,95,208,'+(0.5+0.5*t)+')':'rgba(91,98,112,'+(0.2+0.8*t)+')';
    g.lineWidth=0.7+1.1*t;g.beginPath();g.moveTo(a[0],a[1]);g.lineTo(b[0],b[1]);g.stroke();
  }
  var vs=[];for(i=0;i<P.length;i++)vs.push(i);
  vs.sort(function(a,b){return Q[b][2]-Q[a][2];});
  for(i=0;i<vs.length;i++){
    var v=vs[i],q=Q[v],u=near(q[2]);
    g.fillStyle=v==about?'#2f5fd0':(about>=0&&joined(v,about))?'rgba(47,95,208,'+(0.45+0.55*u)+')':'rgba(31,36,48,'+(0.3+0.7*u)+')';
    g.beginPath();g.arc(q[0],q[1],2.5+3*u,0,2*Math.PI);g.fill();
  }
}
c.addEventListener('pointerdown',function(e){down=[e.clientX,e.clientY];moved=0;c.setPointerCapture(e.pointerId);});
c.addEventListener('pointermove',function(e){
  if(!down)return;var dx=e.clientX-down[0],dy=e.clientY-down[1];
  moved+=Math.abs(dx)+Math.abs(dy);yaw+=dx*0.01;pitch+=dy*0.01;down=[e.clientX,e.clientY];draw();
});
c.addEventListener('pointerup',function(e){
  if(down&&moved<4){
    var best=-1,least=144;
    for(var i=0;i<Q.length;i++){var dx=Q[i][0]-e.clientX,dy=Q[i][1]-e.clientY,q=dx*dx+dy*dy;if(q<least){least=q;best=i;}}
    if(best>=0){about=best;draw();}
  }
  down=null;
});
c.addEventListener('dblclick',function(){about=-1;draw();});
c.addEventListener('wheel',function(e){e.preventDefault();zoom*=Math.exp(-e.deltaY*0.001);draw();},{passive:false});
window.addEventListener('keydown',function(e){
  if(e.key=='ArrowLeft')yaw-=0.1;else if(e.key=='ArrowRight')yaw+=0.1;
  else if(e.key=='ArrowUp')pitch-=0.1;else if(e.key=='ArrowDown')pitch+=0.1;else return;
  e.preventDefault();draw();
});
window.addEventListener('resize',draw);
draw();
"))

"A page that shows `g` with its vertices where `p` has them in space, to
be turned by its reader; `title` at its top."
(define space-page (subr spin (string graph places3) string)
  (lambda (title g p)
    (let* ((points (loop go spin ((xs ints (extract p #:x)) (ys ints (extract p #:y)) (zs ints (extract p #:z)) (acc string "")) string
                     (if (or (null? xs) (null? ys) (null? zs)) acc
                         (go (cdr xs) (cdr ys) (cdr zs)
                             (string-append acc (if (string=? acc "") "" ",")
                                            "[" (int->string (car xs)) "," (int->string (car ys)) "," (int->string (car zs)) "]")))))
           (edges (loop go spin ((es links (extract g #:edges)) (acc string "")) string
                    (if (null? es) acc
                        (go (cdr es)
                            (string-append acc (if (string=? acc "") "" ",")
                                           "[" (int->string (extract (car es) #:a)) "," (int->string (extract (car es) #:b)) "]"))))))
      (string-append
       "<!DOCTYPE html>\n<html data-width=\"480\" data-height=\"360\"><head><meta charset='utf-8'><title>" (xml-escape title) "</title>\n"
       "<style>html,body{margin:0;height:100%;background:#fbfbf8;font-family:monospace;color:#1f2430;overflow:hidden}"
       "canvas{display:block;width:100%;height:100%;cursor:grab;touch-action:none}"
       "#t{position:absolute;left:12px;top:8px;font-size:13px}"
       "#h{position:absolute;left:12px;bottom:8px;font-size:11px;color:#5b6270}</style></head>\n"
       "<body><canvas id='c'></canvas><div id='t'>" (xml-escape title) "</div>"
       "<div id='h'>drag: turn. wheel: nearer or further. click a dot: turn about it. double click: the whole again.</div>\n"
       "<script>\nvar P=[" points "],E=[" edges "];\n" script "</script></body></html>\n"))))

"The page as a tagged literal, `#Lhtml\"...\"`: what a program prints for
Heist's editor to show it in the text, 480 by 360, once its reader has
chosen to have such literals run (M-x literals-in-frames)."
(define space-literal (subr spin (string graph places3) string)
  (lambda (title g p) (html-literal (space-page title g p))))

"`g` with its vertices where `p` has them, as a scene (kit/scene.fx) named
`name`: a ball for each vertex, a rod for each edge; an edge's length
about 1."
(define space-scene (subr spin (string graph places3) scene)
  (lambda (name g p)
    (let* ((at (lambda ((l ints) (i int))
                 (loop go spin ((l ints l) (i int i)) f64
                   (cond ((null? l) (int->f64 0)) ((= i 0) (f64/ (int->f64 (car l)) (int->f64 100))) (else (go (cdr l) (- i 1)))))))
           (xs (extract p #:x)) (ys (extract p #:y)) (zs (extract p #:z))
           (balls (loop go spin ((v int 0) (s shape no-shape)) shape
                    (if (>= v (extract g #:n)) s
                        (go (+ v 1) (add-ball s (at xs v) (at ys v) (at zs v) (f64/ (int->f64 9) (int->f64 100)))))))
           (rods (loop go spin ((es links (extract g #:edges)) (s shape no-shape)) shape
                   (if (null? es) s
                       (let ((a (extract (car es) #:a)) (b (extract (car es) #:b)))
                         (go (cdr es) (add-rod s (at xs a) (at ys a) (at zs a) (at xs b) (at ys b) (at zs b)
                                               (f64/ (int->f64 25) (int->f64 1000)))))))))
      (product (#:name name) (#:meshes (list (mesh-of balls (rgb 47 95 208)) (mesh-of rods (rgb 120 128 140))))))))

"That scene as a tagged literal, `#Lglb\"...\"`: what a program prints for a
front end to show the graph in space, to be turned and moved through."
(define space-model (subr spin (string graph places3) string)
  (lambda (name g p) (glb-literal (space-scene name g p))))
