;;; kit/images.fx: base64 both ways, and images' sizes from their first bytes.

(define images (load-module "../images.fx"))
(import images base64-encode base64-decode base64-decode-prefix base64? image-dimensions base64-image-dimensions
        any-image-dimensions svg? svg-dimensions svg-literal text->bytes bytes->text (type dimensions))

(define is (subr pure (dimensions int int) bool)
  (lambda (d w h) (and (= (extract d #:width) w) (= (extract d #:height) h))))
"The bytes hexadecimal `h` says."
(define bytes (subr spin (string) string)
  (lambda (h)
    (letrec ((v (subr pure (char) int)
               (lambda (c) (let ((k (char->integer c))) (if (>= k 97) (- k 87) (- k 48)))))
             (go (subr spin (int) (listof char acyclic))
               (lambda (i) (if (>= i (string-length h)) nil
                               (cons (integer->char (+ (* 16 (v (string-ref h i))) (v (string-ref h (+ i 1))))) (go (+ i 2)))))))
      (list->string (go 0)))))

(define* check (subr spin () unit)
  (lambda ()
    (begin
      ;; RFC 4648's.
      (assert (string=? (base64-encode "") ""))
      (assert (string=? (base64-encode "f") "Zg=="))
      (assert (string=? (base64-encode "fo") "Zm8="))
      (assert (string=? (base64-encode "foobar") "Zm9vYmFy"))
      (assert (string=? (base64-decode "Zg==") "f"))
      (assert (string=? (base64-decode "Zm8=") "fo"))
      (assert (string=? (base64-decode "Zm9vYmFy") "foobar"))
      (assert (string=? (base64-decode "Zm9v\nYmFy") "foobar"))
      (assert (string=? (base64-decode "Zm9vYmF") "fooba"))
      (assert (string=? (base64-decode-prefix "Zm9vYmFy" 4) "foo"))
      (assert (= (char->integer (string-ref (base64-decode "/w==") 0)) 255))
      (assert (string=? (base64-decode (base64-encode (bytes "00ff8001fe7f"))) (bytes "00ff8001fe7f")))
      (assert (base64? "Zm9vYmFy")) (assert (base64? "Zg==")) (assert (base64? ""))
      (assert (not (base64? "Zg=x"))) (assert (not (base64? "Zm 9v"))) (assert (not (base64? "Zg===")))
      ;; A PNG's signature and IHDR: 320 by 200.
      (assert (is (image-dimensions (bytes "89504e470d0a1a0a0000000d494844520000014000")) 0 0))
      (assert (is (image-dimensions (bytes "89504e470d0a1a0a0000000d4948445200000140000000c80802000000")) 320 200))
      ;; GIF89a, 300 by 5.
      (assert (is (image-dimensions (bytes "4749463839612c010500f70000")) 300 5))
      ;; BMP, 16 by 8.
      (assert (is (image-dimensions (bytes "424d000000000000000036000000280000001000000008000000010018000000")) 16 8))
      ;; JPEG: SOI, an APP0 of 16 bytes, then SOF0 of 200 high by 320 wide.
      (assert (is (image-dimensions (bytes "ffd8ffe000104a46494600010100000100010000ffc00011")) 0 0))
      (assert (is (image-dimensions (bytes "ffd8ffe000104a46494600010100000100010000ffc000110800c8014003012200021101031101")) 320 200))
      ;; WebP, lossless: 1 + 31 by 1 + 15.
      (assert (is (image-dimensions (bytes "524946461a000000574542505650384c0e0000002f1fc0030000000000000000")) 32 16))
      (assert (is (image-dimensions "not an image at all, only text") 0 0))
      (assert (is (image-dimensions "") 0 0))
      (assert (is (base64-image-dimensions (base64-encode (bytes "89504e470d0a1a0a0000000d4948445200000140000000c80802000000"))) 320 200))
      (assert (is (base64-image-dimensions (base64-encode (bytes "ffd8ffe000104a46494600010100000100010000ffc000110800c8014003012200021101031101"))) 320 200))
      ;; Text and its UTF-8: lambda, the euro sign, a face.
      (assert (string=? (text->bytes (list->string (list #\a (integer->char 955) (integer->char 8364) (integer->char 128512)))) (bytes "61cebbe282acf09f9880")))
      (assert (string=? (bytes->text (bytes "61cebbe282acf09f9880")) (list->string (list #\a (integer->char 955) (integer->char 8364) (integer->char 128512)))))
      (assert (string=? (bytes->text (bytes "61ce62")) (list->string (list #\a (integer->char 65533) #\b))))
      ;; SVG: its size from width and height, or the viewBox, or a browser's.
      (assert (svg? "<svg width='10' height='20'></svg>"))
      (assert (svg? "<?xml version=\"1.0\"?>\n<!-- made by hand -->\n<svg\n  xmlns='http://www.w3.org/2000/svg'/>"))
      (assert (not (svg? "<svgx/>"))) (assert (not (svg? "hello"))) (assert (not (svg? "")))
      (assert (is (svg-dimensions "<svg width='120' height=\"80\"/>") 120 80))
      (assert (is (svg-dimensions "<svg width='12.5px' height='7.01'/>") 13 8))
      (assert (is (svg-dimensions "<svg viewBox='0 0 64 32'/>") 64 32))
      (assert (is (svg-dimensions "<svg viewBox='-10,-10,40.5,20' width='100%' height='100%'/>") 41 20))
      (assert (is (svg-dimensions "<svg width='200' viewBox='0 0 100 50'/>") 200 100))
      (assert (is (svg-dimensions "<svg height='10' viewBox='0 0 100 50'/>") 20 10))
      (assert (is (svg-dimensions "<svg xmlns='http://www.w3.org/2000/svg'><rect stroke-width='3' width='5' height='5'/></svg>") 300 150))
      (assert (is (svg-dimensions "<p width='3' height='4'/>") 0 0))
      (assert (is (any-image-dimensions "<svg width='7' height='9'/>") 7 9))
      (assert (is (any-image-dimensions (bytes "4749463839612c010500f70000")) 300 5))
      (assert (is (base64-image-dimensions (base64-encode "<svg width='70' height='90'/>")) 70 90))
      (assert (string=? (svg-literal "<svg a=\"b\"/>") "#Lsvg\"<svg a=\\\"b\\\"/>\"")))))

(check)
(write-out "images: ok\n")
