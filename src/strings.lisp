;;;; -*- Mode: lisp; indent-tabs-mode: nil -*-
;;;
;;; strings.lisp --- Conversions between strings and UB8 vectors.
;;;
;;; Copyright (C) 2007, Luis Oliveira  <loliveira@common-lisp.net>
;;;
;;; Permission is hereby granted, free of charge, to any person
;;; obtaining a copy of this software and associated documentation
;;; files (the "Software"), to deal in the Software without
;;; restriction, including without limitation the rights to use, copy,
;;; modify, merge, publish, distribute, sublicense, and/or sell copies
;;; of the Software, and to permit persons to whom the Software is
;;; furnished to do so, subject to the following conditions:
;;;
;;; The above copyright notice and this permission notice shall be
;;; included in all copies or substantial portions of the Software.
;;;
;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;;; NONINFRINGEMENT.  IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT
;;; HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY,
;;; WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;; DEALINGS IN THE SOFTWARE.

(in-package #:babel)

;;; The usefulness of this string/octets interface of Babel's is very
;;; limited on Lisps with 8-bit characters which will in effect only
;;; support the latin-1 subset of Unicode.  That is, all encodings are
;;; supported but we can only store the first 256 code points in Lisp
;;; strings.  Support for using other 8-bit encodings for strings on
;;; these Lisps could be added with an extra encoding/decoding step.
;;; Supporting other encodings with larger code units would be silly
;;; (it would break expectations about common string operations) and
;;; better done with something like Closure's runes.

;;; Can we handle unicode fully?
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; The EVAL is just here to avoid warnings...
  (case (eval char-code-limit)
    (#x100 (pushnew '8-bit-chars *features*))
    (#x10000 (pushnew 'ucs-2-chars *features*))
    (#x110000 #| yay |#)
    ;; This is here mostly because if the CHAR-CODE-LIMIT is bigger
    ;; than #x11000, strange things might happen but we probably
    ;; shouldn't descriminate against other, smaller, values.
    (t (error "Strange CHAR-CODE-LIMIT (#x~X), bailing out."
              char-code-limit))))

;;; Adapted from Ironclad.  TODO: check if it's worthwhile adding
;;; implementation-specific accessors such as SAP-REF-* for SBCL.
(defmacro ub-get (vector index &optional (bytes 1) (endianness :ne))
  (let ((big-endian (member endianness
                            '(:be #+big-endian :ne #+little-endian :re))))
    (once-only (vector index)
      `(logand
        ,(1- (ash 1 (* 8 bytes)))
        (logior
         ,@(loop for i from 0 below bytes
                 for offset = (if big-endian i (- bytes i 1))
                 for shift = (if big-endian
                                 (* (- bytes i 1) 8)
                                 (* offset 8))
                 collect `(ash (aref ,vector (+ ,index ,offset)) ,shift)))))))

(defmacro ub-set (value vector index &optional (bytes 1) (endianness :ne))
  (let ((big-endian (member endianness
                            '(:be #+big-endian :ne #+little-endian :re))))
    `(progn
       ,@(loop for i from 1 to bytes
               for offset = (if big-endian (- bytes i) (1- i)) collect
               `(setf (aref ,vector (+ ,index ,offset))
                      (ldb (byte 8 ,(* 8 (1- i))) ,value)))
       (values))))

(defmacro string-get (string index)
  `(char-code (schar ,string ,index)))

(defmacro string-set (code string index)
  `(setf (schar ,string ,index) (code-char ,code)))

;;; SIMPLE-BASE-STRING would also be a subtype of SIMPLE-STRING so we
;;; don't use that because on SBCL BASE-CHARs can only hold ASCII.
;;; Also, with (> SPEED SAFETY) (setf (schar base-str n) big-char)
;;; will quietly work, sort of.
;;;
;;; XXX: test this on various lisps.

(defconstant unicode-char-code-limit
  char-code-limit
  "An alias for CL:CHAR-CODE-LIMIT which might be lower than
#x110000 on some Lisps.")

(deftype unicode-char ()
  "This character type can hold any characters whose CHAR-CODEs
are less than UNICODE-CHAR-CODE-LIMIT."
  #+lispworks 'lw:simple-char
  #-lispworks 'character)

(deftype simple-unicode-string ()
  "Alias for (SIMPLE-ARRAY UNICODE-CHAR (*))."
  '(simple-array unicode-char (*)))

(deftype unicode-string ()
  "Alias for (VECTOR UNICODE-CHAR *)."
  '(vector unicode-char *))

(defparameter *string-vector-mappings*
  (instantiate-concrete-mappings
   ;; :optimize ((speed 3) (safety 0) (debug 0) (compilation-speed 0))
   :octet-seq-setter ub-set
   :octet-seq-getter ub-get
   :octet-seq-type (simple-array (unsigned-byte 8) (*))
   :code-point-seq-setter string-set
   :code-point-seq-getter string-get
   :code-point-seq-type simple-unicode-string))

#+sbcl
(defparameter *simple-base-string-vector-mappings*
  (instantiate-concrete-mappings
   ;; :optimize ((speed 3) (safety 0) (debug 0) (compilation-speed 0))
   :instantiate-decoders nil
   :octet-seq-setter ub-set
   :octet-seq-getter ub-get
   :octet-seq-type (simple-array (unsigned-byte 8) (*))
   :code-point-seq-setter string-set
   :code-point-seq-getter string-get
   :code-point-seq-type simple-base-string))

;;;; ---- UTF-16 host support (surrogate-pair aware; dotcl/ABCL) ----
;;; On UTF-16 lisps (CHAR-CODE-LIMIT = #x10000) a CL string is a sequence of
;;; UTF-16 code units; an astral character (> #xFFFF) is a surrogate PAIR (2
;;; chars).  babel's codecs operate in full code-point space, so we bridge at
;;; the string<->code-point boundary: ENCODE by combining surrogate pairs into a
;;; code-point vector, DECODE by splitting astral code points back into a pair.
;;; On UTF-32 hosts +UTF16-HOST-P+ is NIL and all of this is dead code.

(defconstant +utf16-host-p+ (= char-code-limit #x10000)
  "True on lisps whose CHAR-CODE-LIMIT is exactly #x10000, i.e. strings hold
UTF-16 code units and astral characters are surrogate pairs (ABCL, etc.).
An = test, not <=: a non-Unicode build (e.g. CHAR-CODE-LIMIT 256) has no
surrogates and is correctly excluded.")

(declaim (inline hi-surrogate-p lo-surrogate-p combine-surrogates))
(defun hi-surrogate-p (code) (<= #xd800 code #xdbff))
(defun lo-surrogate-p (code) (<= #xdc00 code #xdfff))
(defun combine-surrogates (hi lo)
  (+ #x10000 (ash (- hi #xd800) 10) (- lo #xdc00)))

(deftype code-point-vector () '(simple-array (unsigned-byte 32) (*)))
(defmacro cp-vec-get (vec index) `(aref ,vec ,index))
(defmacro cp-vec-set (code vec index) `(setf (aref ,vec ,index) ,code))

(defparameter *codepoint-vector-mappings*
  (instantiate-concrete-mappings
   :octet-seq-setter ub-set
   :octet-seq-getter ub-get
   :octet-seq-type (simple-array (unsigned-byte 8) (*))
   :code-point-seq-setter cp-vec-set
   :code-point-seq-getter cp-vec-get
   :code-point-seq-type code-point-vector))

(defun string-has-surrogates-p (string start end)
  "True if STRING[start,end) contains any high-surrogate code unit."
  (declare (type simple-unicode-string string) (fixnum start end))
  (loop for i fixnum from start below end
        thereis (hi-surrogate-p (char-code (schar string i)))))

(defun %string-to-codepoints (string start end)
  "Transcode a UTF-16 host STRING into a fresh code-point vector, combining
surrogate pairs.  Lone surrogates are passed through as-is (the encoder's
encodability check then applies babel's normal error/substitution policy)."
  (declare (type simple-unicode-string string) (fixnum start end))
  (let* ((n (- end start))
         (out (make-array n :element-type '(unsigned-byte 32)))
         (i start) (j 0))
    (declare (fixnum n i j))
    (loop while (< i end) do
      (let ((c (char-code (schar string i))))
        (declare (fixnum c))
        (if (and (hi-surrogate-p c)
                 (< (1+ i) end)
                 (lo-surrogate-p (char-code (schar string (1+ i)))))
            (progn
              (setf (aref out j)
                    (combine-surrogates c (char-code (schar string (1+ i)))))
              (incf i 2))
            (progn (setf (aref out j) c) (incf i)))
        (incf j)))
    (if (= j n) out (subseq out 0 j))))

(defun %codepoints-to-string (cps n)
  "Build a fresh UTF-16 host string from the first N code points of CPS,
splitting astral (> #xFFFF) code points into surrogate pairs."
  (declare (type code-point-vector cps) (fixnum n))
  (let ((nchars 0))
    (declare (fixnum nchars))
    (dotimes (k n) (incf nchars (if (> (aref cps k) #xffff) 2 1)))
    (let ((s (make-string nchars :element-type 'unicode-char))
          (j 0))
      (declare (fixnum j))
      (dotimes (k n)
        (let ((cp (aref cps k)))
          (declare (type (unsigned-byte 32) cp))
          (if (> cp #xffff)
              (let ((v (- cp #x10000)))
                (setf (schar s j) (code-char (logior #xd800 (ash v -10))))
                (setf (schar s (1+ j)) (code-char (logior #xdc00 (logand v #x3ff))))
                (incf j 2))
              (progn (setf (schar s j) (code-char cp)) (incf j)))))
      s)))

(defun %utf16-string-to-octets (string start end encoding use-bom)
  (let* ((cps (%string-to-codepoints string start end))
         (n (length cps))
         (mapping (lookup-mapping *codepoint-vector-mappings* encoding))
         (bom (bom-vector encoding use-bom))
         (bom-length (length bom))
         (result (make-array (+ (the array-index
                                  (funcall (octet-counter mapping) cps 0 n -1))
                                bom-length)
                             :element-type '(unsigned-byte 8))))
    (replace result bom)
    (funcall (encoder mapping) cps 0 n result bom-length)
    result))

(defun %utf16-octets-to-string (vector start end encoding)
  (let ((mapping (lookup-mapping *codepoint-vector-mappings* encoding)))
    (multiple-value-bind (size new-end)
        (funcall (code-point-counter mapping) vector start end -1)
      (let ((cps (make-array size :element-type '(unsigned-byte 32))))
        (funcall (decoder mapping) vector start new-end cps 0)
        (%codepoints-to-string cps size)))))

;;; Do we want a more a specific error condition here?
(defun check-vector-bounds (vector start end)
  (unless (<= 0 start end (length vector))
    (error "Invalid start (~A) and end (~A) values for vector of length ~A."
           start end (length vector))))

(defmacro with-simple-vector (((v vector) (s start) (e end)) &body body)
  "If VECTOR is a displaced or adjustable array, binds V to the
underlying simple vector, adds an adequate offset to START and
END and binds those offset values to S and E.  Otherwise, if
VECTOR is already a simple array, it's simply bound to V with no
further changes.

START and END are unchecked and assumed to be within bounds.

Note that in some Lisps, a slow copying implementation is
necessary to obtain a simple vector thus V will be bound to a
copy of VECTOR coerced to a simple-vector.  Therefore, you
shouldn't attempt to modify V."
  #+sbcl
  `(sb-kernel:with-array-data ((,v ,vector) (,s ,start) (,e ,end))
     ,@body)
  #+(or cmu scl)
  `(lisp::with-array-data ((,v ,vector) (,s ,start) (,e ,end))
     ,@body)
  #+openmcl
  (with-unique-names (offset)
    `(multiple-value-bind (,v ,offset)
         (ccl::array-data-and-offset ,vector)
       (let ((,s (+ ,start ,offset))
             (,e (+ ,end ,offset)))
         ,@body)))
  #+allegro
  (with-unique-names (offset)
    `(excl::with-underlying-simple-vector (,vector ,v ,offset)
       (let ((,e (+ ,end ,offset))
             (,s (+ ,start ,offset)))
         ,@body)))
  ;; slow, copying implementation
  #-(or sbcl cmu scl openmcl allegro)
  (once-only (vector)
    `(funcall (if (adjustable-array-p ,vector)
                  #'call-with-array-data/copy
                  #'call-with-array-data/fast)
              ,vector ,start ,end
              (lambda (,v ,s ,e) ,@body))))

#-(or sbcl cmu scl openmcl allegro)
(progn
  ;; Stolen from f2cl.
  (defun array-data-and-offset (array)
    (loop with offset = 0 do
          (multiple-value-bind (displaced-to index-offset)
              (array-displacement array)
            (when (null displaced-to)
              (return-from array-data-and-offset
                (values array offset)))
            (incf offset index-offset)
            (setf array displaced-to))))

  (defun call-with-array-data/fast (vector start end fn)
    (multiple-value-bind (data offset)
        (array-data-and-offset vector)
      (funcall fn data (+ offset start) (+ offset end))))

  (defun call-with-array-data/copy (vector start end fn)
    (funcall fn (replace (make-array (- end start) :element-type
                                     (array-element-type vector))
                         vector :start2 start :end2 end)
             0 (- end start))))

(defmacro with-checked-simple-vector (((v vector) (s start) (e end)) &body body)
  "Like WITH-SIMPLE-VECTOR but bound-checks START and END."
  (once-only (vector start)
    `(let ((,e (or ,end (length ,vector))))
       (check-vector-bounds ,vector ,start ,e)
       (with-simple-vector ((,v ,vector) (,s ,start) (,e ,e))
         ,@body))))

;;; Future features these functions should have:
;;;
;;;   * null-terminate
;;;   * specify target vector/string + offset
;;;   * documentation :)

(declaim (inline octets-to-string string-to-octets string-size-in-octets
                 vector-size-in-chars concatenate-strings-to-octets
                 bom-vector))

(defun octets-to-string (vector &key (start 0) end
                         (errorp (not *suppress-character-coding-errors*))
                         (encoding *default-character-encoding*))
  (check-type vector (vector (unsigned-byte 8)))
  (with-checked-simple-vector ((vector vector) (start start) (end end))
    (declare (type (simple-array (unsigned-byte 8) (*)) vector))
    (let ((*suppress-character-coding-errors* (not errorp)))
      (if +utf16-host-p+
          ;; UTF-16 host: decode through a code-point vector so astral code
          ;; points become surrogate pairs instead of erroring in CODE-CHAR.
          (%utf16-octets-to-string vector start end encoding)
          (let ((mapping (lookup-mapping *string-vector-mappings* encoding)))
            (multiple-value-bind (size new-end)
                (funcall (code-point-counter mapping) vector start end -1)
              ;; TODO we could optimize ASCII here: the result should
              ;; be a simple-base-string filled using code-char...
              (let ((string (make-string size :element-type 'unicode-char)))
                (funcall (decoder mapping) vector start new-end string 0)
                string)))))))

(defun bom-vector (encoding use-bom)
  (check-type use-bom (member :default t nil))
  (the simple-vector
    (if (null use-bom)
        #()
        (let ((enc (typecase encoding
                     (external-format (external-format-encoding encoding))
                     (t (get-character-encoding encoding)))))
          (if (or (eq use-bom t)
                  (and (eq use-bom :default) (enc-use-bom enc)))
              ;; VALUES avoids a "type assertion too complex to check" note.
              (values (enc-bom-encoding enc))
              #())))))

(defun string-to-octets (string &key (encoding *default-character-encoding*)
                         (start 0) end (use-bom :default)
                         (errorp (not *suppress-character-coding-errors*)))
  (declare (optimize (speed 3) (safety 2)))
  (let ((*suppress-character-coding-errors* (not errorp)))
    (etypecase string
      ;; On some lisps (e.g. clisp and ccl) all strings are BASE-STRING and all
      ;; characters are BASE-CHAR. So, only enable this optimization for
      ;; selected targets.
      #+sbcl
      (simple-base-string
       (unless end
         (setf end (length string)))
       (check-vector-bounds string start end)
       (let* ((mapping (lookup-mapping *simple-base-string-vector-mappings*
                                       encoding))
              (bom (bom-vector encoding use-bom))
              (bom-length (length bom))
              ;; OPTIMIZE: we could use the (length string) information here
              ;; because it's a simple-base-string where each character <= 127
              (result (make-array
                       (+ (the array-index
                            (funcall (the function (octet-counter mapping))
                                     string start end -1))
                          bom-length)
                       :element-type '(unsigned-byte 8))))
         (replace result bom)
         (funcall (the function (encoder mapping))
                  string start end result bom-length)
         result))
      (string
       ;; FIXME: we shouldn't really need that coercion to UNICODE-STRING
       ;; but we kind of because it's declared all over.  To avoid that,
       ;; we'd need different types for input and output strings.  Or maybe
       ;; this is not a problem; figure that out.
       (with-checked-simple-vector ((string (coerce string 'unicode-string))
                                    (start start) (end end))
         (declare (type simple-unicode-string string))
         (when (and +utf16-host-p+ (string-has-surrogates-p string start end))
           ;; UTF-16 host with astral chars: combine surrogate pairs into code
           ;; points before encoding (BMP-only strings take the fast path below).
           (return-from string-to-octets
             (%utf16-string-to-octets string start end encoding use-bom)))
         (let* ((mapping (lookup-mapping *string-vector-mappings* encoding))
                (bom (bom-vector encoding use-bom))
                (bom-length (length bom))
                (result (make-array
                         (+ (the array-index
                              (funcall (the function (octet-counter mapping))
                                       string start end -1))
                            bom-length)
                         :element-type '(unsigned-byte 8))))
           (replace result bom)
           (funcall (the function (encoder mapping))
                    string start end result bom-length)
           result))))))

(defun concatenate-strings-to-octets (encoding &rest strings)
  "Optimized equivalent of
\(string-to-octets \(apply #'concatenate 'string strings)
                  :encoding encoding)"
  (declare (dynamic-extent strings))
  (let* ((mapping (lookup-mapping *string-vector-mappings* encoding))
         (octet-counter (octet-counter mapping))
         (vector (make-array
                  (the array-index
                    (reduce #'+ strings
                            :key (lambda (string)
                                   (funcall octet-counter
                                            string 0 (length string) -1))))
                  :element-type '(unsigned-byte 8)))
         (current-index 0))
    (declare (type array-index current-index))
    (dolist (string strings)
      (check-type string string)
      (with-checked-simple-vector ((string (coerce string 'unicode-string))
                                   (start 0) (end (length string)))
        (declare (type simple-unicode-string string))
        (incf current-index
              (funcall (encoder mapping)
                       string start end vector current-index))))
    vector))

(defun string-size-in-octets (string &key (start 0) end (max -1 maxp)
                              (errorp (not *suppress-character-coding-errors*))
                              (encoding *default-character-encoding*))
  (check-type string string)
  (with-checked-simple-vector ((string (coerce string 'unicode-string))
                               (start start) (end end))
    (declare (type simple-unicode-string string))
    (let ((mapping (lookup-mapping *string-vector-mappings* encoding))
          (*suppress-character-coding-errors* (not errorp)))
      (when maxp (assert (plusp max)))
      (funcall (octet-counter mapping) string start end max))))

(defun vector-size-in-chars (vector &key (start 0) end (max -1 maxp)
                             (errorp (not *suppress-character-coding-errors*))
                             (encoding *default-character-encoding*))
  (check-type vector (vector (unsigned-byte 8)))
  (with-checked-simple-vector ((vector vector) (start start) (end end))
    (declare (type (simple-array (unsigned-byte 8) (*)) vector))
    (let ((mapping (lookup-mapping *string-vector-mappings* encoding))
          (*suppress-character-coding-errors* (not errorp)))
      (when maxp (assert (plusp max)))
      (funcall (code-point-counter mapping) vector start end max))))

(defun encodable-string-p (string &key (encoding *default-character-encoding*)
                                       (start 0)
                                       (end (length string)))
  (let ((enc (get-character-encoding encoding)))
    (loop for i from start below end
          unless (encodable-code-point-p enc (char-code (char string i)))
            return (values nil i)
          finally (return t))))

(defun encodable-character-p (character &key (encoding *default-character-encoding*))
  (encodable-code-point-p (get-character-encoding encoding)
                          (char-code character)))

(declaim (notinline octets-to-string string-to-octets string-size-in-octets
                    vector-size-in-chars concatenate-strings-to-octets))
