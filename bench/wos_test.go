package bench_test

import (
	"fmt"
	"testing"

	"github.com/ohler55/slip"
	_ "github.com/ohler55/slip/pkg"
)

// go test -bench Wos

func BenchmarkWosGet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`(setq woz (make-wos))`, scope)
	_ = slip.ReadEvalString(fmt.Sprintf(`
(let (kvs)
  (dotimes (x %d) (addf kvs x 'x))
  (wos-add woz kvs))
`, b.N), scope)
	_ = slip.ReadEvalString(`
(unless (fboundp 'wos-get-bench)
  (defun wos-get-bench (count)
    (dotimes (x count) (wos-get woz x))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(wos-get-bench %d)`, b.N), scope)
}

func BenchmarkWosAdd(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'wos-set-bench)
  (defun wos-add-bench (count)
    (let ((woz (make-wos))
          kvs)
      (dotimes (x count) (addf kvs x 'x))
      (wos-add woz kvs))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(wos-add-bench %d)`, b.N), scope)
}

func BenchmarkWosSet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'wos-set-bench)
  (defun wos-set-bench (count)
    (let ((woz (make-wos)))
;      (dotimes (x count) (wos-set woz x 'x))
      (dotimes (x count) (wos-get woz x)))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(wos-set-bench %d)`, b.N), scope)
}

func BenchmarkHashSet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'hash-set-bench)
  (defun hash-set-bench (count)
    (let ((ht (make-hash-table)))
      (dotimes (x count) (setf (gethash x ht) 'x)))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(hash-set-bench %d)`, b.N), scope)
}

func BenchmarkHashGet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`(setq ht (make-hash-table))`, scope)
	_ = slip.ReadEvalString(fmt.Sprintf("(dotimes (x %d) (setf (gethash x ht) 'x))", b.N), scope)
	_ = slip.ReadEvalString(`
(unless (fboundp 'hash-get-bench)
  (defun hash-get-bench (count)
    (dotimes (x count) (gethash x ht))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(hash-get-bench %d)`, b.N), scope)
}

func BenchmarkBagSet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'bag-set-bench)
  (defun bag-set-bench (count)
    (let ((bg (make-bag "{}")))
      (dotimes (x count) (bag-set bg 'x (string-append "['" (string x) "']"))))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(bag-set-bench %d)`, b.N), scope)
}

func BenchmarkHashStringSet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`(setq ht (make-hash-table) keys nil)`, scope)
	_ = slip.ReadEvalString(fmt.Sprintf(`(dotimes (x %d) (addf keys (string-append "x" (string x))))`, b.N), scope)
	_ = slip.ReadEvalString(`
(defun hash-string-get-bench ()
  (dolist (x keys) (setf (gethash x ht) "x"))
;  (dolist (x keys) (gethash x ht))
)
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(`(hash-string-get-bench)`, scope)
}

func BenchmarkBagStringSet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`(setq bg (make-bag "{}") keys nil)`, scope)
	_ = slip.ReadEvalString(fmt.Sprintf(`(dotimes (x %d) (addf keys (string-append "x" (string x))))`, b.N), scope)
	_ = slip.ReadEvalString(`
(defun bag-string-get-bench ()
  (dolist (x keys) (bag-set bg "x" x))
;  (dolist (x keys) (bag-get bg x))
)
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(`(bag-string-get-bench)`, scope)
}
