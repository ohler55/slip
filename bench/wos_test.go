package bench_test

import (
	"fmt"
	"testing"

	"github.com/ohler55/slip"
	_ "github.com/ohler55/slip/pkg"
)

// go test -bench Collection -benchmem

func BenchmarkCollectionWosGet(b *testing.B) {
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

func BenchmarkCollectionWosAdd(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'wos-add-bench)
  (defun wos-add-bench (count)
    (let ((woz (make-wos))
          kvs)
      (dotimes (x count) (addf kvs x 'x))
      (wos-add woz kvs))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(wos-add-bench %d)`, b.N), scope)
}

func BenchmarkCollectionWosSetInOrder(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'wos-set-order-bench)
  (defun wos-set-order-bench (count)
    (let ((woz (make-wos)))
      (dotimes (x count) (wos-set woz x 'x)))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(wos-set-order-bench %d)`, b.N), scope)
}

func BenchmarkCollectionWosSetReverseOrder(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'wos-set-reverse-bench)
  (defun wos-set-reverse-bench (count)
    (let ((woz (make-wos)))
      (dotimes (x count) (wos-set woz (- count x) 'x)))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(wos-set-reverse-bench %d)`, b.N), scope)
}

func BenchmarkCollectionWosSetMixed(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`
(unless (fboundp 'wos-set-mixed-bench)
  (defun wos-set-mixed-bench (count)
    (let ((woz (make-wos)))
      (dotimes (x count) (wos-set woz (* 2 x) 'x))
      (dotimes (x count) (wos-set woz (1+ (* 2 x)) 'x)))))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(fmt.Sprintf(`(wos-set-mixed-bench %d)`, b.N/2), scope)
}

// hash-table ------------------

func BenchmarkCollectionHashGetFixnum(b *testing.B) {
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

func BenchmarkCollectionHashSetFixnum(b *testing.B) {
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

// bag ------------------

func BenchmarkCollectionBagSetFixnum(b *testing.B) {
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

// hash-table and bag with string keys -----------

func BenchmarkCollectionHashStringSet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`(setq ht (make-hash-table) keys nil)`, scope)
	_ = slip.ReadEvalString(fmt.Sprintf(`(dotimes (x %d) (addf keys (string-append "x" (string x))))`, b.N), scope)
	_ = slip.ReadEvalString(`
(unless (fboundp 'hash-string-set-bench)
  (defun hash-string-set-bench ()
    (dolist (x keys) (setf (gethash x ht) "x"))
    (dolist (x keys) (gethash x ht))
  ))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(`(hash-string-set-bench)`, scope)
}

func BenchmarkCollectionBagStringSet(b *testing.B) {
	scope := slip.NewScope()
	_ = slip.ReadEvalString(`(setq bg (make-bag "{}") keys nil)`, scope)
	_ = slip.ReadEvalString(fmt.Sprintf(`(dotimes (x %d) (addf keys (string-append "x" (string x))))`, b.N), scope)
	_ = slip.ReadEvalString(`
(unless (fboundp 'bag-string-set-bench)
  (defun bag-string-set-bench ()
    (dolist (x keys) (bag-set bg "x" x))
    (dolist (x keys) (bag-set bg x))
  ))
`, scope)

	b.ResetTimer()
	_ = slip.ReadEvalString(`(bag-string-set-bench)`, scope)
}
