// Copyright (c) 2026, Peter Ohler, All rights reserved.

package wos_test

import (
	"testing"

	"github.com/ohler55/slip"
	"github.com/ohler55/slip/sliptest"
)

func TestMap(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos))
                       result)
                   (setf (wos-get wos 3) 'three)
                   (setf (wos-get wos 2) 'two)
                   (setf (wos-get wos 5) 'five)
                   (mapwos (lambda (k v) (addf result (list k v))) wos)
                   result)`,
		Expect: "((2 two) (3 three) (5 five))",
	}).Test(t)
}

func TestMapNotWos(t *testing.T) {
	(&sliptest.Function{
		Source:    "(mapwos (lambda (k v) nil) t)",
		PanicType: slip.TypeErrorSymbol,
	}).Test(t)
}

func TestMapNotFunc(t *testing.T) {
	(&sliptest.Function{
		Source:    "(mapwos t (make-wos))",
		PanicType: slip.TypeErrorSymbol,
	}).Test(t)
}

func TestMapMethod(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos))
                       result)
                   (send wos :set 3 'three)
                   (send wos :set 2 'two)
                   (send wos :set 5 'five)
                   (send wos :map (lambda (k v) (addf result (list k v))))
                   result)`,
		Expect: "((2 two) (3 three) (5 five))",
	}).Test(t)
}

func TestMapMethodNotFunc(t *testing.T) {
	(&sliptest.Function{
		Source:    "(send (make-wos) :map t)",
		PanicType: slip.TypeErrorSymbol,
	}).Test(t)
}
