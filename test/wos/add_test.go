// Copyright (c) 2026, Peter Ohler, All rights reserved.

package wos_test

import (
	"testing"

	"github.com/ohler55/slip"
	"github.com/ohler55/slip/sliptest"
)

func TestAddPropListRest(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos)))
                   (wos-add wos 2 'two 3 'three 1 'one)
                   (list (wos-get wos 1) (wos-get wos 2) (wos-get wos 3)))`,
		Expect: "(one two three)",
	}).Test(t)
}

func TestAddPropList(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos)))
                   (wos-add wos '(2 two 3 three 1 one))
                   (list (wos-get wos 1) (wos-get wos 2) (wos-get wos 3)))`,
		Expect: "(one two three)",
	}).Test(t)
}

func TestAddAssocListRest(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos)))
                   (wos-add wos '(2 . two) '(3 . three) '(1 . one))
                   (list (wos-get wos 1) (wos-get wos 2) (wos-get wos 3)))`,
		Expect: "(one two three)",
	}).Test(t)
}

func TestAddAssocList(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos)))
                   (wos-add wos '((2 . two) (3 . three) (1 . one)))
                   (list (wos-get wos 1) (wos-get wos 2) (wos-get wos 3)))`,
		Expect: "(one two three)",
	}).Test(t)
}

func TestAddListPair(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos)))
                   (wos-add wos '(2 two) '(3 three) '(1 one))
                   (list (wos-get wos 1) (wos-get wos 2) (wos-get wos 3)))`,
		Expect: "(one two three)",
	}).Test(t)
}

func TestAddMix(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos)))
                   (wos-add wos 2 'two '(3 three (1 . one)))
                   (list (wos-get wos 1) (wos-get wos 2) (wos-get wos 3)))`,
		Expect: "(one two three)",
	}).Test(t)
}

func TestAddMethodPropList(t *testing.T) {
	(&sliptest.Function{
		Source: `(let ((wos (make-wos)))
                   (send wos :add 2 'two 3 'three 1 'one)
                   (list (wos-get wos 1) (wos-get wos 2) (wos-get wos 3)))`,
		Expect: "(one two three)",
	}).Test(t)
}

func TestAddNotWos(t *testing.T) {
	(&sliptest.Function{
		Source:    `(wos-add t 2 'two)`,
		PanicType: slip.TypeErrorSymbol,
	}).Test(t)
}

func TestAddMissingValue(t *testing.T) {
	(&sliptest.Function{
		Source:    `(wos-add (make-wos) 2)`,
		PanicType: slip.ErrorSymbol,
	}).Test(t)
}

func TestAddBadKey(t *testing.T) {
	(&sliptest.Function{
		Source:    `(wos-add (make-wos) '(1.5 . x))`,
		PanicType: slip.TypeErrorSymbol,
	}).Test(t)
	(&sliptest.Function{
		Source:    `(wos-add (make-wos) 1.5 'x)`,
		PanicType: slip.TypeErrorSymbol,
	}).Test(t)
}
