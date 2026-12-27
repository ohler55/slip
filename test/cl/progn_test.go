// Copyright (c) 2023, Peter Ohler, All rights reserved.

package cl_test

import (
	"testing"

	"github.com/ohler55/slip"
	"github.com/ohler55/slip/sliptest"
)

func TestPrognEmpty(t *testing.T) {
	(&sliptest.Function{
		Source: `(progn)`,
		Expect: "nil",
	}).Test(t)
}

func TestPrognBasic(t *testing.T) {
	(&sliptest.Function{
		Source: `(progn 1 2 (+ 1 2))`,
		Expect: "3",
	}).Test(t)
}

func TestPrognReturn(t *testing.T) {
	(&sliptest.Function{
		Source: `(block quux
                   (progn
                     (return-from quux 1)
                     2))`,
		Expect: "1",
	}).Test(t)
}

func TestPrognPreProv(t *testing.T) {
	orig := slip.Provenance
	slip.Provenance = true
	defer func() { slip.Provenance = orig }()
	(&sliptest.Function{
		Source: `(progn 1 2 (+ 1 2))`,
		Expect: "3",
	}).Test(t)
}
