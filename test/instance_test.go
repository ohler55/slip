// Copyright (c) 2026, Peter Ohler, All rights reserved.

package test

import (
	"testing"

	"github.com/ohler55/ojg/tt"
	"github.com/ohler55/slip"
)

func TestInstance(t *testing.T) {
	defer undefFlavor("loaded")
	scope := slip.NewScope()
	obj := slip.ReadEvalString(`
(defflavor loaded ((size 3) (none nil)) ())
(setq load (make-instance 'loaded))
`, scope).(slip.Instance)

	form := slip.InstanceLoadForm(obj)
	tt.Equal(t, `(let ((inst (make-instance (quote loaded)))) (setf (slot-value inst (quote none)) nil)
     (setf (slot-value inst (quote size)) 3) inst)`, slip.ObjectString(form))

	_ = slip.ReadEvalString(`(setf (slot-value load 'none) '(a b c))`, scope)

	form = slip.InstanceLoadForm(obj)
	tt.Equal(t, `(let ((inst (make-instance (quote loaded)))) (setf (slot-value inst (quote none)) (quote (a b c)))
     (setf (slot-value inst (quote size)) 3) inst)`, slip.ObjectString(form))
}

func TestInstanceCondition(t *testing.T) {
	scope := slip.NewScope()
	obj := slip.ReadEvalString(`(setq quux (make-condition 'error))`, scope).(slip.Instance)

	form := slip.InstanceLoadForm(obj)

	tt.Equal(t, `(let ((inst (make-condition (quote error)))) inst)`, slip.ObjectString(form))
}

func TestInstanceLoadFormMethod(t *testing.T) {
	scope := slip.NewScope()
	obj := slip.ReadEvalString(`(make-bag "{a:1 b:'22'}")`, scope).(slip.Instance)

	form := slip.InstanceLoadForm(obj)
	tt.Equal(t, `(make-bag "{a: 1 b: '22'}")`, slip.ObjectString(form))
}
