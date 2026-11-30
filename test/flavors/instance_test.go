// Copyright (c) 2022, Peter Ohler, All rights reserved.

package flavors_test

import (
	"sort"
	"strconv"
	"testing"
	"unsafe"

	"github.com/ohler55/ojg"
	"github.com/ohler55/ojg/oj"
	"github.com/ohler55/ojg/pretty"
	"github.com/ohler55/ojg/tt"
	"github.com/ohler55/slip"
	"github.com/ohler55/slip/pkg/flavors"
	"github.com/ohler55/slip/sliptest"
)

func TestInstanceMisc(t *testing.T) {
	defer undefFlavors("blueberry")
	scope := slip.NewScope()
	berry := slip.ReadEvalString(`
(defflavor blueberry ((size "medium")) ())
(setq berry (make-instance 'blueberry))
`, scope)

	tt.Equal(t, `/{"flavor":"blueberry","id":"[0-9a-f]+","vars":{"size":"medium"}}/`,
		oj.JSON(berry, &ojg.Options{Sort: true, Indent: 0}))
	tt.Equal(t, "/#<blueberry [0-9a-f]+>/", berry.String())

	(&sliptest.Object{
		Target: berry,
		String: "/#<blueberry [0-9a-f]+>/",
		Simple: map[string]any{
			"flavor": "blueberry",
			"id":     strconv.FormatUint(uint64(uintptr(unsafe.Pointer(berry.(*flavors.Instance)))), 16),
			"vars":   map[string]any{"size": "medium"},
		},
		Hierarchy: "blueberry.vanilla-flavor.instance.t",
		Equals: []*sliptest.EqTest{
			{Other: berry, Expect: true},
			{Other: slip.True, Expect: false},
		},
		Eval: berry,
	}).Test(t)

	out := berry.(*flavors.Instance).Describe([]byte{}, 0, 80, false)
	tt.Equal(t, `/#<blueberry [0-9a-f]+>, an instance of flavor blueberry,
  has instance variable values:
    size: "medium"
/`, string(out))

	out = berry.(*flavors.Instance).Describe([]byte{}, 0, 80, true)
	tt.Equal(t, "/\x1b\\[1m#<blueberry [0-9a-f]+>\x1b\\[m, an instance of flavor \x1b\\[1mblueberry\x1b\\[m,\n"+
		"  has instance variable values:\n    size: \"medium\".*/", string(out))

	b2 := slip.ReadEvalString("(make-instance blueberry)", scope).(*flavors.Instance)
	tt.Equal(t, true, b2.Equal(berry))
	tt.Equal(t, slip.ReadEvalString(`blueberry`, scope), b2.Class())

	tt.Equal(t, true, b2.IsA("blueberry"))
	tt.Equal(t, true, b2.IsA("vanilla-flavor"))
	_ = slip.ReadEvalString(`(defflavor blackberry () ())`, scope)
	defer slip.ReadEvalString("(undefflavor 'blackberry)", scope)
	tt.Equal(t, false, b2.IsA("blackberry"))

	b2.Set(slip.Symbol("size"), slip.Symbol("large"))
	tt.Equal(t, false, b2.Equal(berry))

	bi := berry.(*flavors.Instance)
	tt.Equal(t, 0, bi.Length())

	bi.Any = []any{1}
	tt.Equal(t, 1, bi.Length())

	bi.Any = map[string]any{"a": 1}
	tt.Equal(t, 1, bi.Length())

	bi.Any = "abc"
	tt.Equal(t, 3, bi.Length())

	_ = slip.ReadEvalString(`(defmethod (blueberry :length) () 5)`, scope)
	tt.Equal(t, 5, bi.Length())

	_ = slip.ReadEvalString(`(defmethod (blueberry :get-size) () size)`, scope)
	result := slip.ReadEvalString(`(send berry :get-size)`, scope)
	tt.Equal(t, slip.String("medium"), result)

	slots := bi.SlotNames()
	sort.Strings(slots)
	tt.Equal(t, "[self size]", pretty.SEN(slots))

	value, has := bi.SlotValue(slip.Symbol("size"))
	tt.Equal(t, true, has)
	tt.Equal(t, slip.String("medium"), value)

	bi.SetSlotValue(slip.Symbol("size"), slip.String("large"))
	value, _ = bi.SlotValue(slip.Symbol("size"))
	tt.Equal(t, slip.String("large"), value)

	tt.Equal(t, true, bi.HasMethod(":id"))

	form := bi.LoadForm()
	tt.Equal(t, `(let ((inst (make-instance (quote blueberry)))) (setf (slot-value inst (quote size)) "large") inst)`,
		slip.ObjectString(form))

	// _ = slip.ReadEvalString(`(setf (slot-value berry 'size) (lambda () (let ((x "large\nmedium")))))`, scope)
	// form = bi.LoadForm()
	// tt.Equal(t, `(let ((inst (make-instance (quote blueberry)))) (setf (slot-value inst (quote size)) "large") inst)`,
	// 	slip.ObjectString(form))
}

func TestInstanceBoundCall(t *testing.T) {
	defer undefFlavors("blueberry")
	scope := slip.NewScope()
	berry := slip.ReadEvalString(`
(defflavor blueberry ((size "medium")) () :gettable-instance-variables :settable-instance-variables)
(defmethod (blueberry :length) () 5)
(defmethod (blueberry :double) (x) (* 2 x))
(setq berry (make-instance 'blueberry))
`, scope).(*flavors.Instance)

	result := berry.BoundReceive(scope, ":length", nil, 0)
	tt.Equal(t, "5", slip.ObjectString(result))

	bindings := slip.NewScope()
	bindings.Let(slip.Symbol("x"), slip.Fixnum(3))
	result = berry.BoundReceive(scope, ":double", bindings, 0)
	tt.Equal(t, "6", slip.ObjectString(result))

	result = berry.BoundReceive(scope, ":size", nil, 0)
	tt.Equal(t, `"medium"`, slip.ObjectString(result))

	result = berry.BoundReceive(scope, ":set-size", bindings, 0)
	tt.Equal(t, "3", slip.ObjectString(result))

	tt.Panic(t, func() { _ = berry.BoundReceive(scope, ":set-size", slip.NewScope(), 0) })
}

func TestInstanceSimplify(t *testing.T) {
	defer undefFlavors("blueberry")
	scope := slip.NewScope()
	berry := slip.ReadEvalString(`
(defflavor blueberry (me) () :settable-instance-variables)
(setq berry (make-instance 'blueberry))
(send berry :set-me berry)
berry
`, scope)

	(&sliptest.Object{
		Target: berry,
		String: "/#<blueberry [0-9a-f]+>/",
		Simple: map[string]any{
			"flavor": "blueberry",
			"id":     strconv.FormatUint(uint64(uintptr(unsafe.Pointer(berry.(*flavors.Instance)))), 16),
			"vars":   map[string]any{"me": berry.String()},
		},
		Hierarchy: "blueberry.vanilla-flavor.instance.t",
		Eval:      berry,
	}).Test(t)
}

func TestInstanceInit(t *testing.T) {
	defer undefFlavors("blueberry", "cranberry")
	scope := slip.NewScope()
	blueberry := slip.ReadEvalString(`
(defflavor blueberry ((size "medium")) ()
           :gettable-instance-variables
           :inittable-instance-variables
           (:init-keywords :x))
blueberry
`, scope).(*flavors.Flavor)

	inst := blueberry.MakeInstance()
	inst.Init(scope, slip.List{
		slip.Symbol(":size"), slip.Fixnum(3),
		slip.Symbol(":x"), slip.Fixnum(7),
	}, 0)
	tt.Equal(t, slip.Fixnum(3), inst.(*flavors.Instance).Get(slip.Symbol("size")))

	tt.Panic(t, func() { inst.Init(scope, slip.List{slip.True, slip.Fixnum(3)}, 0) })
	tt.Panic(t, func() { inst.Init(scope, slip.List{slip.Symbol(":self"), slip.Fixnum(3)}, 0) })
	tt.Panic(t, func() { inst.Init(scope, slip.List{slip.Symbol(":nothing"), slip.Fixnum(3)}, 0) })

	cranberry := slip.ReadEvalString(`
(defflavor cranberry ((size "medium")) ()
           :gettable-instance-variables
           :inittable-instance-variables
           (:init-keywords :x)
           (:required-init-keywords :x)
           (:default-init-plist (:allow-other-keys t)))
cranberry
`, scope).(*flavors.Flavor)
	inst = cranberry.MakeInstance()
	inst.Init(nil, slip.List{
		slip.Symbol(":nothing"), slip.Fixnum(3),
		slip.Symbol(":x"), slip.Fixnum(3),
	}, 0)
	tt.Panic(t, func() { inst.Init(slip.NewScope(), slip.List{}, 0) })
}

func TestInstanceMixinInit(t *testing.T) {
	defer undefFlavors("blueberry", "berry", "has-color", "sizeable")
	scope := slip.NewScope()
	scope.Let(slip.Symbol("quux"), slip.List{})
	_ = slip.ReadEvalString(`
(defflavor sizeable (size) () :inittable-instance-variables)
(defflavor has-color () ())
(defflavor berry () (sizeable))
(defflavor blueberry () (berry has-color))

(defmethod (berry :after :init) (args) (addf quux 'berry))
(defmethod (has-color :after :init) (args) (addf quux 'has-color))
(defmethod (sizeable :after :init) (args) (addf quux 'sizeable))
(defmethod (blueberry :after :init) (args) (addf quux 'blueberry))
`, scope)

	(&sliptest.Function{
		Scope:  scope,
		Source: `(progn (make-instance 'blueberry :size 3) quux)`,
		Expect: "(has-color sizeable berry blueberry)",
	}).Test(t)
}

func TestInstanceMixinOrder(t *testing.T) {
	defer undefFlavors("blueberry", "berry", "has-color", "sizeable")
	scope := slip.NewScope()
	scope.Let(slip.Symbol("quux"), slip.List{})
	_ = slip.ReadEvalString(`
(defflavor sizeable (size) () :inittable-instance-variables)
(defflavor has-color () ())
(defflavor berry () (sizeable))
(defflavor blueberry () (berry has-color))

(defmethod (berry :after :quux) () (addf quux 'berry))
(defmethod (has-color :after :quux) () (addf quux 'has-color))
(defmethod (sizeable :after :quux) () (addf quux 'sizeable))
(defmethod (blueberry :after :quux) () (addf quux 'blueberry))
`, scope)

	(&sliptest.Function{
		Scope:  scope,
		Source: `(progn (send (make-instance 'blueberry :size 3) :quux) quux)`,
		Expect: "(has-color sizeable berry blueberry)",
	}).Test(t)
}
