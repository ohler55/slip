// Copyright (c) 2026, Peter Ohler, All rights reserved.

package wos

import (
	"sort"

	"github.com/ohler55/slip"
	"github.com/ohler55/slip/pkg/flavors"
	"github.com/ohler55/slip/pkg/generic"
)

var flavor *flavors.Flavor

type entry struct {
	key   uint64
	value slip.Object
}

type ordered []entry

// Length returns the length of the set.
func (or ordered) Length() int {
	return len(or)
}

func (or ordered) sort() {
	sort.Slice(or, func(i, j int) bool { return or[i].key < or[j].key })
}

func (or ordered) getEntry(key uint64) (*entry, int) {
	if len(or) == 0 {
		return nil, -1
	}
	lo := 0
	lok := or[lo].key
	if lok == key {
		return &or[lo], lo
	}
	if key < lok {
		return nil, -1
	}
	hi := len(or) - 1
	hik := or[hi].key
	if hik == key {
		return &or[hi], hi
	}
	if hik < key {
		return nil, -1
	}
	for lo < hi {
		i := lo + int((float64(hi-lo)*float64(key-lok))/float64(hik-lok))
		if i == lo {
			i++
			if hi == i {
				break
			}
		}
		k := or[i].key
		if key < k {
			hi = i
			hik = k
			continue
		}
		if k < key {
			lo = i
			lok = k
			continue
		}
		return &or[i], i
	}
	return nil, -1
}

func (or ordered) set(key uint64, value slip.Object) ordered {
	if len(or) == 0 {
		or = make(ordered, 1, 256) // give it some extra since it's rare to have small sets
		or[0].key = key
		or[0].value = value
		return or
	}
	lo := 0
	lok := or[lo].key
	if lok == key {
		or[lo].value = value
		return or
	}
	if key < lok {
		or = append(or, entry{})
		copy(or[1:], or)
		or[0].key = key
		or[0].value = value
		return or
	}
	hi := len(or) - 1
	hik := or[hi].key
	if hik == key {
		or[hi].value = value
		return or
	}
	if hik < key {
		return append(or, entry{key: key, value: value})
	}
	for lo < hi {
		i := lo + int((float64(hi-lo)*float64(key-lok))/float64(hik-lok))
		if i == lo {
			i++
			if hi == i {
				or = append(or, entry{})
				copy(or[i+1:], or[i:])
				or[i].key = key
				or[i].value = value
				break
			}
		}
		k := or[i].key
		if key < k {
			hi = i
			hik = k
			continue
		}
		if k < key {
			lo = i
			lok = k
			continue
		}
		or[i].value = value
		break
	}
	return or
}

func defWos() *flavors.Flavor {
	Pkg.Initialize(nil)
	flavor = flavors.DefFlavor("wos-flavor", map[string]slip.Object{}, nil,
		slip.List{
			slip.List{
				slip.Symbol(":documentation"),
				slip.String(`A wos is an well ordered set. It uses fixnum keys and is optimized
for getting values and for bulk add operations. The wos-set function or :set method are
expensive and have increased overhead as the set grows larger. Bulk adds are much faster as is
calling set with the keys in increasing order. Those approaches to populating a wos perform
better than a hash-table as do calls to wos-get.`),
			},
		},
		&Pkg,
	)
	generic.DefClassMethod(flavor, ":init", "", initCaller{})
	generic.DefClassMethod(flavor, ":get", "", getCaller{})
	generic.DefClassMethod(flavor, ":set", "", setCaller{})
	generic.DefClassMethod(flavor, ":has", "", hasCaller{})
	generic.DefClassMethod(flavor, ":clear", "", clearCaller{})
	generic.DefClassMethod(flavor, ":remove", "", removeCaller{})
	generic.DefClassMethod(flavor, ":map", "", mapCaller{})
	generic.DefClassMethod(flavor, ":add", "", addCaller{})

	return flavor
}

// Flavor returns the wos-flavor.
func Flavor() *flavors.Flavor {
	return flavor
}

type initCaller struct{}

func (caller initCaller) Call(s *slip.Scope, args slip.List, depth int) slip.Object {
	self := s.Get("self").(*flavors.Instance)
	self.Any = ordered{}

	return nil
}

func (caller initCaller) FuncDocs() *slip.FuncDoc {
	return &slip.FuncDoc{
		Name: ":init",
		Text: "Initialized the instance when _make-instance_ is called.",
	}
}
