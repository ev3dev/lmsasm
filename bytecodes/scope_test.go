// Copyright 2026 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package bytecodes

import "testing"

func TestScope(t *testing.T) {
	for _, support := range []SupportType{SupportTypeOfficial, SupportTypeXtended, SupportTypeCompat} {
		s, err := Scope("ev3", support)
		if err != nil {
			t.Errorf("%s: %v", support, err)
		} else if s.Lookup("OBJECT_END") == nil {
			t.Errorf("%s: missing OBJECT_END", support)
		}
	}

	if _, err := Scope("ev3", "bogus"); err == nil {
		t.Error("expected error for unknown support type")
	}
	if _, err := Scope("bogus", SupportTypeOfficial); err == nil {
		t.Error("expected error for unknown name")
	}
}
