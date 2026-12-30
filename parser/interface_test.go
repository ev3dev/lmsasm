// Copyright 2026 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package parser

import (
	"strings"
	"testing"
)

func TestParseExpr(t *testing.T) {
	expr, err := ParseExpr("(1 + 2)")
	if err != nil {
		t.Fatal(err)
	}
	if expr == nil {
		t.Error("expected an expression")
	}
}

// Parsing is aborted when there are too many errors.
func TestParseExprTooManyErrors(t *testing.T) {
	// each line has an error because of the missing F suffix
	expr, err := ParseExpr("(" + strings.Repeat("1.0 +\n", 20) + "}")
	if err == nil {
		t.Error("expected an error")
	}
	if expr != nil {
		t.Errorf("got %v, want nil", expr)
	}
}
