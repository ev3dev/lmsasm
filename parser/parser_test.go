// Copyright 2016 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package parser

import (
	"testing"

	"github.com/ev3dev/lmsasm/ast"
	"github.com/ev3dev/lmsasm/token"
)

// parseDecl parses src, which must contain exactly one declaration.
func parseDecl(t *testing.T, src string) ast.Decl {
	t.Helper()
	// change `0` to `Trace` for debugging
	f, err := ParseFile(token.NewFileSet(), "", src, nil, 0)
	if err != nil {
		t.Fatal(err)
	}
	if len(f.Decls) != 1 {
		t.Fatalf("got %d declarations, want 1", len(f.Decls))
	}
	return f.Decls[0]
}

// as converts node to type T or fails the test if it is a different type.
func as[T ast.Node](t *testing.T, node ast.Node) T {
	t.Helper()
	n, ok := node.(T)
	if !ok {
		t.Fatalf("got %T, want %T", node, n)
	}
	return n
}

func checkEqual[T comparable](t *testing.T, what string, got, want T) {
	t.Helper()
	if got != want {
		t.Errorf("%s = %v, want %v", what, got, want)
	}
}

func checkLiteral(t *testing.T, expr ast.Expr, kind token.Token, value string) {
	t.Helper()
	lit := as[*ast.BasicLit](t, expr)
	checkEqual(t, "literal kind", lit.Kind, kind)
	checkEqual(t, "literal value", lit.Value, value)
}

func TestDefine(t *testing.T) {
	d := as[*ast.GenDecl](t, parseDecl(t, "define x 1"))
	checkEqual(t, "token", d.Tok, token.DEFINE)
	s := as[*ast.DefineSpec](t, d.Spec)
	checkEqual(t, "name", s.Name.Name, "x")
	checkLiteral(t, s.Value, token.INT, "1")
}

func TestDefineWithParen(t *testing.T) {
	d := as[*ast.GenDecl](t, parseDecl(t, "define x (y + 1)"))
	checkEqual(t, "token", d.Tok, token.DEFINE)
	s := as[*ast.DefineSpec](t, d.Spec)
	checkEqual(t, "name", s.Name.Name, "x")
	b := as[*ast.BinaryExpr](t, as[*ast.ParenExpr](t, s.Value).X)
	checkEqual(t, "left operand", as[*ast.Ident](t, b.X).Name, "y")
	checkEqual(t, "operator", b.Op, token.ADD)
	checkLiteral(t, b.Y, token.INT, "1")
}

func TestVariable(t *testing.T) {
	d := as[*ast.GenDecl](t, parseDecl(t, "DATA8 x"))
	checkEqual(t, "token", d.Tok, token.DATATYPE)
	s := as[*ast.ValueSpec](t, d.Spec)
	checkEqual(t, "type", s.Type, token.DATA8)
	checkEqual(t, "name", s.Name.Name, "x")
	checkEqual(t, "length", s.Length, nil)
}

func TestVariableWithLength(t *testing.T) {
	d := as[*ast.GenDecl](t, parseDecl(t, "DATAS x 10"))
	checkEqual(t, "token", d.Tok, token.DATATYPE)
	s := as[*ast.ValueSpec](t, d.Spec)
	checkEqual(t, "type", s.Type, token.DATAS)
	checkEqual(t, "name", s.Name.Name, "x")
	checkLiteral(t, s.Length, token.INT, "10")
}

func TestParam(t *testing.T) {
	d := as[*ast.GenDecl](t, parseDecl(t, "IN_8 x"))
	checkEqual(t, "token", d.Tok, token.PARAMTYPE)
	s := as[*ast.ParamSpec](t, d.Spec)
	checkEqual(t, "type", s.Type, token.IN_8)
	checkEqual(t, "name", s.Name.Name, "x")
	checkEqual(t, "length", s.Length, nil)
}

func TestParamWithLength(t *testing.T) {
	d := as[*ast.GenDecl](t, parseDecl(t, "IN_S x 10"))
	checkEqual(t, "token", d.Tok, token.PARAMTYPE)
	s := as[*ast.ParamSpec](t, d.Spec)
	checkEqual(t, "type", s.Type, token.IN_S)
	checkEqual(t, "name", s.Name.Name, "x")
	checkLiteral(t, s.Length, token.INT, "10")
}

func TestEmptyObject(t *testing.T) {
	for _, tok := range []token.Token{token.VMTHREAD, token.SUBCALL, token.BLOCK} {
		t.Run(tok.String(), func(t *testing.T) {
			d := as[*ast.ObjDecl](t, parseDecl(t, tok.String()+" myobj { }"))
			checkEqual(t, "token", d.Tok, tok)
			checkEqual(t, "name", d.Name.Name, "myobj")
			checkEqual(t, "number of statements", len(d.Body), 0)
		})
	}
}

func TestFullObject(t *testing.T) {
	d := as[*ast.ObjDecl](t, parseDecl(t, `subcall mysub {
	IN_8 a
	DATA8 b
	OP(1,a,b)
l1:
	NOP()
end:
}`))
	checkEqual(t, "token", d.Tok, token.SUBCALL)
	checkEqual(t, "name", d.Name.Name, "mysub")
	checkEqual(t, "parameter count", len(d.Params()), 1)
	if len(d.Body) != 5 {
		t.Fatalf("got %d statements, want 5", len(d.Body))
	}

	as[*ast.DeclStmt](t, d.Body[0])
	as[*ast.DeclStmt](t, d.Body[1])

	call := as[*ast.CallStmt](t, d.Body[2])
	checkEqual(t, "opcode", call.Op.Name, "OP")
	if len(call.Args) != 3 {
		t.Fatalf("got %d arguments, want 3", len(call.Args))
	}
	checkLiteral(t, call.Args[0], token.INT, "1")
	checkEqual(t, "argument 1", as[*ast.Ident](t, call.Args[1]).Name, "a")
	checkEqual(t, "argument 2", as[*ast.Ident](t, call.Args[2]).Name, "b")

	l1 := as[*ast.LabeledStmt](t, d.Body[3])
	checkEqual(t, "label", l1.Label.Name, "l1")
	checkEqual(t, "opcode", as[*ast.CallStmt](t, l1.Stmt).Op.Name, "NOP")

	end := as[*ast.LabeledStmt](t, d.Body[4])
	checkEqual(t, "label", end.Label.Name, "end")
	as[*ast.EmptyStmt](t, end.Stmt)
}
