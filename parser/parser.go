// Copyright 2009 The Go Authors. All rights reserved.
//           2016 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

// Package parser implements a parser for lms source files. Input may be
// provided in a variety of forms (see the various Parse* functions); the
// output is an abstract syntax tree (AST) representing the lms source. The
// parser is invoked through one of the Parse* functions.
package parser

import (
	"bytes"
	"fmt"

	"github.com/ev3dev/lmsasm/ast"
	"github.com/ev3dev/lmsasm/scanner"
	"github.com/ev3dev/lmsasm/token"
)

// The parser structure holds the parser's internal state.
type parser struct {
	file    *token.File
	errors  scanner.ErrorList
	scanner scanner.Scanner

	// Tracing/debugging
	mode   Mode // parsing mode
	trace  bool // == (mode & Trace != 0)
	indent int  // indentation used for tracing output

	// Next token
	pos token.Pos   // token position
	tok token.Token // one token look-ahead
	lit string      // token literal

	// Ordinary identifier scopes
	pkgScope   *ast.Scope   // pkgScope.Outer == nil
	topScope   *ast.Scope   // top-most scope; may be pkgScope
	unresolved []*ast.Ident // unresolved identifiers

	// Label scopes
	// (maintained by open/close LabelScope)
	labelScope  *ast.Scope     // label scope for current function
	targetStack [][]*ast.Ident // stack of unresolved labels
}

func (p *parser) init(fset *token.FileSet, filename string, src []byte, mode Mode) {
	p.file = fset.AddFile(filename, -1, len(src))
	p.file.SetLinesForContent(src)
	eh := func(pos token.Position, msg string) { p.errors.Add(pos, msg) }
	p.scanner.Init(bytes.NewBuffer(src), filename)
	p.scanner.Error = func(s *scanner.Scanner, msg string) { eh(s.Pos(), msg) }

	p.mode = mode
	p.trace = mode&Trace != 0 // for convenience (p.trace is used frequently)

	p.next()
}

// ----------------------------------------------------------------------------
// Scoping support

func (p *parser) openScope() {
	p.topScope = ast.NewScope(p.topScope)
}

func (p *parser) closeScope() {
	p.topScope = p.topScope.Outer
}

func (p *parser) openLabelScope() {
	p.labelScope = ast.NewScope(p.labelScope)
	p.targetStack = append(p.targetStack, nil)
}

func (p *parser) closeLabelScope() {
	// resolve labels
	n := len(p.targetStack) - 1
	scope := p.labelScope
	for _, ident := range p.targetStack[n] {
		ident.Obj = scope.Lookup(ident.Name)
		if ident.Obj == nil {
			ident.Obj = unresolved
			p.unresolved = append(p.unresolved, ident)
		}
	}
	// pop label scope
	p.targetStack = p.targetStack[0:n]
	p.labelScope = p.labelScope.Outer
}

func (p *parser) declare(decl, data any, scope *ast.Scope, kind ast.ObjKind, idents ...*ast.Ident) {
	for _, ident := range idents {
		assert(ident.Obj == nil, "identifier already declared or resolved")
		obj := ast.NewObj(kind, ident.Name)
		// remember the corresponding declaration for redeclaration
		// errors and global variable resolution/typechecking phase
		obj.Decl = decl
		obj.Data = data
		ident.Obj = obj
		if ident.Name != "_" {
			if alt := scope.Insert(obj); alt != nil && p.mode&DeclarationErrors != 0 {
				prevDecl := ""
				if pos := alt.Pos(); pos.IsValid() {
					prevDecl = fmt.Sprintf("\n\tprevious declaration at %s", p.file.Position(pos))
				}
				p.error(ident.Pos(), fmt.Sprintf("%s redeclared in this block%s", ident.Name, prevDecl))
			}
		}
	}
}

// The unresolved object is a sentinel to mark identifiers that have been added
// to the list of unresolved identifiers. The sentinel is only used for verifying
// internal consistency.
var unresolved = new(ast.Object)

// If x is an identifier, tryResolve attempts to resolve x by looking up
// the object it denotes. If no object is found and collectUnresolved is
// set, x is marked as unresolved and collected in the list of unresolved
// identifiers.
func (p *parser) tryResolve(x ast.Expr, collectUnresolved bool) {
	// nothing to do if x is not an identifier or the blank identifier
	ident, _ := x.(*ast.Ident)
	if ident == nil {
		return
	}
	assert(ident.Obj == nil, "identifier already declared or resolved")
	if ident.Name == "_" {
		return
	}
	// try to resolve the identifier
	for s := p.topScope; s != nil; s = s.Outer {
		if obj := s.Lookup(ident.Name); obj != nil {
			ident.Obj = obj
			return
		}
	}
	// all local scopes are known, so any unresolved identifier
	// must be found either in the file scope, package scope
	// (perhaps in another file), or universe scope --- collect
	// them so that they can be resolved later
	if collectUnresolved {
		ident.Obj = unresolved
		if n := len(p.targetStack) - 1; n >= 0 {
			// If there is a label scope open, collect the identifiers there.
			// They will be resolved when the scope is closed. Any unresolved
			// identifies in p.targetStack[n] will be moved to p.unresolved
			// at that time to be resolved later.
			p.targetStack[n] = append(p.targetStack[n], ident)
		} else {
			p.unresolved = append(p.unresolved, ident)
		}
	}
}

func (p *parser) resolve(x ast.Expr) {
	p.tryResolve(x, true)
}

// ----------------------------------------------------------------------------
// Parsing support

func (p *parser) printTrace(a ...any) {
	const dots = ". . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . . "
	const n = len(dots)
	pos := p.file.Position(p.pos)
	fmt.Printf("%5d:%3d: ", pos.Line, pos.Column)
	i := 2 * p.indent
	for i > n {
		fmt.Print(dots)
		i -= n
	}
	// i <= n
	fmt.Print(dots[0:i])
	fmt.Println(a...)
}

func trace(p *parser, msg string) *parser {
	p.printTrace(msg, "(")
	p.indent++
	return p
}

// Usage pattern: defer un(trace(p, "..."))
func un(p *parser) {
	p.indent--
	p.printTrace(")")
}

// Advance to the next token.
func (p *parser) next() {
	// Because of one-token look-ahead, print the previous token
	// when tracing as it provides a more readable output. The
	// very first token (!p.pos.IsValid()) is not initialized
	// (it is token.ILLEGAL), so don't print it .
	if p.trace && p.pos.IsValid() {
		s := p.tok.String()
		switch {
		case p.tok.IsLiteral():
			p.printTrace(s, p.lit)
		case p.tok.IsOperator(), p.tok.IsKeyword():
			p.printTrace("\"" + s + "\"")
		default:
			p.printTrace(s)
		}
	}

	p.tok = p.scanner.Scan()
	p.pos = p.file.Pos(p.scanner.Position.Offset)
	p.lit = p.scanner.TokenText()
}

// A bailout panic is raised to indicate early termination.
type bailout struct{}

func (p *parser) error(pos token.Pos, msg string) {
	epos := p.file.Position(pos)

	// If AllErrors is not set, discard errors reported on the same line
	// as the last recorded error and stop parsing if there are more than
	// 10 errors.
	if p.mode&AllErrors == 0 {
		n := len(p.errors)
		if n > 0 && p.errors[n-1].Pos.Line == epos.Line {
			return // discard - likely a spurious error
		}
		if n > 10 {
			panic(bailout{})
		}
	}

	p.errors.Add(epos, msg)
}

func (p *parser) errorExpected(pos token.Pos, msg string) {
	msg = "expected " + msg
	if pos == p.pos {
		// the error happened at the current position;
		// make the error message more specific
		msg += ", found '" + p.tok.String() + "'"
		if p.tok.IsLiteral() {
			msg += " " + p.lit
		}
	}
	p.error(pos, msg)
}

func (p *parser) expect(tok token.Token) token.Pos {
	pos := p.pos
	if p.tok != tok {
		p.errorExpected(pos, "'"+tok.String()+"'")
	}
	p.next() // make progress
	return pos
}

func assert(cond bool, msg string) {
	if !cond {
		panic("parser internal error: " + msg)
	}
}

// skipToEOF skips the rest of the file. There isn't any token that reliably marks
// the start of the next statement, so parsing can't continue after an error.
func (p *parser) skipToEOF() {
	for p.tok != token.EOF {
		p.next()
	}
}

// ----------------------------------------------------------------------------
// Identifiers

func (p *parser) parseIdent() *ast.Ident {
	pos := p.pos
	name := "_"
	if p.tok == token.IDENT {
		name = p.lit
		p.next()
	} else {
		p.expect(token.IDENT) // use expect() error handling
	}
	return &ast.Ident{NamePos: pos, Name: name}
}

// ----------------------------------------------------------------------------
// Blocks

func (p *parser) parseStmtList() (paramCount uint8, list []ast.Stmt) {
	if p.trace {
		defer un(trace(p, "StatementList"))
	}

	for p.tok != token.RBRACE && p.tok != token.EOF {
		s := p.parseStmt()
		list = append(list, s)

		// counting parameters...
		if d, ok := s.(*ast.DeclStmt); ok {
			if g, ok := d.Decl.(*ast.GenDecl); ok {
				if _, ok := g.Spec.(*ast.ParamSpec); ok {
					paramCount++
				}
			}
		}
	}

	return
}

func (p *parser) parseBody() (scope *ast.Scope, paramCount uint8, list []ast.Stmt) {
	if p.trace {
		defer un(trace(p, "Body"))
	}

	_ = p.expect(token.LBRACE)
	p.openScope()
	p.openLabelScope()
	scope = p.topScope
	paramCount, list = p.parseStmtList()
	p.closeLabelScope()
	p.closeScope()
	_ = p.expect(token.RBRACE)

	return
}

// ----------------------------------------------------------------------------
// Expressions

func (p *parser) parseExpr() ast.Expr {
	if p.trace {
		defer un(trace(p, "Expr"))
	}

	switch p.tok {
	case token.IDENT:
		x := p.parseIdent()
		p.resolve(x)
		return x

	case token.INT, token.FLOAT, token.STRING:
		x := &ast.BasicLit{ValuePos: p.pos, Kind: p.tok, Value: p.lit}
		p.next()
		return x

	case token.ADD, token.SUB, token.AT, token.BANG:
		x := p.parseUnaryExpr()
		return x

	case token.LPAREN:
		lparen := p.pos
		p.next()
		x := p.parseBinaryExpr(token.LowestPrec + 1)
		rparen := p.expect(token.RPAREN)
		return &ast.ParenExpr{Lparen: lparen, X: x, Rparen: rparen}
	}

	// we have an error
	pos := p.pos
	p.errorExpected(pos, "operand")
	p.skipToEOF()
	return &ast.BadExpr{From: pos, To: p.pos}
}

func (p *parser) parseUnaryExpr() ast.Expr {
	if p.trace {
		defer un(trace(p, "UnaryExpr"))
	}

	switch p.tok {
	case token.ADD, token.SUB:
		pos, op := p.pos, p.tok
		p.next()
		x := p.parseUnaryExpr()
		return &ast.UnaryExpr{OpPos: pos, Op: op, X: x}
	case token.AT:
		pos, op := p.pos, p.tok
		p.next()
		x := p.parseIdent()
		return &ast.UnaryExpr{OpPos: pos, Op: op, X: x}
	case token.BANG:
		pos, op := p.pos, p.tok
		p.next()
		x := p.parseExpr()
		return &ast.UnaryExpr{OpPos: pos, Op: op, X: x}
	}

	return p.parseExpr()
}

func (p *parser) tokPrec() (token.Token, int) {
	tok := p.tok
	return tok, tok.Precedence()
}

// parseBinaryExpr parses an expression where all of the operators outside of
// parentheses have a precedence of at least prec1.
func (p *parser) parseBinaryExpr(prec1 int) ast.Expr {
	if p.trace {
		defer un(trace(p, "BinaryExpr"))
	}

	x := p.parseUnaryExpr()
	for {
		op, oprec := p.tokPrec()
		if oprec < prec1 {
			return x
		}
		pos := p.expect(op)
		y := p.parseBinaryExpr(oprec + 1)
		x = &ast.BinaryExpr{X: x, OpPos: pos, Op: op, Y: y}
	}
}

// ----------------------------------------------------------------------------
// Arguments

func (p *parser) parseArgList() (a []ast.Expr) {
	if p.trace {
		defer un(trace(p, "ArgList"))
	}

	for {
		switch p.tok {
		case token.COMMA:
			p.next()
		case token.RPAREN, token.EOF:
			return
		default:
			a = append(a, p.parseExpr())
		}
	}
}

// ----------------------------------------------------------------------------
// Statements

func (p *parser) parseSimpleStmt() ast.Stmt {
	if p.trace {
		defer un(trace(p, "SimpleStmt"))
	}

	x := p.parseIdent()

	switch p.tok {
	case token.COLON:
		// labeled statement
		colon := p.pos
		p.next()
		stmt := &ast.LabeledStmt{Label: x, Colon: colon, Stmt: p.parseStmt()}
		p.declare(stmt, nil, p.labelScope, ast.Lbl, x)
		return stmt

	case token.LPAREN:
		// call statement
		p.resolve(x)
		lparen := p.pos
		p.next()
		y := p.parseArgList()
		rparen := p.expect(token.RPAREN)
		return &ast.CallStmt{Op: x, Lparen: lparen, Args: y, Rparen: rparen}
	}

	// unexpected
	return &ast.BadStmt{From: x.Pos(), To: p.pos}
}

func (p *parser) parseStmt() (s ast.Stmt) {
	if p.trace {
		defer un(trace(p, "Statement"))
	}

	switch p.tok {
	case token.IDENT:
		switch token.Lookup(p.lit) {
		case token.DEFINE, token.DATATYPE, token.PARAMTYPE:
			s = &ast.DeclStmt{Decl: p.parseDecl()}
		default:
			// label or opcode call
			s = p.parseSimpleStmt()
		}
	case token.RBRACE:
		// a semicolon may be omitted before a closing "}"
		s = &ast.EmptyStmt{Semicolon: p.pos, Implicit: true}
	default:
		// no statement found
		pos := p.pos
		p.errorExpected(pos, "statement")
		p.skipToEOF()
		s = &ast.BadStmt{From: pos, To: p.pos}
	}

	return
}

// ----------------------------------------------------------------------------
// Declarations

type parseSpecFunction func(lit string) ast.Spec

func (p *parser) parseDefineSpec(_ string) ast.Spec {
	if p.trace {
		defer un(trace(p, "DefineSpec"))
	}

	ident := p.parseIdent()
	value := p.parseExpr()

	spec := &ast.DefineSpec{
		Name:  ident,
		Value: value,
	}
	p.declare(spec, nil, p.topScope, ast.Con, ident)

	return spec
}

func (p *parser) parseValueSpec(lit string) ast.Spec {
	if p.trace {
		defer un(trace(p, "ValueSpec"))
	}

	typ := token.ValueType(lit)
	ident := p.parseIdent()
	var length ast.Expr
	switch typ {
	case token.DATAS, token.ARRAY8, token.ARRAY16, token.ARRAY32, token.ARRAYF:
		length = p.parseExpr()
	}

	spec := &ast.ValueSpec{
		Type:   typ,
		Name:   ident,
		Length: length,
	}
	p.declare(spec, nil, p.topScope, ast.Var, ident)

	return spec
}

func (p *parser) parseParamSpec(lit string) ast.Spec {
	if p.trace {
		defer un(trace(p, "ParamSpec"))
	}

	typ := token.ParamType(lit)
	ident := p.parseIdent()
	var length ast.Expr
	switch typ {
	case token.IN_S, token.OUT_S, token.IO_S:
		length = p.parseExpr()
	}

	spec := &ast.ParamSpec{
		Type:   typ,
		Name:   ident,
		Length: length,
	}
	p.declare(spec, nil, p.topScope, ast.Par, ident)

	return spec
}

func (p *parser) parseGenDecl(tok token.Token, lit string, f parseSpecFunction) *ast.GenDecl {
	if p.trace {
		defer un(trace(p, "GenDecl("+lit+")"))
	}

	pos := p.expect(token.IDENT)
	spec := f(lit)

	return &ast.GenDecl{
		TokPos: pos,
		Tok:    tok,
		Spec:   spec,
	}
}

func (p *parser) parseObjDecl(tok token.Token) ast.Decl {
	if p.trace {
		defer un(trace(p, "ObjDecl"))
	}

	pos := p.pos
	_ = p.expect(token.IDENT)
	name := p.parseIdent()
	scope, paramCount, body := p.parseBody()

	var index int32
	for _, o := range p.topScope.Objects {
		if o.Kind == ast.Obj {
			index++
		}
	}

	obj := &ast.ObjDecl{
		Scope:      scope,
		TokPos:     pos,
		Tok:        tok,
		Name:       name,
		Index:      index,
		ParamCount: paramCount,
		Body:       body,
	}
	p.declare(obj, nil, p.topScope, ast.Obj, name)

	return obj
}

func (p *parser) parseDecl() ast.Decl {
	if p.trace {
		defer un(trace(p, "Declaration"))
	}

	var f parseSpecFunction
	tok := token.Lookup(p.lit)
	switch tok {
	case token.DEFINE:
		f = p.parseDefineSpec

	case token.DATATYPE:
		f = p.parseValueSpec

	case token.PARAMTYPE:
		f = p.parseParamSpec

	case token.VMTHREAD, token.SUBCALL, token.BLOCK:
		return p.parseObjDecl(tok)

	default:
		pos := p.pos
		p.errorExpected(pos, "declaration")
		p.skipToEOF()
		return &ast.BadDecl{From: pos, To: p.pos}
	}

	return p.parseGenDecl(tok, p.lit, f)
}

// ----------------------------------------------------------------------------
// Source files

func (p *parser) parseFile() *ast.File {
	if p.trace {
		defer un(trace(p, "File"))
	}

	// Don't bother parsing the rest if we had errors scanning the first token.
	// Likely not a lms source file at all.
	if p.errors.Len() != 0 {
		return nil
	}

	s := p.topScope
	p.openScope()
	p.pkgScope = p.topScope
	var decls []ast.Decl

	for p.tok != token.EOF {
		decls = append(decls, p.parseDecl())
	}

	p.closeScope()
	assert(p.topScope == s, "unbalanced scopes")
	assert(p.labelScope == nil, "unbalanced label scopes")

	// resolve global identifiers within the same file
	i := 0
	for _, ident := range p.unresolved {
		// i <= index for current ident
		assert(ident.Obj == unresolved, "object already resolved")
		ident.Obj = p.pkgScope.Lookup(ident.Name) // also removes unresolved sentinel
		if ident.Obj == nil {
			p.unresolved[i] = ident
			i++
		}
	}

	return &ast.File{
		Decls:      decls,
		Scope:      p.pkgScope,
		Unresolved: p.unresolved[0:i],
	}
}
