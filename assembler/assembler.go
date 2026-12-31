// Copyright 2016,2019 David Lechner <david@lechnology.com>
// Copyright 2019 LEGO System A/S
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

package assembler

import (
	"bufio"
	"bytes"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"math"
	"slices"
	"strconv"
	"strings"

	"github.com/ev3dev/lmsasm/ast"
	"github.com/ev3dev/lmsasm/bytecodes"
	"github.com/ev3dev/lmsasm/scanner"
	"github.com/ev3dev/lmsasm/token"
)

// Assembler converts a parsed source file to bytecodes.
type Assembler struct {
	fs     *token.FileSet
	file   *ast.File
	errors scanner.ErrorList
}

// New creates a new assembler for file. fs must be the file set that was used
// to parse the file.
func New(fs *token.FileSet, file *ast.File) *Assembler {
	return &Assembler{fs: fs, file: file}
}

// resolveConstInt evaluates a constant integer expression.
func resolveConstInt(expr ast.Expr) (int32, error) {
	switch e := expr.(type) {
	case *ast.BadExpr:
		return 0, errors.New("bad expression")
	case *ast.BasicLit:
		if e.Kind != token.INT {
			return 0, errors.New("expecting integer literal")
		}
		i, err := strconv.ParseInt(e.Value, 0, 32)
		if err != nil {
			return 0, err
		}
		return int32(i), nil
	case *ast.Ident:
		return resolveConstIntIdent(e)
	case *ast.ParenExpr:
		return resolveConstInt(e.X)
	case *ast.BinaryExpr:
		x, err := resolveConstInt(e.X)
		if err != nil {
			return 0, err
		}
		y, err := resolveConstInt(e.Y)
		if err != nil {
			return 0, err
		}
		// the result of any operation on two int32 fits in int64
		var v int64
		switch e.Op {
		case token.ADD:
			v = int64(x) + int64(y)
		case token.SUB:
			v = int64(x) - int64(y)
		case token.MUL:
			v = int64(x) * int64(y)
		case token.QUO:
			if y == 0 {
				return 0, errors.New("division by zero")
			}
			v = int64(x) / int64(y)
		default:
			return 0, errors.New("unknown binary operator")
		}
		if v < math.MinInt32 || v > math.MaxInt32 {
			return 0, errors.New("integer overflow in constant expression")
		}
		return int32(v), nil
	default:
		return 0, errors.New("expecting constant expression")
	}
}

func resolveConstIntIdent(ident *ast.Ident) (int32, error) {
	if ident.Obj == nil {
		return 0, errors.New("unknown identifier in expression")
	}
	if ident.Obj.Kind != ast.Con {
		return 0, errors.New("expecting constant identifier")
	}
	switch c := ident.Obj.Data.(type) {
	case bytecodes.Define:
		v, ok := c.Value.(int)
		if !ok {
			return 0, errors.New("expecting integer identifier")
		}
		return int32(v), nil
	case bytecodes.EnumMember:
		return c.Value, nil
	case nil:
		d, ok := ident.Obj.Decl.(*ast.DefineSpec)
		if !ok {
			return 0, errors.New("constant identifier is missing declaration")
		}
		return resolveConstInt(d.Value)
	default:
		return 0, errors.New("unknown constant")
	}
}

// valueSpecSize returns the size of a variable in bytes.
func valueSpecSize(spec *ast.ValueSpec) (int32, error) {
	switch spec.Type {
	case token.DATA8:
		return 1, nil
	case token.DATA16, token.HANDLE:
		return 2, nil
	case token.DATA32, token.DATAF:
		return 4, nil
	case token.ARRAY8, token.DATAS:
		return arraySize(spec.Length, 1)
	case token.ARRAY16:
		return arraySize(spec.Length, 2)
	case token.ARRAY32, token.ARRAYF:
		return arraySize(spec.Length, 4)
	default:
		return 0, fmt.Errorf("unknown value data type %q", spec.Type)
	}
}

// arraySize returns the size in bytes of an array with the given number of
// elements.
func arraySize(length ast.Expr, elementSize int32) (int32, error) {
	n, err := resolveConstInt(length)
	if err != nil {
		return 0, err
	}
	if n < 0 {
		return 0, errors.New("array size cannot be negative")
	}
	if n > math.MaxInt32/elementSize {
		return 0, errors.New("array is too big")
	}
	return n * elementSize, nil
}

// paramSpecSize returns the size of a subcall parameter in bytes.
func paramSpecSize(spec *ast.ParamSpec) (int32, error) {
	switch spec.Type {
	case token.IN_8, token.OUT_8, token.IO_8:
		return 1, nil
	case token.IN_16, token.OUT_16, token.IO_16, token.IN_H, token.OUT_H, token.IO_H:
		return 2, nil
	case token.IN_32, token.OUT_32, token.IO_32, token.IN_F, token.OUT_F, token.IO_F:
		return 4, nil
	case token.IN_S, token.OUT_S, token.IO_S:
		size, err := resolveConstInt(spec.Length)
		if err != nil {
			return 0, err
		}
		// the size is encoded as a single byte
		if size < 0 || size > math.MaxUint8 {
			return 0, errors.New("string parameter size must be between 0 and 255")
		}
		return size, nil
	default:
		return 0, fmt.Errorf("unknown parameter data type %q", spec.Type)
	}
}

// align rounds val up to the next multiple of size.
func align(val, size int64) int64 {
	return (val + size - 1) / size * size
}

// Flags for the first byte of each parameter. These are the same as the
// PRIMPAR_* macros in the LMS2012 source code.
const (
	primparShort     byte = 0x00
	primparLong      byte = 0x80
	primparConst     byte = 0x00
	primparVariable  byte = 0x40
	primparLocal     byte = 0x00
	primparGlobal    byte = 0x20
	primparHandle    byte = 0x10
	primparAddr      byte = 0x08
	primparIndex     byte = 0x1F
	primparConstSign byte = 0x20
	primparValue     byte = 0x3F
	primparBytes     byte = 0x07
	primparStringOld byte = 0
	primpar1Byte     byte = 1
	primpar2Bytes    byte = 2
	primpar4Bytes    byte = 3
	primparString    byte = 4
	primparLabel     byte = 0x20
)

func emitParamType(typ token.ParamType) *Instruction {
	var v uint8

	switch typ {
	case token.IN_8:
		v = 0x80
	case token.IN_16, token.IN_H:
		v = 0x81
	case token.IN_32:
		v = 0x82
	case token.IN_F:
		v = 0x83
	case token.IN_S:
		v = 0x84
	case token.OUT_8:
		v = 0x40
	case token.OUT_16, token.OUT_H:
		v = 0x41
	case token.OUT_32:
		v = 0x42
	case token.OUT_F:
		v = 0x43
	case token.OUT_S:
		v = 0x44
	case token.IO_8:
		v = 0xc0
	case token.IO_16, token.IO_H:
		v = 0xc1
	case token.IO_32:
		v = 0xc2
	case token.IO_F:
		v = 0xc3
	case token.IO_S:
		v = 0xc4
	default:
		panic("unexpected token.ParamType")
	}

	return emitUint8(v, "param type")
}

// newInstruction creates a new instruction from already encoded bytes.
func newInstruction(b []byte, desc string) *Instruction {
	return &Instruction{Bytes: b, size: int32(len(b)), Desc: desc}
}

func emitUint8(value uint8, desc string) *Instruction {
	return newInstruction([]byte{value}, desc)
}

// lcBytes encodes i using the smallest possible size.
func lcBytes(flag byte, i int32) []byte {
	switch {
	case -32 < i && i < 32:
		return []byte{primparShort | flag | (byte(i) & primparValue)}
	case -128 < i && i < 128:
		return []byte{primparLong | flag | primpar1Byte, byte(i)}
	case -32768 < i && i < 32768:
		return lc2Bytes(flag, int16(i))
	default:
		return lc4Bytes(flag, uint32(i))
	}
}

// lc2Bytes encodes i using the 16-bit format.
func lc2Bytes(flag byte, i int16) []byte {
	return binary.LittleEndian.AppendUint16([]byte{primparLong | flag | primpar2Bytes}, uint16(i))
}

// lc4Bytes encodes u using the 32-bit format.
func lc4Bytes(flag byte, u uint32) []byte {
	return binary.LittleEndian.AppendUint32([]byte{primparLong | flag | primpar4Bytes}, u)
}

// checkIntParam checks that i can be used as an argument for a parameter of type
// paramType. hex is true if it was written as a hex literal, which can also be
// an unsigned value. kind describes the value.
func checkIntParam(i int64, hex bool, paramType bytecodes.ParamType, kind string) error {
	var lo, hi int64
	switch paramType {
	case bytecodes.ParamTypeInt8, bytecodes.ParamTypeNumberParams:
		lo, hi = math.MinInt8, math.MaxInt8
	case bytecodes.ParamTypeInt16:
		lo, hi = math.MinInt16, math.MaxInt16
	case bytecodes.ParamTypeInt32, bytecodes.ParamTypeVariable:
		lo, hi = math.MinInt32, math.MaxInt32
	default:
		return fmt.Errorf("using %s constant for non-integer parameter %v", kind, paramType)
	}
	if hex {
		hi = hi*2 + 1
	}
	if i < lo || i > hi {
		return fmt.Errorf("%s value is too big for %v", kind, paramType)
	}
	return nil
}

func emitIntConst(value, qualifier string, paramType bytecodes.ParamType) (*Instruction, error) {
	var b []byte
	hex := strings.HasPrefix(value, "0x")
	i, err := strconv.ParseInt(value, 0, 32)
	if err == nil {
		b = lcBytes(primparConst, int32(i))
	} else if hex {
		// Allow unsigned int, but only for hex literals
		u, err := strconv.ParseUint(value, 0, 32)
		if err != nil {
			return nil, err
		}
		i = int64(u)
		b = lc4Bytes(primparConst, uint32(u))
	} else {
		return nil, err
	}

	if err := checkIntParam(i, hex, paramType, "int"); err != nil {
		return nil, err
	}
	return newInstruction(b, qualifier+" int"), nil
}

func emitFloatConst(value, qualifier string, paramType bytecodes.ParamType, quirks QuirkFlags) (*Instruction, error) {
	f, err := strconv.ParseFloat(strings.TrimSuffix(value, "F"), 32)
	if err != nil {
		return nil, err
	}

	switch paramType {
	case bytecodes.ParamTypeFloat, bytecodes.ParamTypeVariable:
		// OK
	default:
		return nil, fmt.Errorf("using float constant for non-float parameter %v", paramType)
	}

	bits := math.Float32bits(float32(f))
	var b []byte
	if quirks&OptimizeFloatConst != 0 {
		b = lcBytes(primparConst, int32(bits))
	} else {
		// EV3-G quirk - 0.0F is always emitted as long value
		b = lc4Bytes(primparConst, bits)
	}
	return newInstruction(b, qualifier+" float"), nil
}

// unescaper replaces the escape sequences in string literals. All sequences are
// handled in a single pass so that the output of one replacement is never
// mistaken for part of another escape sequence.
var unescaper = strings.NewReplacer(
	`\\`, `\`,
	`\n`, "\n",
	`\r`, "\r",
	`\t`, "\t",
	// lms2012 uses `"` instead of `'` for \q, but this doesn't make
	// sense because strings are single quoted
	`\q`, "'",
)

func emitStringConst(value, qualifier string, paramType bytecodes.ParamType) (*Instruction, error) {
	switch paramType {
	case bytecodes.ParamTypeString, bytecodes.ParamTypeVariable:
		// OK
	case bytecodes.ParamTypeInt8:
		// TODO: ev3.yml needs to be updated to differentiate between PAR8 and array of PAR8
	default:
		return nil, fmt.Errorf("using string constant for non-string parameter %v", paramType)
	}

	b := []byte{primparLong | primparConst | primparStringOld}
	b = append(b, unescaper.Replace(value)...)
	b = append(b, 0) // null terminator
	return newInstruction(b, qualifier+" string"), nil
}

// checkConstDirection checks that a constant can be used as an argument for a
// parameter with this direction. The VM uses a temporary value for a number, so
// nothing is overwritten if it is used for an inout parameter. Writing to a
// string would overwrite the program.
func checkConstDirection(direction bytecodes.Direction, isString bool) error {
	if direction == bytecodes.DirectionOut || direction == bytecodes.DirectionInOut && isString {
		return fmt.Errorf("using constant for %s parameter", direction)
	}
	return nil
}

func emitEnum(value int32, paramType bytecodes.ParamType) (*Instruction, error) {
	if err := checkIntParam(int64(value), false, paramType, "enum"); err != nil {
		return nil, err
	}
	return newInstruction(lcBytes(primparConst, value), "enum"), nil
}

func emitVar(variable variableInfo, global bool, paramType bytecodes.ParamType) (*Instruction, error) {
	if !valueTypeOk(variable.valueType, paramType) {
		return nil, fmt.Errorf("variable type %v does not match parameter type %v",
			variable.valueType, paramType)
	}

	if global {
		return newInstruction(lcBytes(primparVariable|primparGlobal, variable.offset), "global var"), nil
	}
	return newInstruction(lcBytes(primparVariable|primparLocal, variable.offset), "local var"), nil
}

func emitHandle(variable variableInfo, global bool, paramType bytecodes.ParamType) (*Instruction, error) {
	if variable.valueType != token.HANDLE {
		// TODO: additional type checking could be done to ensure this is an array
		// handle vs. a file handle
		return nil, errors.New("expecting HANDLE variable")
	}

	switch paramType {
	case bytecodes.ParamTypeString, bytecodes.ParamTypeVariable:
		// OK
	case bytecodes.ParamTypeInt8, bytecodes.ParamTypeInt16, bytecodes.ParamTypeInt32, bytecodes.ParamTypeFloat:
		// TODO: ev3.yml needs to be updated to differentiate between PAR8 and array of PAR8
	default:
		return nil, fmt.Errorf("cannot use handle for parameter %v", paramType)
	}

	flags := primparVariable | primparHandle
	desc := "local handle"
	if global {
		flags |= primparGlobal
		desc = "global handle"
	}

	// unlike other variables, there is no short format for handles
	if -128 < variable.offset && variable.offset < 128 {
		return newInstruction([]byte{primparLong | flags | primpar1Byte, byte(variable.offset)}, desc), nil
	}
	// offsets are unsigned, so all 16 bits can be used
	if variable.offset <= math.MaxUint16 {
		return newInstruction(lc2Bytes(flags, int16(variable.offset)), desc), nil
	}
	return newInstruction(lc4Bytes(flags, uint32(variable.offset)), desc), nil
}

func emitObjIndex(obj *ast.ObjDecl) *Instruction {
	return newInstruction(lcBytes(primparConst, obj.Index+1), "object index")
}

// expr encodes an expression that is used as an argument for a parameter with
// the given type and direction. param is the parameter from the definition of the
// opcode. It is only used to find out what names refer to, so it stays the same
// when the type isn't checked because of the bang operator.
func (o *objectAssembler) expr(expr ast.Expr, param bytecodes.Param, paramType bytecodes.ParamType, direction bytecodes.Direction) (*Instruction, error) {
	switch e := expr.(type) {
	case *ast.BadExpr:
		return nil, errors.New("bad expression")
	case *ast.Ident:
		return o.identExpr(e, param, paramType, direction)
	case *ast.BasicLit:
		if err := checkConstDirection(direction, e.Kind == token.STRING); err != nil {
			return nil, err
		}
		switch e.Kind {
		case token.INT:
			return emitIntConst(e.Value, "literal", paramType)
		case token.FLOAT:
			return emitFloatConst(e.Value, "literal", paramType, o.quirks)
		case token.STRING:
			// e.Value is quoted, so slice to trim the quotes
			return emitStringConst(e.Value[1:len(e.Value)-1], "literal", paramType)
		default:
			return nil, errors.New("bad literal")
		}
	case *ast.ParenExpr:
		return o.expr(e.X, param, paramType, direction)
	case *ast.UnaryExpr:
		return o.unaryExpr(e, param, paramType, direction)
	case *ast.BinaryExpr:
		if err := checkConstDirection(direction, false); err != nil {
			return nil, err
		}
		// TODO: should handle types other than int
		i, err := resolveConstInt(e)
		if err != nil {
			return nil, err
		}
		return emitIntConst(strconv.Itoa(int(i)), "sum", paramType)
	default:
		return nil, fmt.Errorf("unexpected expression type %T", expr)
	}
}

func (o *objectAssembler) identExpr(ident *ast.Ident, param bytecodes.Param, paramType bytecodes.ParamType, direction bytecodes.Direction) (*Instruction, error) {
	ident = o.resolveName(ident, param)
	if ident.Obj == nil {
		return nil, errors.New("unknown identifier in expression")
	}
	if paramType == bytecodes.ParamTypeLabel {
		_, isDefine := ident.Obj.Decl.(*ast.DefineSpec)
		if ident.Obj.Kind != ast.Lbl && !isDefine {
			return nil, fmt.Errorf("unknown label %s", ident.Name)
		}
	}
	switch ident.Obj.Kind {
	case ast.Obj, ast.Cmd, ast.Lbl:
		if err := checkConstDirection(direction, false); err != nil {
			return nil, err
		}
	}
	switch ident.Obj.Kind {
	case ast.Con:
		switch c := ident.Obj.Data.(type) {
		case bytecodes.Define:
			_, isString := c.Value.(string)
			if err := checkConstDirection(direction, isString); err != nil {
				return nil, err
			}
			switch v := c.Value.(type) {
			case int:
				return emitIntConst(strconv.Itoa(v), "define", paramType)
			case float64:
				return emitFloatConst(strconv.FormatFloat(v, 'f', -1, 32), "define", paramType, o.quirks)
			case string:
				return emitStringConst(v, "define", paramType)
			default:
				return nil, errors.New("unknown type in bytecode defines")
			}
		case bytecodes.EnumMember:
			if err := checkConstDirection(direction, false); err != nil {
				return nil, err
			}
			return emitEnum(c.Value, paramType)
		case nil:
			d := ident.Obj.Decl.(*ast.DefineSpec)
			// The meaning of names in the value doesn't depend on where the
			// define is used, so don't pass on param.
			return o.expr(d.Value, bytecodes.Param{}, paramType, direction)
		default:
			return nil, errors.New("unknown constant")
		}
	case ast.Obj:
		return emitObjIndex(ident.Obj.Decl.(*ast.ObjDecl)), nil
	case ast.Var:
		info, global, ok := o.lookup(ident.Name)
		if !ok {
			return nil, errors.New("unknown variable")
		}
		return emitVar(info, global, paramType)
	case ast.Par:
		info, ok := o.locals.vars[ident.Name]
		if !ok {
			return nil, errors.New("unknown parameter")
		}
		return emitVar(info, false, paramType)
	case ast.Op:
		return nil, errors.New("opcode not allowed as argument")
	case ast.Cmd:
		cmd := ident.Obj.Data.(bytecodes.Command)
		return emitIntConst(strconv.Itoa(int(cmd.Value)), "subcommand", bytecodes.ParamTypeInt8)
	case ast.Lbl:
		// label bytes will be filled in later
		return &Instruction{size: labelSize, Desc: "label", label: ident}, nil
	default:
		return nil, errors.New("bad identifier")
	}
}

func (o *objectAssembler) unaryExpr(e *ast.UnaryExpr, param bytecodes.Param, paramType bytecodes.ParamType, direction bytecodes.Direction) (*Instruction, error) {
	switch e.Op {
	case token.AT:
		ident, ok := e.X.(*ast.Ident)
		if !ok {
			return nil, errors.New("expecting identifier")
		}
		info, global, ok := o.lookup(ident.Name)
		if !ok {
			return nil, errors.New("unknown handle")
		}
		return emitHandle(info, global, paramType)
	case token.BANG:
		// bang operator lets us pass anything as a parameter - unsafe!
		return o.expr(e.X, param, bytecodes.ParamTypeVariable, bytecodes.DirectionIn)
	case token.ADD:
		return o.expr(e.X, param, paramType, direction)
	case token.SUB:
		lit, ok := e.X.(*ast.BasicLit)
		if !ok {
			return nil, errors.New("expecting literal")
		}
		if err := checkConstDirection(direction, false); err != nil {
			return nil, err
		}
		switch lit.Kind {
		case token.INT:
			return emitIntConst("-"+lit.Value, "literal", paramType)
		case token.FLOAT:
			return emitFloatConst("-"+lit.Value, "literal", paramType, o.quirks)
		default:
			return nil, errors.New("expecting numeric literal")
		}
	default:
		return nil, errors.New("unknown unary operator")
	}
}

// Program is an assembled program.
type Program struct {
	Magic      [4]byte
	Size       int32
	Version    uint16
	GlobalSize int32
	Objects    []*Object
}

// Object is an assembled vmthread, subcall or block.
type Object struct {
	Offset       int32
	Owner        uint16
	Trigger      int16
	LocalSize    int32
	Instructions []*Instruction
}

// Instruction is a single opcode or argument.
type Instruction struct {
	Bytes []byte
	size  int32
	Desc  string // for debug
	label *ast.Ident
}

// QuirkFlags change the compiler behavior
type QuirkFlags uint32

// QuirkFlags values
const (
	OptimizeFloatConst       QuirkFlags = 1 << iota // allow float constant values to be smaller than primparLong | primparConst | primpar4Bytes
	OptimizeLabels                                  // allow labels offset constant values to be smaller than primparLong | primparConst | primpar2Bytes
	OptimizeDuplicateObjects                        // allow multiple object pointer to point to the same bytecodes
)

// AssembleOptions specify options for the Assemble() function
type AssembleOptions struct {
	Version uint16
	Quirks  QuirkFlags
}

// optimizeLabels reduces the size of offsets to labels to the optimum size
// instead of using the default size of 3 bytes. The return value is the total
// size in which the list of instructions has changed.
func optimizeLabels(instructions []*Instruction, labels map[string]int32, baseOffset int32) int32 {
	totalDiff := int32(0)
	ipc := baseOffset
	for _, i := range instructions {
		if i.label != nil {
			if offset, ok := labels[i.label.Name]; ok {
				// see what the actual size of the label is
				bytes := lcBytes(primparConst, offset-ipc-i.size)
				diff := i.size - int32(len(bytes))
				// if the size of the label changed from the previous value then
				// update the size of this instruction and the offset of all labels
				// after this instruction
				if diff > 0 {
					totalDiff += diff
					i.size -= diff
					for n, l := range labels {
						if l > ipc {
							labels[n] -= diff
						}
					}
				}
			}
		}
		ipc += i.size
	}
	return totalDiff
}

func tokenParamTypeToBytecodeParamType(paramType token.ParamType) (bytecodes.ParamType, bytecodes.Direction) {
	switch paramType {
	case token.IN_8:
		return bytecodes.ParamTypeInt8, bytecodes.DirectionIn
	case token.IN_16:
		return bytecodes.ParamTypeInt16, bytecodes.DirectionIn
	case token.IN_32:
		return bytecodes.ParamTypeInt32, bytecodes.DirectionIn
	case token.IN_F:
		return bytecodes.ParamTypeFloat, bytecodes.DirectionIn
	case token.IN_S:
		return bytecodes.ParamTypeString, bytecodes.DirectionIn
	case token.IN_H:
		return bytecodes.ParamTypeHandle, bytecodes.DirectionIn
	case token.OUT_8:
		return bytecodes.ParamTypeInt8, bytecodes.DirectionOut
	case token.OUT_16:
		return bytecodes.ParamTypeInt16, bytecodes.DirectionOut
	case token.OUT_32:
		return bytecodes.ParamTypeInt32, bytecodes.DirectionOut
	case token.OUT_F:
		return bytecodes.ParamTypeFloat, bytecodes.DirectionOut
	case token.OUT_S:
		return bytecodes.ParamTypeString, bytecodes.DirectionOut
	case token.OUT_H:
		return bytecodes.ParamTypeHandle, bytecodes.DirectionOut
	case token.IO_8:
		return bytecodes.ParamTypeInt8, bytecodes.DirectionInOut
	case token.IO_16:
		return bytecodes.ParamTypeInt16, bytecodes.DirectionInOut
	case token.IO_32:
		return bytecodes.ParamTypeInt32, bytecodes.DirectionInOut
	case token.IO_F:
		return bytecodes.ParamTypeFloat, bytecodes.DirectionInOut
	case token.IO_S:
		return bytecodes.ParamTypeString, bytecodes.DirectionInOut
	case token.IO_H:
		return bytecodes.ParamTypeHandle, bytecodes.DirectionInOut
	}
	panic("bad token.ParamType")
}

func valueTypeOk(valueType token.ValueType, paramType bytecodes.ParamType) bool {
	switch valueType {
	case token.DATA8, token.ARRAY8:
		return paramType == bytecodes.ParamTypeInt8 || paramType == bytecodes.ParamTypeVariable
	case token.DATA16, token.ARRAY16:
		return paramType == bytecodes.ParamTypeInt16 || paramType == bytecodes.ParamTypeVariable
	case token.DATA32, token.ARRAY32:
		return paramType == bytecodes.ParamTypeInt32 || paramType == bytecodes.ParamTypeVariable
	case token.DATAF, token.ARRAYF:
		return paramType == bytecodes.ParamTypeFloat || paramType == bytecodes.ParamTypeVariable
	case token.DATAS:
		return paramType == bytecodes.ParamTypeString || paramType == bytecodes.ParamTypeInt8 || paramType == bytecodes.ParamTypeVariable
	case token.HANDLE:
		return paramType == bytecodes.ParamTypeHandle || paramType == bytecodes.ParamTypeVariable
	}
	panic("bad token.ValueType")
}

func tokenParamTypeToTokenValueType(paramType token.ParamType) token.ValueType {
	switch paramType {
	case token.IN_8, token.OUT_8, token.IO_8:
		return token.DATA8
	case token.IN_16, token.OUT_16, token.IO_16:
		return token.DATA16
	case token.IN_32, token.OUT_32, token.IO_32:
		return token.DATA32
	case token.IN_F, token.OUT_F, token.IO_F:
		return token.DATAF
	case token.IN_S, token.OUT_S, token.IO_S:
		return token.DATAS
	case token.IN_H, token.OUT_H, token.IO_H:
		return token.HANDLE
	}
	panic("bad token.ParamType")
}

// resolveSubcall returns the subcall that expr refers to. param is the first
// parameter of CALL.
func (o *objectAssembler) resolveSubcall(expr ast.Expr, param bytecodes.Param) (*ast.ObjDecl, error) {
	if paren, ok := expr.(*ast.ParenExpr); ok {
		return o.resolveSubcall(paren.X, param)
	}
	ident, ok := expr.(*ast.Ident)
	if !ok {
		return nil, errors.New("first argument must be the name of a subcall")
	}
	ident = o.resolveName(ident, param)
	if ident.Obj == nil {
		return nil, fmt.Errorf("unknown subcall %s", ident.Name)
	}
	switch d := ident.Obj.Decl.(type) {
	case *ast.ObjDecl:
		if d.Tok == token.SUBCALL {
			return d, nil
		}
	case *ast.DefineSpec:
		return o.resolveSubcall(d.Value, bytecodes.Param{})
	}
	return nil, fmt.Errorf("%s is not a subcall", ident.Name)
}

// endsWithCall tests if the last statement in body is a call to the opcode with
// the given name. A label after the call counts as a statement since the label
// can be the target of a jump.
func endsWithCall(body []ast.Stmt, name string) bool {
	if len(body) == 0 {
		return false
	}
	stmt := body[len(body)-1]
	for {
		labeled, ok := stmt.(*ast.LabeledStmt)
		if !ok {
			break
		}
		stmt = labeled.Stmt
	}
	call, ok := stmt.(*ast.CallStmt)
	return ok && call.Op.Name == name
}

// checkDefines reports an error for each define in file that directly or
// indirectly refers to itself. These can never be resolved to a value.
func (a *Assembler) checkDefines() {
	const (
		visiting = iota + 1
		done
	)
	state := make(map[*ast.DefineSpec]int)

	var visit func(spec *ast.DefineSpec)
	visit = func(spec *ast.DefineSpec) {
		state[spec] = visiting
		ast.Inspect(spec.Value, func(node ast.Node) bool {
			ident, ok := node.(*ast.Ident)
			if !ok || ident.Obj == nil {
				return true
			}
			if ref, ok := ident.Obj.Decl.(*ast.DefineSpec); ok {
				switch state[ref] {
				case visiting:
					a.errorf(ident.Pos(), "define %s refers to itself", ref.Name.Name)
				case done:
					// OK
				default:
					visit(ref)
				}
			}
			return true
		})
		state[spec] = done
	}

	// Only defines in the global scope can be used before they are declared, so
	// there is no need to check defines inside of objects.
	for _, decl := range a.file.Decls {
		if d, ok := decl.(*ast.GenDecl); ok {
			if spec, ok := d.Spec.(*ast.DefineSpec); ok && state[spec] == 0 {
				visit(spec)
			}
		}
	}
}

// size of labels in bytes, unless using the OptimizeLabels quirk
const labelSize = 3

type variableInfo struct {
	offset    int32
	valueType token.ValueType
}

// dataArea is the memory layout of global or local variables.
type dataArea struct {
	vars map[string]variableInfo
	size int32
}

func newDataArea() *dataArea {
	return &dataArea{vars: make(map[string]variableInfo)}
}

// add allocates space for a new variable.
func (d *dataArea) add(name string, valueType token.ValueType, size int32) error {
	offset := int64(d.size)
	// The official assembler only considers the total size, even for arrays
	if size == 2 || size == 4 {
		offset = align(offset, int64(size))
	}
	end := offset + int64(size)
	if end > math.MaxInt32 {
		return errors.New("variables use too much memory")
	}
	d.vars[name] = variableInfo{int32(offset), valueType}
	d.size = int32(end)
	return nil
}

func (a *Assembler) errorf(pos token.Pos, format string, args ...any) {
	a.errors.Add(a.fs.Position(pos), fmt.Sprintf(format, args...))
}

// Assemble compiles code into LMS2012 VM bytecodes
func (a *Assembler) Assemble(options *AssembleOptions) (Program, error) {
	a.errors = nil

	a.checkDefines()
	if err := a.errors.Err(); err != nil {
		return Program{}, err
	}

	// program counter starts after headers
	pc := int32(programHeaderSize)
	for _, decl := range a.file.Decls {
		if _, ok := decl.(*ast.ObjDecl); ok {
			pc += objectHeaderSize
		}
	}

	globals := newDataArea()
	var objects []*Object

	for _, decl := range a.file.Decls {
		switch d := decl.(type) {
		case *ast.BadDecl:
			a.errorf(d.Pos(), "bad declaration")
		case *ast.GenDecl:
			switch s := d.Spec.(type) {
			case *ast.ValueSpec:
				size, err := valueSpecSize(s)
				if err != nil {
					a.errorf(s.Length.Pos(), "%v", err)
					continue
				}
				if err := globals.add(s.Name.Name, s.Type, size); err != nil {
					a.errorf(s.Pos(), "%v", err)
				}
			case *ast.ParamSpec:
				a.errorf(d.Pos(), "parameter declaration in global scope")
			}
		case *ast.ObjDecl:
			o := &objectAssembler{
				Assembler: a,
				quirks:    options.Quirks,
				globals:   globals,
				locals:    newDataArea(),
				labels:    make(map[string]int32),
				offset:    pc,
				pc:        pc,
			}
			obj := o.assemble(d)

			if options.Quirks&OptimizeDuplicateObjects != 0 {
				if i := slices.IndexFunc(objects, obj.equal); i >= 0 {
					// make new object point to offset of old object
					obj.Offset = objects[i].Offset
					obj.Instructions = nil
					objects = append(objects, obj)
					continue
				}
			}

			objects = append(objects, obj)
			pc = o.pc
		}
	}

	p := Program{
		Magic:      [4]byte{'L', 'E', 'G', 'O'},
		Size:       pc,
		Version:    options.Version,
		GlobalSize: globals.size,
		Objects:    objects,
	}

	return p, a.errors.Err()
}

// equal tests if two objects are interchangeable.
func (o *Object) equal(other *Object) bool {
	return o.Owner == other.Owner &&
		o.Trigger == other.Trigger &&
		o.LocalSize == other.LocalSize &&
		slices.EqualFunc(o.Instructions, other.Instructions, func(a, b *Instruction) bool {
			return bytes.Equal(a.Bytes, b.Bytes)
		})
}

// objectAssembler holds the state needed to assemble a single object.
type objectAssembler struct {
	*Assembler
	quirks QuirkFlags

	globals *dataArea
	locals  *dataArea
	labels  map[string]int32 // offset in program

	// names of all labels in the object, including ones after the current
	// statement that are not in labels yet
	labelNames map[string]bool

	offset       int32 // start of the object in the program
	pc           int32 // program counter
	instructions []*Instruction
}

// emit appends an instruction to the object.
func (o *objectAssembler) emit(i *Instruction) {
	o.pc += i.size
	o.instructions = append(o.instructions, i)
}

// lookup finds a variable by name. Local variables hide global variables.
func (o *objectAssembler) lookup(name string) (info variableInfo, global, ok bool) {
	if info, ok = o.locals.vars[name]; ok {
		return info, false, true
	}
	info, ok = o.globals.vars[name]
	return info, true, ok
}

// lookupOpcode finds an opcode by name. It returns nil if there isn't one. Names
// from the source code don't hide opcodes since they can't be called.
func (o *objectAssembler) lookupOpcode(name string) *ast.Object {
	op := o.file.Scope.Outer.Lookup(name)
	if op == nil || op.Kind != ast.Op {
		return nil
	}
	return op
}

func (o *objectAssembler) assemble(d *ast.ObjDecl) *Object {
	obj := &Object{Offset: o.offset}

	switch d.Tok {
	case token.BLOCK:
		obj.Owner = 1
		obj.Trigger = 1
	case token.SUBCALL:
		obj.Trigger = 1
		numParams := len(d.Params())
		if numParams > math.MaxUint8 {
			o.errorf(d.Name.Pos(), "too many parameters")
		}
		o.emit(emitUint8(uint8(numParams), "param count"))
	}

	o.labelNames = make(map[string]bool)
	ast.Inspect(d, func(node ast.Node) bool {
		if s, ok := node.(*ast.LabeledStmt); ok {
			o.labelNames[s.Label.Name] = true
		}
		return true
	})

	for _, stmt := range d.Body {
		o.stmt(stmt)
	}

	// subcalls have an implicit RETURN() op at the end
	if d.Tok == token.SUBCALL {
		o.implicitOp(d, "RETURN", "return")
	}
	// each object has an implicit OBJECT_END() op at the end
	o.implicitOp(d, "OBJECT_END", "object end")

	o.resolveLabels()

	obj.LocalSize = o.locals.size
	obj.Instructions = o.instructions
	return obj
}

// implicitOp emits the opcode with the given name unless the last statement of
// the object is already an explicit call to it.
func (o *objectAssembler) implicitOp(d *ast.ObjDecl, name, desc string) {
	op := o.lookupOpcode(name)
	if op == nil {
		// TODO: would be better to add RBrace token to ast.ObjDecl
		// and use its pos here.
		o.errorf(d.Pos(), "missing '%s' in bytecodes", name)
		return
	}
	if name == "RETURN" && endsWithCall(d.Body, name) {
		return
	}
	o.emit(emitUint8(op.Data.(bytecodes.Opcode).Value, desc))
}

func (o *objectAssembler) stmt(stmt ast.Stmt) {
	switch s := stmt.(type) {
	case *ast.BadStmt:
		o.errorf(s.Pos(), "bad statement")
	case *ast.DeclStmt:
		o.declStmt(s)
	case *ast.LabeledStmt:
		o.labels[s.Label.Name] = o.pc
		o.stmt(s.Stmt)
	case *ast.CallStmt:
		o.callStmt(s)
	}
}

func (o *objectAssembler) declStmt(stmt *ast.DeclStmt) {
	switch d := stmt.Decl.(type) {
	case *ast.BadDecl:
		o.errorf(d.Pos(), "bad declaration")
	case *ast.ObjDecl:
		o.errorf(d.Pos(), "nested object declaration not allowed")
	case *ast.GenDecl:
		switch s := d.Spec.(type) {
		case *ast.ValueSpec:
			size, err := valueSpecSize(s)
			if err != nil {
				o.errorf(s.Pos(), "%v", err)
				return
			}
			if err := o.locals.add(s.Name.Name, s.Type, size); err != nil {
				o.errorf(s.Pos(), "%v", err)
			}
		case *ast.ParamSpec:
			o.paramSpec(s)
		}
	}
}

func (o *objectAssembler) paramSpec(s *ast.ParamSpec) {
	// TODO: should check that parameters are not declared
	// after the first ObjDecl (and probably before the
	// first ValueSpec too)
	size, err := paramSpecSize(s)
	if err != nil {
		o.errorf(s.Pos(), "%v", err)
		return
	}
	if err := o.locals.add(s.Name.Name, tokenParamTypeToTokenValueType(s.Type), size); err != nil {
		o.errorf(s.Pos(), "%v", err)
	}

	o.emit(emitParamType(s.Type))
	switch s.Type {
	case token.IN_S, token.OUT_S, token.IO_S:
		o.emit(emitUint8(uint8(size), "param size"))
	}
}

// resolveName finds what ident refers to when it is used in an argument for param.
//
// The parser doesn't know about parameters, so if there is more than one thing
// with the same name, it could have picked one that can't be used for param. For
// example, PLAY could be a label, an object or a subcommand.
func (o *objectAssembler) resolveName(ident *ast.Ident, param bytecodes.Param) *ast.Ident {
	var obj *ast.Object
	switch {
	case param.Type == bytecodes.ParamTypeLabel:
		if o.labelNames[ident.Name] {
			obj = ast.NewObj(ast.Lbl, ident.Name)
		}
	case param.Type == bytecodes.ParamTypeSubparam:
		// The scope only has the subcommands that are supported by the VM. If it
		// isn't there, don't use something else with the same name.
		obj = o.file.Scope.Outer.Lookup(ident.Name)
		if obj == nil || obj.Kind != ast.Cmd {
			return &ast.Ident{NamePos: ident.NamePos, Name: ident.Name}
		}
	case param.Name == "OBJID" && ident.Obj != nil:
		// names from the source code, other than labels, were already resolved
		_, isBytecode := ident.Obj.Decl.(*ast.Scope)
		if isBytecode || ident.Obj.Kind == ast.Lbl {
			if global := o.file.Scope.Lookup(ident.Name); global != nil && global.Kind == ast.Obj {
				obj = global
			}
		}
	}
	if obj == nil {
		return ident
	}
	return &ast.Ident{NamePos: ident.NamePos, Name: ident.Name, Obj: obj}
}

// callStmt assembles an opcode and its arguments.
func (o *objectAssembler) callStmt(s *ast.CallStmt) {
	op := o.lookupOpcode(s.Op.Name)
	if op == nil {
		o.errorf(s.Op.Pos(), "unknown opcode %s", s.Op.Name)
		return
	}

	opcode := op.Data.(bytecodes.Opcode)
	o.emit(emitUint8(opcode.Value, "opcode"))

	params, err := o.callParams(s, opcode)
	if err != nil {
		o.errorf(s.Args[0].Pos(), "%v", err)
		return
	}
	numArgs := len(params) // expected number of arguments

	// PARVALUES is always the last parameter and matches any number of arguments
	var values *bytecodes.Param
	if n := len(params); n > 0 && params[n-1].Type == bytecodes.ParamTypeValues {
		values = &params[n-1]
	}

	for n, arg := range s.Args {
		// These are the "anything goes" settings for when there are too many
		// arguments.
		param := bytecodes.Param{Type: bytecodes.ParamTypeVariable, Dir: bytecodes.DirectionIn}
		switch {
		case values != nil && n >= len(params)-1:
			param.Type, param.Dir = values.ElementType, values.Dir
		case n < len(params):
			param = params[n]
		}

		// making the assumption that PARVALUES is always preceded by a length argument
		if values != nil && n == len(params)-2 {
			numArgs += o.countArg(arg) - 1
		}
		if param.Type == bytecodes.ParamTypeNumberParams {
			numArgs += o.countArg(arg)
		}

		i, err := o.expr(arg, param, param.Type, param.Dir)
		if err != nil {
			o.errorf(arg.Pos(), "%v", err)
			continue
		}
		o.emit(i)

		// CALL has an implicit argument after the name of the subcall
		if n == 0 && s.Op.Name == "CALL" {
			o.emit(newInstruction(lcBytes(primparConst, int32(len(params)-1)), "param count"))
		}
	}

	if numArgs != len(s.Args) {
		o.errorf(s.Op.Pos(), "expecting %d arguments but have %d", numArgs, len(s.Args))
	}
}

// countArg returns the value of an argument that specifies how many arguments
// follow.
func (o *objectAssembler) countArg(arg ast.Expr) int {
	n, err := resolveConstInt(arg)
	if err != nil {
		o.errorf(arg.Pos(), "%v", err)
		return 0
	}
	return int(n)
}

// callParams returns the parameters for a specific use of an opcode. For CALL
// and opcodes with subcommands, these depend on the first argument.
func (o *objectAssembler) callParams(s *ast.CallStmt, opcode bytecodes.Opcode) ([]bytecodes.Param, error) {
	if len(s.Args) == 0 || len(opcode.Params) == 0 {
		return opcode.Params, nil
	}

	first := opcode.Params[0]

	if s.Op.Name == "CALL" {
		subcall, err := o.resolveSubcall(s.Args[0], first)
		if err != nil {
			return nil, err
		}
		params := []bytecodes.Param{first}
		for _, p := range subcall.Params() {
			paramType, direction := tokenParamTypeToBytecodeParamType(p.Type)
			params = append(params, bytecodes.Param{Type: paramType, Dir: direction})
		}
		return params, nil
	}

	if first.Type == bytecodes.ParamTypeSubparam {
		if ident, ok := s.Args[0].(*ast.Ident); ok {
			if cmd, ok := first.Commands[ident.Name]; ok {
				return append([]bytecodes.Param{first}, cmd.Params...), nil
			}
		}
		return nil, fmt.Errorf("bad subparameter for opcode %s", s.Op.Name)
	}

	return opcode.Params, nil
}

// resolveLabels fills in the bytes of all instructions that refer to a label.
func (o *objectAssembler) resolveLabels() {
	// The EV3-G desktop software optimizes the size of labels
	if o.quirks&OptimizeLabels != 0 {
		for {
			diff := optimizeLabels(o.instructions, o.labels, o.offset)
			if diff == 0 {
				break
			}
			o.pc -= diff
		}
	}

	pc := o.offset
	for _, i := range o.instructions {
		pc += i.size
		if i.label == nil {
			continue
		}
		target, ok := o.labels[i.label.Name]
		if !ok {
			o.errorf(i.label.Pos(), "could not find matching label")
			continue
		}
		// jumps are relative to the end of the label
		if offset := target - pc; offset < math.MinInt16 || offset > math.MaxInt16 {
			o.errorf(i.label.Pos(), "label is too far away")
			continue
		}
		if i.size == labelSize {
			i.Bytes = lc2Bytes(primparConst, int16(target-pc))
		} else {
			i.Bytes = lcBytes(primparConst, target-pc)
		}
	}
}

// programHeader is the file format of the header of a program.
type programHeader struct {
	Magic      [4]byte
	Size       int32
	Version    uint16
	NumObjects uint16
	GlobalSize int32
}

// objectHeader is the file format of the header of each object.
type objectHeader struct {
	Offset    int32
	Owner     uint16
	Trigger   int16
	LocalSize int32
}

// sizes of the headers in bytes
const (
	programHeaderSize = 16
	objectHeaderSize  = 12
)

// Write writes the program to w using the .rbf file format.
func (p *Program) Write(w io.Writer) error {
	// bufio.Writer remembers the first error, so it is only checked at the end
	buf := bufio.NewWriter(w)

	binary.Write(buf, binary.LittleEndian, programHeader{
		Magic:      p.Magic,
		Size:       p.Size,
		Version:    p.Version,
		NumObjects: uint16(len(p.Objects)),
		GlobalSize: p.GlobalSize,
	})
	for _, o := range p.Objects {
		binary.Write(buf, binary.LittleEndian, objectHeader{
			Offset:    o.Offset,
			Owner:     o.Owner,
			Trigger:   o.Trigger,
			LocalSize: o.LocalSize,
		})
	}
	for _, o := range p.Objects {
		for _, i := range o.Instructions {
			buf.Write(i.Bytes)
		}
	}

	return buf.Flush()
}
