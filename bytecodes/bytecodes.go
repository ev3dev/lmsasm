// Copyright 2016 David Lechner <david@lechnology.com>
// Use of this source code is governed by a BSD-style
// license that can be found in the LICENSE file.

// Package bytecodes provides definitions of the bytecodes of the LMS2012 VM.
package bytecodes

import (
	"embed"
	"fmt"

	"go.yaml.in/yaml/v3"

	"github.com/ev3dev/lmsasm/ast"
)

//go:embed data/*.yml
var data embed.FS

type Defs struct {
	Defines map[string]Define
	Enums   map[string]Enum
	Ops     map[string]Opcode
}

type Opcode struct {
	Desc    string `yaml:",omitempty"`
	Value   uint8
	Params  []Param
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

type Param struct {
	Name        string
	Desc        string `yaml:",omitempty"`
	Type        ParamType
	ElementType ParamType `yaml:"element-type,omitempty"`
	Dir         Direction
	Commands    map[string]Command `yaml:",omitempty"`
	Enum        *Enum              `yaml:",omitempty"`
	Remarks     string             `yaml:",omitempty"`
}

type ParamType string

const (
	ParamTypeSubparam     ParamType = "SUBP"
	ParamTypeNumberParams           = "PARNO"
	ParamTypeLabel                  = "PARLAB"
	ParamTypeValues                 = "PARVALUES"
	ParamTypeInt8                   = "PAR8"
	ParamTypeInt16                  = "PAR16"
	ParamTypeInt32                  = "PAR32"
	ParamTypeFloat                  = "PARF"
	ParamTypeString                 = "PARS"
	ParamTypeVariable               = "PARV"
	ParamTypeHandle                 = "PARH"
)

type Direction string

const (
	DirectionIn    Direction = "in"
	DirectionOut             = "out"
	DirectionInOut           = "inout"
)

type SupportType string

const (
	SupportTypeOfficial SupportType = "official"
	SupportTypeXtended              = "xtended"
	SupportTypeCompat               = "compat"
)

type Command struct {
	Desc    string `yaml:",omitempty"`
	Value   uint8
	Params  []Param
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

type Enum struct {
	Desc    string `yaml:",omitempty"`
	Members map[string]EnumMember
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

type EnumMember struct {
	Desc    string `yaml:",omitempty"`
	Value   int32
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

type Define struct {
	Desc    string `yaml:",omitempty"`
	Value   interface{}
	Support *Support `yaml:",omitempty"`
	Remarks string   `yaml:",omitempty"`
}

type Support struct {
	Official bool
	Xtended  bool
	Compat   bool
}

func (s SupportType) OpcodeLookup(ops map[string]Opcode) map[uint8]string {
	m := make(map[uint8]string)
	for k, v := range ops {
		if !v.Support.Check(s) {
			continue
		}
		m[v.Value] = k
	}
	return m
}

func (s SupportType) CommandLookup(cmds map[string]Command) map[uint8]string {
	m := make(map[uint8]string)
	for k, v := range cmds {
		if !v.Support.Check(s) {
			continue
		}
		m[v.Value] = k
	}
	return m
}

func (s SupportType) EnumLookup(ems map[string]EnumMember) map[int32]string {
	m := make(map[int32]string)
	for k, v := range ems {
		if !v.Support.Check(s) {
			continue
		}
		m[v.Value] = k
	}
	return m
}

func (s *Support) Check(v SupportType) bool {
	if s == nil {
		return true // default value when "support:" is not specified in yaml
	}
	switch v {
	case SupportTypeOfficial:
		return s.Official
	case SupportTypeXtended:
		return s.Xtended
	case SupportTypeCompat:
		return s.Compat
	default:
		panic(fmt.Sprintf("Bad support version name %v", v))
	}
}

func GetDefs(name string) (Defs, error) {
	text, err := data.ReadFile("data/" + name + ".yml")
	if err != nil {
		return Defs{}, err
	}

	var defs Defs
	if err := yaml.Unmarshal(text, &defs); err != nil {
		return Defs{}, err
	}
	return defs, nil
}

func Scope(name string, support SupportType) (*ast.Scope, error) {
	defs, err := GetDefs(name)
	if err != nil {
		return nil, err
	}

	s := ast.NewScope(nil)

	for k, v := range defs.Defines {
		if !v.Support.Check(support) {
			continue
		}
		o := ast.NewObj(ast.Con, k)
		o.Decl = s
		o.Data = v
		s.Insert(o)
	}

	for _, e := range defs.Enums {
		for k, v := range e.Members {
			if !v.Support.Check(support) {
				continue
			}
			o := ast.NewObj(ast.Con, k)
			o.Decl = s
			o.Data = v
			s.Insert(o)
		}
	}

	for k, v := range defs.Ops {
		if !v.Support.Check(support) {
			continue
		}
		o := ast.NewObj(ast.Op, k)
		o.Decl = s
		o.Data = v
		s.Insert(o)
		for _, p := range v.Params {
			for k, v := range p.Commands {
				if !v.Support.Check(support) {
					continue
				}
				o := ast.NewObj(ast.Cmd, k)
				o.Decl = s
				o.Data = v
				s.Insert(o)
			}
		}
	}

	return s, nil
}
