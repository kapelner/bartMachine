package bartmachine

// The engine is compiled from internal/engine with the package. With the build tag bart_system, a library is linked instead: see README.md.

/*
#cgo !bart_system CFLAGS: -I${SRCDIR}/internal/engine/c
#cgo !bart_system CXXFLAGS: -std=c++17 -O3 -g0 -DNDEBUG -Wno-ignored-attributes -Wno-attributes -Wno-unknown-pragmas
#cgo !bart_system CXXFLAGS: -I${SRCDIR}/internal/engine/src -I${SRCDIR}/internal/engine/cpp -I${SRCDIR}/internal/engine/c -I${SRCDIR}/internal/engine/include
#cgo !bart_system,!darwin CXXFLAGS: -fopenmp
#cgo !bart_system,!darwin LDFLAGS: -fopenmp
#cgo bart_system LDFLAGS: -lbart
#include "bridge.h"
#include <stdlib.h>
*/
import "C"

import (
	"context"
	"errors"
	"fmt"
	"runtime"
	"runtime/cgo"
	"unsafe"
)

// An Error says what the engine or this package found wrong.
type Error struct {
	// Invalid: an argument is wrong. Otherwise something else failed, such as memory.
	Invalid bool
	Message string
}

func (e *Error) Error() string { return "bartmachine: " + e.Message }

var (
	// ErrClosed is returned by the methods of a Model after Close.
	ErrClosed = errors.New("bartmachine: the model is closed")
	errNil    = errors.New("bartmachine: there is no table")
)

func invalid(format string, values ...any) error {
	return &Error{Invalid: true, Message: fmt.Sprintf(format, values...)}
}

// EngineVersion returns the version of the engine, which is that of the R package bartMachine, not of this module.
func EngineVersion() string { return C.GoString(C.bart_version()) }

// A session is what one call into the engine needs: it stays on its thread, to which the engine's last error belongs, keeps the memory of Go
// that C sees in place, and raises a flag for the engine when the context is done.
type session struct {
	ctx      context.Context
	pins     runtime.Pinner
	cleanups []func()
}

func run(ctx context.Context, f func(s *session) error) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	runtime.LockOSThread()
	defer runtime.UnlockOSThread()
	s := &session{ctx: ctx}
	defer s.end()
	if ctx.Done() != nil {
		flag := C.bart_stop_new()
		if flag == nil {
			return &Error{Message: "out of memory"}
		}
		raised := make(chan struct{})
		cancel := context.AfterFunc(ctx, func() {
			C.bart_stop_request(flag)
			close(raised)
		})
		// a progress function may call the engine again, so there may be an outer flag to go back to
		outer := C.bart_go_set_stop(flag)
		s.cleanups = append(s.cleanups, func() {
			C.bart_go_set_stop(outer)
			if !cancel() {
				<-raised
			}
			C.bart_stop_free(flag)
		})
	}
	return f(s)
}

func (s *session) end() {
	for i := len(s.cleanups) - 1; i >= 0; i-- {
		s.cleanups[i]()
	}
	s.pins.Unpin()
}

// check turns a status into an error. It must follow the call that gave the status.
func (s *session) check(status C.bart_status) error {
	switch status {
	case C.BART_OK:
		return nil
	case C.BART_INTERRUPTED:
		if err := s.ctx.Err(); err != nil {
			return err
		}
	}
	return &Error{Invalid: status == C.BART_INVALID, Message: C.GoString(C.bart_last_error())}
}

func (s *session) numbers(x []float64) *C.double {
	if len(x) == 0 {
		return nil
	}
	s.pins.Pin(&x[0])
	return (*C.double)(unsafe.Pointer(&x[0]))
}

func (s *session) integers(x []int32) *C.int32_t {
	if len(x) == 0 {
		return nil
	}
	s.pins.Pin(&x[0])
	return (*C.int32_t)(unsafe.Pointer(&x[0]))
}

// table makes the table of C for one call. That is cheap: C copies the codes of the factors only.
func (s *session) table(t *Table) (*C.bart_table, error) {
	if t == nil {
		return nil, errNil
	}
	if t.err != nil {
		return nil, t.err
	}
	rows, err := int32Of("the number of rows", t.numRows)
	if err != nil {
		return nil, err
	}
	table := C.bart_table_new(rows)
	if table == nil {
		return nil, s.check(C.BART_INVALID)
	}
	s.cleanups = append(s.cleanups, func() { C.bart_table_free(table) })
	for i := range t.columns {
		c := &t.columns[i]
		if err := s.column(table, c); err != nil {
			return nil, err
		}
	}
	return table, nil
}

func (s *session) column(table *C.bart_table, c *column) error {
	name := C.CString(c.name)
	defer C.free(unsafe.Pointer(name))
	if !c.isFactor {
		return s.check(C.bart_table_add_numbers(table, name, s.numbers(c.numbers)))
	}
	var first **C.char
	if len(c.levels) > 0 {
		levels := make([]*C.char, len(c.levels))
		for l, level := range c.levels {
			levels[l] = C.CString(level)
			defer C.free(unsafe.Pointer(levels[l]))
		}
		first = &levels[0]
	}
	return s.check(C.bart_table_add_factor(table, name, s.integers(c.codes), first, C.int32_t(len(c.levels))))
}

type progressState struct {
	ctx      context.Context
	function func(share float64) error
	err      error
	panicked bool
	value    any
}

// withProgress runs a call that reports its progress to a function of Go.
func (s *session) withProgress(function func(share float64) error, call func(progress C.bart_progress, user unsafe.Pointer) C.bart_status) error {
	if function == nil {
		return s.check(call(nil, nil))
	}
	state := &progressState{ctx: s.ctx, function: function}
	handle := cgo.NewHandle(state)
	defer handle.Delete()
	err := s.check(call(C.bart_go_progress(), unsafe.Pointer(&handle)))
	if state.panicked {
		panic(state.value)
	}
	if state.err != nil {
		return state.err
	}
	return err
}

func int32Of(name string, v int) (C.int32_t, error) {
	if v != int(int32(v)) {
		return 0, invalid("%s is out of range", name)
	}
	return C.int32_t(v), nil
}
