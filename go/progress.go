package bartmachine

import "C"

import (
	"runtime/cgo"
	"unsafe"
)

// bartGoProgress calls the progress function. No panic may go through C: it stops the engine, and goes on when the engine has returned.
//
//export bartGoProgress
func bartGoProgress(share C.double, user unsafe.Pointer) (stop C.int) {
	state := (*(*cgo.Handle)(user)).Value().(*progressState)
	defer func() {
		if value := recover(); value != nil {
			state.panicked, state.value, stop = true, value, 1
		}
	}()
	if state.err = state.function(float64(share)); state.err != nil {
		return 1
	}
	// the function may have canceled the context, or somebody else: stop now, not when the engine next looks at its flag (every 0.1 seconds)
	if state.err = state.ctx.Err(); state.err != nil {
		return 1
	}
	return 0
}
