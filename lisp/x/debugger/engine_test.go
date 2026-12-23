package debugger

import (
	"fmt"
	"sync"
	"testing"
	"time"

	"github.com/luthersystems/elps/elpsutil"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/lisplib"
	"github.com/luthersystems/elps/parser"
	"github.com/luthersystems/elps/parser/token"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// debugEventBackstop bounds how long a test will wait for a debug event that
// the engine is expected to emit. It is a backstop against a genuine hang -- a
// pause with no resume, a stopped event that never fires, a deadlock between
// the eval goroutine and the test -- and it is *not* a performance budget.
// Nothing in this file is timing the engine.
//
// The distinction is the whole point of #489. Every wait denominated in this
// constant blocks on the event itself: the stopped event the engine publishes
// to its callback, or the evaluation goroutine's result. Such a wait finishes
// the instant the event lands, so its duration is a property of the program
// under test rather than of how much CPU the machine felt like handing over.
// The constant is reached only when the event never arrives at all, which is a
// bug at any load.
//
// That is why it can be this large without weakening anything. The budgets it
// replaces (2s on `require.Eventually`, 2s and 5s on channel waits) were the
// opposite: they polled or raced a clock, so the machine's mood decided the
// verdict. Measured on a 4-core sandbox these waits complete in single-digit
// milliseconds idle; under 800 competing spinners, 15 Go-runtime hogs and 24
// concurrent copies of this package they blew past 2s repeatedly. Raising
// those numbers would only have moved the load at which the same thing
// happens -- see #443/#452 and #435/#447 for why this project does not do
// that.
//
// Sized so it cannot adjudicate: three orders of magnitude above the idle
// time-to-event, and comfortably inside the 10m default `go test -timeout`, so
// a real hang still reports here, by name, rather than as a binary-wide panic.
//
// TestEveryDebugEventWaitUsesTheBackstop pins this: no wait for a debug event
// in the debugger tree may be denominated in a bare duration literal.
const debugEventBackstop = 2 * time.Minute

type pauseSnapshot struct {
	env          *lisp.LEnv
	expr         *lisp.LVal
	topFrameName string
	stackDepth   int
}

// newTestEnv creates a minimal ELPS environment for testing.
func newTestEnv(t *testing.T, dbg *Engine) *lisp.LEnv {
	t.Helper()
	env := lisp.NewEnv(nil)
	env.Runtime.Reader = parser.NewReader()
	env.Runtime.Debugger = dbg
	rc := lisp.InitializeUserEnv(env)
	require.True(t, rc.IsNil(), "InitializeUserEnv failed: %v", rc)
	rc = lisplib.LoadLibrary(env)
	require.True(t, rc.IsNil(), "LoadLibrary failed: %v", rc)
	rc = env.InPackage(lisp.String(lisp.DefaultUserPackage))
	require.True(t, rc.IsNil(), "InPackage failed: %v", rc)
	return env
}

// pauseGate is a rendezvous between the test goroutine and the eval
// goroutine. Calling newPauseGate installs a `(debug-test-gate)` builtin in
// env; the program under test calls it, which parks the eval goroutine until
// the test calls release. That lets a test arm a pause while the program is
// provably mid-flight, instead of racing a short program with a sleep or a
// poll on EvalCount.
type pauseGate struct {
	entered     chan struct{}
	release     chan struct{}
	enteredOnce sync.Once
	releaseOnce sync.Once
}

// newPauseGate installs the gate builtin into env's current package.
func newPauseGate(t *testing.T, env *lisp.LEnv) *pauseGate {
	t.Helper()
	g := &pauseGate{
		entered: make(chan struct{}),
		release: make(chan struct{}),
	}
	// Never leave the eval goroutine parked if the test fails before it
	// reaches its own release call.
	t.Cleanup(g.Release)
	env.AddBuiltins(true, gateBuiltin(g))
	return g
}

// Release unparks the eval goroutine. Safe to call more than once.
func (g *pauseGate) Release() {
	g.releaseOnce.Do(func() { close(g.release) })
}

// WaitEntered blocks until the program reaches the gate.
func (g *pauseGate) WaitEntered(t *testing.T) {
	t.Helper()
	select {
	case <-g.entered:
	case <-time.After(debugEventBackstop):
		t.Fatalf("program never reached debug-test-gate within %v", debugEventBackstop)
	}
}

func (g *pauseGate) enter() {
	g.enteredOnce.Do(func() { close(g.entered) })
	<-g.release
}

// gateBuiltin exposes g to lisp as `(debug-test-gate)`.
func gateBuiltin(g *pauseGate) lisp.LBuiltinDef {
	return elpsutil.Function("debug-test-gate", lisp.Formals(),
		func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
			g.enter()
			return lisp.Nil()
		})
}

func snapshotPause(evt Event) pauseSnapshot {
	snapshot := pauseSnapshot{
		env:  evt.Env,
		expr: evt.Expr,
	}
	if evt.Env != nil {
		snapshot.stackDepth = len(evt.Env.Runtime.Stack.Frames)
		if snapshot.stackDepth > 0 {
			snapshot.topFrameName = evt.Env.Runtime.Stack.Frames[snapshot.stackDepth-1].Name
		}
	}
	return snapshot
}

func waitForStoppedEvent(t *testing.T, ch <-chan pauseSnapshot, message string) pauseSnapshot {
	t.Helper()

	select {
	case snapshot := <-ch:
		return snapshot
	case <-time.After(debugEventBackstop):
		t.Fatalf("%s (no stopped event in %v)", message, debugEventBackstop)
		return pauseSnapshot{}
	}
}

// stopWatch turns the engine's stopped events into a queue a test can block
// on. It is the generalisation of the `stoppedCh` idiom already used further
// down this file, and it is what every wait that used to poll IsPaused() now
// waits on -- see debugEventBackstop and #489.
type stopWatch struct {
	ch chan pauseSnapshot
}

// watchStops routes every EventStopped the engine emits onto w's queue,
// without displacing a callback the test installed for itself.
//
// The chained callback runs the test's own callback *first*, so a wait that
// returns from WaitStopped is guaranteed to see everything that callback
// wrote: the write happens-before the queue send, which happens-before the
// receive. Polling IsPaused() gave no such edge -- the engine publishes its
// paused state before invoking the callback, so a poll could win the race and
// then read pre-stop values. Engine.IsPaused documents this trap at length;
// the tests that used to fall into it no longer can.
//
// Must be called before evaluation starts, so no stop can be missed.
func watchStops(t *testing.T, e *Engine) *stopWatch {
	t.Helper()
	w := &stopWatch{ch: make(chan pauseSnapshot, 64)}
	e.mu.Lock()
	prev := e.onEvent
	e.mu.Unlock()
	e.SetEventCallback(func(evt Event) {
		if prev != nil {
			prev(evt)
		}
		if evt.Type != EventStopped {
			return
		}
		select {
		case w.ch <- snapshotPause(evt):
		default:
			// EventCallback runs on the eval goroutine and must not
			// block. The buffer is far deeper than any test here
			// needs, so a full queue means the test stopped
			// consuming; dropping is the only safe answer and the
			// waiting side reports the shortfall as a missing event.
		}
	})
	return w
}

// WaitStopped blocks until the engine reports its next stop.
func (w *stopWatch) WaitStopped(t *testing.T, message string) pauseSnapshot {
	t.Helper()
	return waitForStoppedEvent(t, w.ch, message)
}

// pair returns the snapshot's env and expr, for the call sites that used to
// read them back out of the engine with PausedState after a poll.
//
// Reading them from the event rather than from the engine is the stricter
// form: the snapshot is the state at the moment of that stop, so there is no
// window in which the test samples state belonging to a different pause, and
// no dependence on the engine still being parked when the read happens.
func (p pauseSnapshot) pair() (*lisp.LEnv, *lisp.LVal) {
	return p.env, p.expr
}

func TestEngine_IsEnabled(t *testing.T) {
	t.Parallel()
	e := New()
	assert.False(t, e.IsEnabled())

	e.Enable()
	assert.True(t, e.IsEnabled())

	e.Disable()
	assert.False(t, e.IsEnabled())
}

func TestEngine_BreakpointPauseAndResume(t *testing.T) {
	t.Parallel()
	var events []Event
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		mu.Lock()
		defer mu.Unlock()
		events = append(events, evt)
	}))
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Set a breakpoint — we'll use source name "test" with line 1.
	e.Breakpoints().Set("test", 1, "")

	// Eval in a goroutine since it will pause.
	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", "(+ 1 2)")
		resultCh <- res
	}()

	// Wait for the engine to pause (event callback fires).
	// Wait on the callback, not on IsPaused(). The engine publishes the
	// paused state before it invokes the event callback, so IsPaused() goes
	// true first and a read of callback-written state has no happens-before
	// with the write -- see the comment on Engine.IsPaused.
	w.WaitStopped(t, "engine did not pause")

	// Verify exactly one stopped event was sent.
	mu.Lock()
	assert.Len(t, events, 1)
	assert.Equal(t, EventStopped, events[0].Type)
	mu.Unlock()

	// Resume execution.
	e.Resume()

	// Wait for result.
	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 3, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_StepInto(t *testing.T) {
	t.Parallel()
	e := New(WithStopOnEntry(true))
	e.Enable()
	w := watchStops(t, e)
	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	// Multi-line program: step-into from line 1 should advance to line 2
	// (line-level granularity skips sub-expressions on the same line).
	go func() {
		res := env.LoadString("test", "(+ 1 2)\n(+ 3 4)")
		resultCh <- res
	}()

	// Should stop on entry.
	w.WaitStopped(t, "engine did not stop on entry")

	// Verify paused state has valid expression with source location.
	_, entryExpr := e.PausedState()
	require.NotNil(t, entryExpr, "paused expression should not be nil")
	require.True(t, hasSourceLoc(entryExpr), "paused expression should have source location")
	assert.Equal(t, 1, mustSourceLoc(entryExpr).Line, "should stop on entry at line 1")

	// Step into — should advance to line 2 (skipping sub-expressions on line 1).
	e.StepInto()
	_, stepExpr := w.WaitStopped(t, "step-into did not produce a stopped event").pair()
	require.NotNil(t, stepExpr, "paused expression after step should not be nil")
	require.True(t, hasSourceLoc(stepExpr), "paused expression after step should have source location")
	assert.Equal(t, 2, mustSourceLoc(stepExpr).Line, "step-into should advance to line 2")

	// Continue to finish.
	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
		assert.Equal(t, 7, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_StepInto_EntersFunction(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()
	w := watchStops(t, e)
	// Set breakpoint on line 4 (the call to inner inside outer).
	e.Breakpoints().Set("test", 4, "")
	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	// inner's body is on line 2. outer calls (inner 5) on line 4.
	go func() {
		res := env.LoadString("test",
			"(defun inner (x)\n"+ // line 1
				"  (+ x 100))\n"+ // line 2
				"(defun outer ()\n"+ // line 3
				"  (inner 5))\n"+ // line 4
				"(outer)") // line 5
		resultCh <- res
	}()

	// Hit breakpoint on line 4.
	w.WaitStopped(t, "engine did not pause")
	_, bpExpr := e.PausedState()
	require.NotNil(t, bpExpr)
	require.True(t, hasSourceLoc(bpExpr))
	assert.Equal(t, 4, mustSourceLoc(bpExpr).Line, "breakpoint should hit on line 4")

	// Clear breakpoint so it doesn't interfere with stepping.
	e.Breakpoints().Remove("test", 4)

	// Step into — should enter inner's body on line 2.
	e.StepInto()
	_, stepExpr := w.WaitStopped(t, "step-into did not produce a stopped event").pair()
	require.NotNil(t, stepExpr)
	require.True(t, hasSourceLoc(stepExpr))
	assert.Equal(t, 2, mustSourceLoc(stepExpr).Line,
		"step-into from line 4 should enter inner's body on line 2")

	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result")
		assert.Equal(t, 105, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_StepInto_InstructionGranularity(t *testing.T) {
	t.Parallel()
	e := New(WithStopOnEntry(true))
	e.Enable()
	w := watchStops(t, e)
	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	// Single-line expression: instruction granularity should pause on
	// each sub-expression within the same line.
	go func() {
		res := env.LoadString("test", "(+ 1 2)")
		resultCh <- res
	}()

	// Stop on entry at (+ 1 2).
	w.WaitStopped(t, "engine did not pause")
	_, entryExpr := e.PausedState()
	require.NotNil(t, entryExpr)
	assert.Equal(t, lisp.LSExpr, entryExpr.Type, "stop on entry at the s-expression")

	// Set instruction granularity and step — should pause on a sub-expression
	// on the same line (unlike default line-level which would skip to end).
	e.SetStepGranularity("instruction")
	e.StepInto()
	_, stepExpr := w.WaitStopped(t, "step-into did not produce a stopped event").pair()
	require.NotNil(t, stepExpr)
	require.True(t, hasSourceLoc(stepExpr))
	assert.Equal(t, 1, mustSourceLoc(stepExpr).Line, "instruction step pauses on same line")
	assert.NotEqual(t, lisp.LSExpr, stepExpr.Type,
		"instruction step should advance to a sub-expression (atom)")

	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 3, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_ExceptionBreakpoint(t *testing.T) {
	t.Parallel()
	var stopReason StopReason
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			mu.Lock()
			stopReason = evt.Reason
			mu.Unlock()
		}
	}))
	e.Enable()
	w := watchStops(t, e)
	e.Breakpoints().SetExceptionBreak(ExceptionBreakAll)

	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		// This triggers an error through env.ErrorCondition, which has the debugger hook.
		res := env.LoadString("test", `(error 'test-error "deliberate error")`)
		resultCh <- res
	}()

	// Should pause on the error.
	// Wait on the callback, not on IsPaused(). The engine publishes the
	// paused state before it invokes the event callback, so IsPaused() goes
	// true first and a read of callback-written state has no happens-before
	// with the write -- see the comment on Engine.IsPaused.
	w.WaitStopped(t, "engine did not pause on exception")

	// Verify stop reason is exception.
	mu.Lock()
	assert.Equal(t, StopException, stopReason, "expected exception stop reason")
	mu.Unlock()

	// Resume to let the error propagate.
	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LError, res.Type)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_Disconnect(t *testing.T) {
	t.Parallel()
	e := New(WithStopOnEntry(true))
	e.Enable()
	w := watchStops(t, e)
	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", "(+ 1 2)")
		resultCh <- res
	}()

	w.WaitStopped(t, "engine did not pause")

	// Disconnect should resume and disable.
	e.Disconnect()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 3, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout after disconnect")
	}

	assert.False(t, e.IsEnabled())
}

func TestEngine_DisabledHooksAreSkipped(t *testing.T) {
	t.Parallel()
	e := New()
	// NOT enabled — hooks should all be no-ops.

	env := newTestEnv(t, e)

	// This should run without any debugging interference.
	res := env.LoadString("test", "(+ 1 2)")
	assert.Equal(t, lisp.LInt, res.Type)
	assert.Equal(t, 3, res.Int)
}

func TestEngine_ConditionalBreakpoint(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()

	env := newTestEnv(t, e)

	// Set a breakpoint with a condition that evaluates to false.
	e.Breakpoints().Set("test", 1, "false")

	// Should NOT pause because condition is false.
	res := env.LoadString("test", "(+ 1 2)")
	assert.Equal(t, lisp.LInt, res.Type)
	assert.Equal(t, 3, res.Int)
}

func TestEngine_ConditionalBreakpoint_True(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Set a breakpoint with a condition that evaluates to true.
	e.Breakpoints().Set("test", 1, "true")

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", "(+ 1 2)")
		resultCh <- res
	}()

	w.WaitStopped(t, "engine did not pause on true condition")

	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 3, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout")
	}
}

func TestEngine_ConditionalBreakpoint_RuntimeVariable(t *testing.T) {
	t.Parallel()
	// Verify that a conditional breakpoint can reference runtime-bound variables.
	// The condition (> n 2) should only fire when n > 2 during recursion.
	var hitCount int
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped && evt.Reason == StopBreakpoint {
			mu.Lock()
			hitCount++
			mu.Unlock()
		}
	}))
	e.Enable()

	env := newTestEnv(t, e)

	// Recursive countdown from 4. Breakpoint on line 4 with condition (> n 2).
	// Line 4 executes 4 times (n=4,3,2,1). Condition (> n 2) is true for n=4,3 only.
	program := "(defun countdown (n)\n" +
		"  (if (<= n 0)\n" +
		"    0\n" +
		"    (countdown (- n 1))))\n" +
		"(countdown 4)"
	e.Breakpoints().Set("test", 4, "(> n 2)")

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Keep resuming until program finishes.
	resumeDone := make(chan struct{})
	go func() {
		ticker := time.NewTicker(10 * time.Millisecond)
		defer ticker.Stop()
		for {
			select {
			case <-resumeDone:
				return
			case <-ticker.C:
				if e.IsPaused() {
					e.Resume()
				}
			}
		}
	}()

	select {
	case res := <-resultCh:
		close(resumeDone)
		assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
	case <-time.After(debugEventBackstop):
		close(resumeDone)
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout waiting for eval result")
	}

	mu.Lock()
	assert.Equal(t, 2, hitCount,
		"breakpoint with condition (> n 2) should fire exactly twice (n=4 and n=3)")
	mu.Unlock()
}

func TestEngine_StepOver(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()
	w := watchStops(t, e)
	env := newTestEnv(t, e)

	// Program with nested function calls. Breakpoint inside outer function body.
	// Step-over should stay at the same stack depth, not enter inner function.
	program := "(defun inner (x) (+ x 100))\n" +
		"(defun outer (n)\n" +
		"  (inner n)\n" + // line 3: breakpoint here
		"  (+ n 1))\n" + // line 4: step-over should reach here
		"(outer 5)"
	e.Breakpoints().Set("test", 3, "")

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Wait for breakpoint inside outer (line 3).
	w.WaitStopped(t, "engine did not pause at breakpoint")

	pausedEnv, expr := e.PausedState()
	require.NotNil(t, expr)
	require.True(t, hasSourceLoc(expr))
	assert.Equal(t, 3, mustSourceLoc(expr).Line, "should pause on line 3")
	outerDepth := len(pausedEnv.Runtime.Stack.Frames)

	// Clear breakpoints so they don't re-fire.
	e.Breakpoints().ClearFile("test")

	// Step over (inner n) — should NOT enter inner's body.
	// Keep stepping over until we land on a different line at the same depth.
	e.StepOver()

	var lastExpr *lisp.LVal
	for range 20 {
		pausedEnv, lastExpr = w.WaitStopped(t, "step-over did not produce a stopped event").pair()
		require.NotNil(t, lastExpr)

		// Verify depth never went deeper than where we started (did NOT enter inner).
		currentDepth := len(pausedEnv.Runtime.Stack.Frames)
		assert.LessOrEqual(t, currentDepth, outerDepth,
			"step-over should not increase stack depth (entered nested function)")

		// If we've reached line 4, the step-over worked correctly.
		if loc, ok := lastExpr.Source(); ok && loc.Line == 4 {
			break
		}

		// Keep stepping over sub-expressions on line 3.
		e.StepOver()
	}

	require.True(t, hasSourceLoc(lastExpr))
	assert.Equal(t, 4, mustSourceLoc(lastExpr).Line,
		"step-over should eventually reach line 4 without entering inner")

	// Resume to finish.
	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
		assert.Equal(t, 6, res.Int)
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_StepOut(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()
	w := watchStops(t, e)
	env := newTestEnv(t, e)

	// Multi-line program: breakpoint inside function body (line 2),
	// step-out should return to caller scope. Need a top-level expression
	// AFTER (f 10) so step-out has somewhere to land.
	program := "(defun f (x)\n  (+ x 1))\n(f 10)\n(+ 1 1)"
	e.Breakpoints().Set("test", 2, "")

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Wait for breakpoint hit inside f's body (line 2).
	w.WaitStopped(t, "engine did not pause at breakpoint")

	pausedEnv, expr := e.PausedState()
	require.NotNil(t, expr)
	require.True(t, hasSourceLoc(expr))
	assert.Equal(t, 2, mustSourceLoc(expr).Line, "should be paused inside function body on line 2")

	// Record stack depth inside function.
	insideDepth := len(pausedEnv.Runtime.Stack.Frames)
	require.Positive(t, insideDepth, "should have stack frames inside function call")

	// Clear breakpoints and step out — should return to caller.
	e.Breakpoints().ClearFile("test")
	e.StepOut()
	pausedEnv, expr = w.WaitStopped(t, "step-out did not produce a stopped event").pair()
	require.NotNil(t, expr)
	outsideDepth := len(pausedEnv.Runtime.Stack.Frames)
	assert.Less(t, outsideDepth, insideDepth,
		"step-out should decrease stack depth (inside=%d, outside=%d)", insideDepth, outsideDepth)

	// Resume to finish.
	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
		assert.Equal(t, 2, res.Int)
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_ConditionalBreakpoint_ErrorInCondition(t *testing.T) {
	t.Parallel()
	// Regression: a conditional breakpoint whose condition errors should NOT
	// deadlock. The re-entrancy guard should prevent OnError from re-entering
	// the breakpoint check. The condition errors → treated as "not met" → no pause.
	e := New()
	e.Enable()
	e.Breakpoints().SetExceptionBreak(ExceptionBreakAll)
	// Use unbound symbol as condition — this produces an error through env.Errorf.
	e.Breakpoints().Set("test", 1, "undefined-sym-xyz")

	env := newTestEnv(t, e)

	// Run in a goroutine to avoid hanging if the re-entrancy guard fails.
	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", "(+ 1 2)")
		resultCh <- res
	}()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
		assert.Equal(t, 3, res.Int)
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("re-entrancy guard failed: engine deadlocked on error in condition")
	}
}

func TestEngine_BreakpointInLoop(t *testing.T) {
	t.Parallel()
	// Verify that the lastContinuedKey suppression doesn't prevent a
	// breakpoint from re-firing on subsequent recursive iterations.
	// We use recursion because each recursive call evaluates the function body
	// starting at a different line than the breakpoint, which clears
	// lastContinuedKey between hits.
	var hitCount int
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped && evt.Reason == StopBreakpoint {
			mu.Lock()
			hitCount++
			mu.Unlock()
		}
	}))
	e.Enable()

	env := newTestEnv(t, e)

	// Multi-line recursive program.
	// Line 1: defun
	// Line 2: if test
	// Line 3: base case
	// Line 4: recursive call (breakpoint here)
	// Line 5: initial call
	program := "(defun loop-fn (n total)\n" +
		"  (if (<= n 0)\n" +
		"    total\n" +
		"    (loop-fn (- n 1) (+ total 1))))\n" +
		"(loop-fn 3 0)"
	// Breakpoint on line 4 — the recursive call. Each recursion re-enters
	// the function body at line 2, clearing lastContinuedKey before line 4
	// is reached again.
	e.Breakpoints().Set("test", 4, "")

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Keep resuming until the program finishes.
	resumeDone := make(chan struct{})
	go func() {
		ticker := time.NewTicker(10 * time.Millisecond)
		defer ticker.Stop()
		for {
			select {
			case <-resumeDone:
				return
			case <-ticker.C:
				if e.IsPaused() {
					e.Resume()
				}
			}
		}
	}()

	select {
	case <-resultCh:
		close(resumeDone)
	case <-time.After(debugEventBackstop):
		close(resumeDone)
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout waiting for eval result")
	}

	mu.Lock()
	count := hitCount
	mu.Unlock()
	assert.Equal(t, 3, count, "breakpoint should fire exactly 3 times (once per recursive call where n > 0)")
}

func TestEngine_BreakpointSuppressedDuringStep(t *testing.T) {
	t.Parallel()
	// Verify that stepping (step-in) from a breakpoint suppresses the
	// breakpoint on the same line, so the debugger doesn't appear stuck.
	// With line-level granularity, sub-expressions on the same line are
	// skipped by the stepper, but breakpoints could still re-trigger
	// without lastContinuedKey suppression.
	var stops []StopReason
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			mu.Lock()
			stops = append(stops, evt.Reason)
			mu.Unlock()
		}
	}))
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Multi-expression program. Breakpoint on line 1.
	// Line 1: (+ 1 2)
	// Line 2: (+ 3 4)
	program := "(+ 1 2)\n(+ 3 4)"
	e.Breakpoints().Set("test", 1, "")

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Wait for the breakpoint to hit.
	w.WaitStopped(t, "engine did not pause")

	// Step-in with default (line-level) granularity from the breakpoint.
	// The stepper skips same-line sub-expressions, but the breakpoint on
	// line 1 must not re-fire for those sub-expressions. With the fix,
	// lastContinuedKey is set for all resume actions (not just continue),
	// suppressing the breakpoint.
	e.StepInto()

	// The first stop was consumed above, so this is the second one. Counting
	// stops off the queue is exact where `len(stops) >= 2` was a poll: it
	// cannot conclude early and it cannot time out because the machine was
	// busy.
	w.WaitStopped(t, "expected a second stop after stepping")

	mu.Lock()
	stopsCopy := make([]StopReason, len(stops))
	copy(stopsCopy, stops)
	mu.Unlock()

	// First stop should be breakpoint, second should be step (not another breakpoint).
	require.GreaterOrEqual(t, len(stopsCopy), 2, "expected at least 2 stops")
	assert.Equal(t, StopBreakpoint, stopsCopy[0], "first stop should be breakpoint")
	assert.Equal(t, StopStep, stopsCopy[1], "second stop should be step, not breakpoint")

	// Clean up.
	e.Resume()
	select {
	case <-resultCh:
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout")
	}
}

func TestEngine_PausedState(t *testing.T) {
	t.Parallel()
	e := New(WithStopOnEntry(true))
	e.Enable()
	w := watchStops(t, e)
	env := newTestEnv(t, e)

	// Before pausing, PausedState should return nil.
	pEnv, pExpr := e.PausedState()
	assert.Nil(t, pEnv)
	assert.Nil(t, pExpr)

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", "(+ 1 2)")
		resultCh <- res
	}()

	w.WaitStopped(t, "engine did not pause")

	// While paused, PausedState should return non-nil values with source info.
	pEnv, pExpr = e.PausedState()
	assert.NotNil(t, pEnv, "expected non-nil env while paused")
	require.NotNil(t, pExpr, "expected non-nil expr while paused")
	require.True(t, hasSourceLoc(pExpr), "expected source location on paused expr")
	assert.Equal(t, "test", mustSourceLoc(pExpr).File, "expected paused expr from test source")

	e.Resume()

	select {
	case <-resultCh:
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout")
	}

	// After resume, PausedState should return nil again.
	pEnv, pExpr = e.PausedState()
	assert.Nil(t, pEnv)
	assert.Nil(t, pExpr)
}

func TestEngine_OnFunEntryReturn(t *testing.T) {
	t.Parallel()
	// OnFunEntry and OnFunReturn are currently no-ops but must not interfere
	// with program execution when the debugger is enabled.
	e := New()
	e.Enable()
	env := newTestEnv(t, e)

	// Run a program with function calls — the interpreter calls OnFunEntry/OnFunReturn.
	res := env.LoadString("test", `(defun add (a b) (+ a b)) (add 10 20)`)
	assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
	assert.Equal(t, 30, res.Int)
}

func TestEngine_SetEventCallback(t *testing.T) {
	t.Parallel()
	var called bool
	var mu sync.Mutex

	e := New(WithStopOnEntry(true))
	e.Enable()

	// Replace the callback after construction.
	e.SetEventCallback(func(evt Event) {
		mu.Lock()
		defer mu.Unlock()
		called = true
	})

	// Watch after the replacement, so the watcher chains onto the callback
	// under test rather than onto the one it replaced.
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", "(+ 1 2)")
		resultCh <- res
	}()

	// Wait on the callback, not on IsPaused(). The engine publishes the
	// paused state before it invokes the event callback, so IsPaused() goes
	// true first and a read of callback-written state has no happens-before
	// with the write -- see the comment on Engine.IsPaused. watchStops runs
	// the callback under test before it publishes, so returning from here
	// establishes that edge instead of hoping a poll lands on the right side
	// of it.
	w.WaitStopped(t, "replacement callback should have fired")

	mu.Lock()
	assert.True(t, called, "replacement callback should have fired")
	mu.Unlock()

	e.Resume()

	select {
	case <-resultCh:
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout")
	}
}

func TestEngine_ReadyCh(t *testing.T) {
	t.Parallel()
	e := New()

	// ReadyCh should not be closed before SignalReady.
	select {
	case <-e.ReadyCh():
		t.Fatal("ReadyCh should not be closed before SignalReady")
	default:
		// expected
	}

	// Signal ready.
	e.SignalReady()

	// ReadyCh should now be closed.
	select {
	case <-e.ReadyCh():
		// expected
	case <-time.After(debugEventBackstop):
		t.Fatal("ReadyCh should be closed after SignalReady")
	}

	// Calling SignalReady again should not panic.
	e.SignalReady()
}

func TestEngine_ReadyCh_WithTimeout(t *testing.T) {
	t.Parallel()
	e := New()

	// Simulate waiting with a timeout — should timeout since we don't signal.
	timer := time.NewTimer(50 * time.Millisecond)
	defer timer.Stop()

	select {
	case <-e.ReadyCh():
		t.Fatal("ReadyCh should not have been ready")
	case <-timer.C:
		// expected: timed out waiting
	}

	// Now signal ready after a short delay.
	go func() {
		time.Sleep(20 * time.Millisecond)
		e.SignalReady()
	}()

	select {
	case <-e.ReadyCh():
		// expected
	case <-time.After(debugEventBackstop):
		t.Fatal("ReadyCh should have been closed after SignalReady")
	}
}

func TestEngine_RequestPause(t *testing.T) {
	t.Parallel()
	var stopReason StopReason
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			mu.Lock()
			stopReason = evt.Reason
			mu.Unlock()
		}
	}))
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)
	gate := newPauseGate(t, env)

	// The program must actually run to completion, otherwise the assertions
	// below say nothing about pausing a live program.
	//
	// Keep the countdown small. Attaching a debugger disables tail-call
	// optimisation globally (see lisp/env.go), so every turn of this loop
	// costs a physical stack frame and anything past ~25k aborts with
	// "physical stack height exceeded maximum". The historical (countdown
	// 100000) never counted down at all: it burned ~1.5s hitting the frame
	// cap and returned an error the test discarded.
	//
	// Correctness does not rest on the program being slow. debug-test-gate
	// parks the eval goroutine until this test releases it, so the pause is
	// armed while the program is provably mid-flight.
	program := "(defun countdown (n)\n" +
		"  (if (<= n 0)\n" +
		"    0\n" +
		"    (countdown (- n 1))))\n" +
		"(debug-test-gate)\n" +
		"(countdown 200)"

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Arm the pause while the program is parked at the gate, then let it run.
	gate.WaitEntered(t)
	e.RequestPause()
	gate.Release()

	// The engine should pause. One wait, not two.
	//
	// WaitIfPaused publishes pausedEnv (what IsPaused reads) BEFORE it
	// invokes the event callback, so the reason lagged the paused flag and
	// the old code needed a second poll to catch up with it. The watcher
	// publishes only after the callback has returned, so arriving here
	// already means stopReason is written and visible.
	w.WaitStopped(t, "engine did not pause after RequestPause")

	mu.Lock()
	assert.Equal(t, StopPause, stopReason, "expected pause stop reason")
	mu.Unlock()

	// Resume to let the program finish. A pause request is one-shot — it is
	// consumed in WaitIfPaused and the stepper is reset on continue — so a
	// single Resume is enough.
	e.Resume()

	select {
	case res := <-resultCh:
		// Assert the program ran to completion. Without this the test
		// passes just as happily when the program dies at the physical
		// frame cap, which is exactly how (countdown 100000) went
		// unnoticed for the life of this test.
		require.Equal(t, lisp.LInt, res.Type, "program did not run to completion: %v", res)
		assert.Equal(t, 0, res.Int, "countdown should reach zero")
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_FunctionBreakpoint(t *testing.T) {
	t.Parallel()
	var stopReason StopReason
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			mu.Lock()
			stopReason = evt.Reason
			mu.Unlock()
		}
	}))
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Set a function breakpoint on "add".
	e.SetFunctionBreakpoints([]string{"add"})

	program := `(defun add (a b) (+ a b)) (add 10 20)`

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Should pause when "add" is entered.
	// Wait on the callback, not on IsPaused(). The engine publishes the
	// paused state before it invokes the event callback, so IsPaused() goes
	// true first and a read of callback-written state has no happens-before
	// with the write -- see the comment on Engine.IsPaused.
	w.WaitStopped(t, "engine did not pause on function breakpoint")

	// Verify stop reason is "function breakpoint".
	mu.Lock()
	assert.Equal(t, StopFunctionBreakpoint, stopReason)
	mu.Unlock()

	// Resume to let the program finish.
	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
		assert.Equal(t, 30, res.Int)
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_FunctionBreakpoint_QualifiedName(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Set a function breakpoint on a qualified name "user:myfn".
	e.SetFunctionBreakpoints([]string{"user:myfn"})

	program := `(defun myfn (x) (+ x 1)) (myfn 5)`

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Should pause when "myfn" is entered (matched via qualified name).
	// Wait on the callback, not on IsPaused(). The engine publishes the
	// paused state before it invokes the event callback, so IsPaused() goes
	// true first and a read of callback-written state has no happens-before
	// with the write -- see the comment on Engine.IsPaused.
	w.WaitStopped(t, "engine did not pause on qualified function breakpoint")

	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 6, res.Int)
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout")
	}
}

func TestEngine_FunctionBreakpoint_NoMatch(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()

	env := newTestEnv(t, e)

	// Set a function breakpoint on a name that doesn't exist in the program.
	e.SetFunctionBreakpoints([]string{"nonexistent"})

	// Should run without pausing.
	res := env.LoadString("test", `(defun add (a b) (+ a b)) (add 10 20)`)
	assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
	assert.Equal(t, 30, res.Int)
}

func TestEngine_SourceRoot(t *testing.T) {
	t.Parallel()
	e := New(WithSourceRoot("/my/project/dir"))
	assert.Equal(t, "/my/project/dir", e.SourceRoot())

	e2 := New()
	assert.Empty(t, e2.SourceRoot())
}

func TestEngine_NotifyExit(t *testing.T) {
	t.Parallel()
	var events []Event
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		mu.Lock()
		defer mu.Unlock()
		events = append(events, evt)
	}))

	// Call NotifyExit and verify the event is fired.
	e.NotifyExit(42)

	mu.Lock()
	require.Len(t, events, 1, "expected exactly one event")
	assert.Equal(t, EventExited, events[0].Type)
	assert.Equal(t, 42, events[0].ExitCode)
	mu.Unlock()

	// Calling with exit code 0 should also work.
	e.NotifyExit(0)

	mu.Lock()
	require.Len(t, events, 2)
	assert.Equal(t, EventExited, events[1].Type)
	assert.Equal(t, 0, events[1].ExitCode)
	mu.Unlock()
}

func TestEngine_HitCountBreakpoint(t *testing.T) {
	t.Parallel()
	var stopCount int
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped && evt.Reason == StopBreakpoint {
			mu.Lock()
			stopCount++
			mu.Unlock()
		}
	}))
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Recursive countdown from 5. Set a hit count breakpoint that fires on hit ==3.
	program := "(defun countdown (n)\n" +
		"  (if (<= n 0)\n" +
		"    0\n" +
		"    (countdown (- n 1))))\n" +
		"(countdown 5)"
	e.Breakpoints().SetForFileSpecs("test", []BreakpointSpec{
		{Line: 4, HitCondition: "==3"},
	})

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Should pause exactly once (on the 3rd hit).
	w.WaitStopped(t, "engine did not pause on hit count")
	e.Resume()

	// Keep resuming any additional hits.
	resumeDone := make(chan struct{})
	go func() {
		ticker := time.NewTicker(10 * time.Millisecond)
		defer ticker.Stop()
		for {
			select {
			case <-resumeDone:
				return
			case <-ticker.C:
				if e.IsPaused() {
					e.Resume()
				}
			}
		}
	}()

	select {
	case <-resultCh:
		close(resumeDone)
	case <-time.After(debugEventBackstop):
		close(resumeDone)
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout")
	}

	// Hit count ==3 fires only once.
	mu.Lock()
	assert.Equal(t, 1, stopCount, "breakpoint should fire exactly once for ==3")
	mu.Unlock()
}

func TestEngine_LogPoint(t *testing.T) {
	t.Parallel()
	var outputs []string
	var stopCount int
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		mu.Lock()
		defer mu.Unlock()
		switch evt.Type {
		case EventOutput:
			outputs = append(outputs, evt.Output)
		case EventStopped:
			stopCount++
		case EventContinued, EventExited:
			// Not counted by this test.
		}
	}))
	e.Enable()

	env := newTestEnv(t, e)

	// Simple program with a breakpoint that has a log message.
	program := "(defun add (a b)\n  (+ a b))\n(add 3 4)"
	e.Breakpoints().SetForFileSpecs("test", []BreakpointSpec{
		{Line: 2, LogMessage: "adding {a} + {b}"},
	})

	res := env.LoadString("test", program)
	assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
	assert.Equal(t, 7, res.Int)

	mu.Lock()
	defer mu.Unlock()
	// Log point should have emitted output but NOT paused.
	assert.Equal(t, 0, stopCount, "log point should not pause")
	require.Len(t, outputs, 1, "expected exactly one log point output")
	assert.Equal(t, "adding 3 + 4", outputs[0])
}

func TestEngine_LogPoint_WithHitCondition(t *testing.T) {
	t.Parallel()
	var outputs []string
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		mu.Lock()
		defer mu.Unlock()
		if evt.Type == EventOutput {
			outputs = append(outputs, evt.Output)
		}
	}))
	e.Enable()

	env := newTestEnv(t, e)

	// Recursive countdown from 4. Log point with hit condition ==2.
	// The recursive call on line 4 executes 4 times (n=4,3,2,1).
	// With hit condition ==2, only the 2nd hit should emit output.
	program := "(defun countdown (n)\n" +
		"  (if (<= n 0)\n" +
		"    0\n" +
		"    (countdown (- n 1))))\n" +
		"(countdown 4)"
	e.Breakpoints().SetForFileSpecs("test", []BreakpointSpec{
		{Line: 4, HitCondition: "==2", LogMessage: "hit at n={n}"},
	})

	res := env.LoadString("test", program)
	assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)

	mu.Lock()
	defer mu.Unlock()
	require.Len(t, outputs, 1, "log point should emit exactly once for ==2")
	// Line 4 has multiple sub-expressions (e.g. (countdown (- n 1)), (- n 1)),
	// each triggering a separate hit count increment. The 2nd match happens
	// during the first recursive call (n=4).
	assert.Equal(t, "hit at n=4", outputs[0])
}

func TestEngine_EvalInContextWhilePaused(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Set a breakpoint on line 4 (the recursive branch of factorial).
	e.Breakpoints().Set("test", 4, "")

	program := "(defun factorial (n)\n" +
		"  (if (<= n 1)\n" +
		"    1\n" +
		"    (* n (factorial (- n 1)))))\n" +
		"(factorial 5)"

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Wait for the engine to pause at the breakpoint.
	w.WaitStopped(t, "engine did not pause at breakpoint")

	// Evaluate an expression while paused. This previously deadlocked
	// because OnEval would fire during evaluation and call WaitIfPaused.
	pausedEnv, _ := e.PausedState()
	require.NotNil(t, pausedEnv, "paused env should not be nil")

	result := e.EvalInContext(pausedEnv, "(+ 1 2)")
	require.NotNil(t, result)
	assert.Equal(t, lisp.LInt, result.Type, "expected int result from eval, got %v (type %s)", result, result.Type)
	assert.Equal(t, 3, result.Int)

	// Evaluate with a variable from the paused scope.
	result = e.EvalInContext(pausedEnv, "n")
	require.NotNil(t, result)
	assert.Equal(t, lisp.LInt, result.Type, "expected int for 'n', got %v (type %s)", result, result.Type)

	// Resume and service remaining breakpoint hits.
	e.Resume()
	res := w.resumeUntilResult(t, e, resultCh)
	assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
	assert.Equal(t, 120, res.Int)
}

func TestInspectFunctionLocals(t *testing.T) {
	t.Parallel()
	var capturedEnv *lisp.LEnv
	var mu sync.Mutex

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			mu.Lock()
			capturedEnv = evt.Env
			mu.Unlock()
		}
	}))
	e.Enable()
	w := watchStops(t, e)

	env := newTestEnv(t, e)

	// Set a breakpoint inside the if form.
	e.Breakpoints().Set("test", 4, "")

	program := "(defun factorial (n)\n" +
		"  (if (<= n 1)\n" +
		"    1\n" +
		"    (* n (factorial (- n 1)))))\n" +
		"(factorial 5)"

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Wait on the callback, not on IsPaused(). The engine publishes the
	// paused state before it invokes the event callback, so IsPaused() goes
	// true first and a read of callback-written state has no happens-before
	// with the write -- see the comment on Engine.IsPaused.
	w.WaitStopped(t, "engine did not pause")

	mu.Lock()
	testEnv := capturedEnv
	mu.Unlock()
	require.NotNil(t, testEnv)

	// InspectLocals on the immediate env may be empty (paused at sub-expression).
	// InspectFunctionLocals should find 'n' from the enclosing function scope.
	funcLocals := InspectFunctionLocals(testEnv)
	var names []string
	for _, b := range funcLocals {
		names = append(names, b.Name)
	}
	assert.Contains(t, names, "n",
		"InspectFunctionLocals should find 'n' from enclosing function scope, got: %v", names)

	// Resume and service remaining breakpoint hits.
	e.Resume()
	w.resumeUntilResult(t, e, resultCh)
}

// resumeUntilResult services every further stop until the evaluation
// goroutine delivers the program's result, and returns it.
//
// The loop this replaces asked "did another pause turn up within 500ms?" and
// read silence as "no more pauses". That is a wall clock deciding a
// control-flow question: on a loaded machine the next stop arrives late, the
// loop exits with the program still parked at a breakpoint, and the wait for
// the result then fails with a misleading message.
//
// There is no clock in this loop. "Stopped again" and "finished" are both
// events, and racing them is the only clock-free way to tell them apart.
func (w *stopWatch) resumeUntilResult(t *testing.T, e *Engine, resultCh <-chan *lisp.LVal) *lisp.LVal {
	t.Helper()
	for {
		select {
		case res := <-resultCh:
			return res
		case <-w.ch:
			e.Resume()
		case <-time.After(debugEventBackstop):
			t.Fatalf("program neither stopped again nor finished in %v", debugEventBackstop)
			return nil
		}
	}
}

func TestEngine_RegisterFormatter(t *testing.T) {
	t.Parallel()

	type TestStruct struct{ Value int }
	typeName := fmt.Sprintf("%T", TestStruct{})

	e := New()

	// No formatter registered — FormatNative returns empty string.
	assert.Empty(t, e.FormatNative(TestStruct{Value: 42}))
	assert.Nil(t, e.NativeChildren(TestStruct{Value: 42}))

	// Register a formatter.
	e.RegisterFormatter(typeName, FormatterFunc(func(v any) string {
		s, ok := v.(TestStruct)
		if !ok {
			return ""
		}
		return fmt.Sprintf("TestStruct(%d)", s.Value)
	}))

	assert.Equal(t, "TestStruct(42)", e.FormatNative(TestStruct{Value: 42}))
	assert.Nil(t, e.NativeChildren(TestStruct{Value: 42}),
		"FormatterFunc should return nil children")

	// nil value returns empty.
	assert.Empty(t, e.FormatNative(nil))
	assert.Nil(t, e.NativeChildren(nil))
}

func TestEngine_WithFormatters(t *testing.T) {
	t.Parallel()

	type MyType struct{}
	typeName := fmt.Sprintf("%T", MyType{})

	e := New(WithFormatters(map[string]VariableFormatter{
		typeName: FormatterFunc(func(v any) string { return "custom" }),
	}))

	assert.Equal(t, "custom", e.FormatNative(MyType{}))
}

func TestEngine_NativeChildren_WithChildren(t *testing.T) {
	t.Parallel()

	typeName := fmt.Sprintf("%T", Container{})

	formatter := &testFormatterWithChildren{}
	e := New(WithFormatters(map[string]VariableFormatter{
		typeName: formatter,
	}))

	c := Container{Items: []string{"a", "b"}}
	children := e.NativeChildren(c)
	require.Len(t, children, 2)
	assert.Equal(t, "Items[0]", children[0].Name)
	assert.Equal(t, "a", children[0].Value.Str)
	assert.Equal(t, "Items[1]", children[1].Name)
	assert.Equal(t, "b", children[1].Value.Str)
}

// Container is a test type for TestEngine_NativeChildren_WithChildren.
type Container struct{ Items []string }

type testFormatterWithChildren struct{}

func (f *testFormatterWithChildren) FormatValue(v any) string {
	c, ok := v.(Container)
	if !ok {
		return "<container>"
	}
	return fmt.Sprintf("<container len=%d>", len(c.Items))
}

func (f *testFormatterWithChildren) Children(v any) []NativeChild {
	c, ok := v.(Container)
	if !ok {
		return nil
	}
	children := make([]NativeChild, len(c.Items))
	for i, item := range c.Items {
		children[i] = NativeChild{
			Name:  fmt.Sprintf("Items[%d]", i),
			Value: lisp.String(item),
		}
	}
	return children
}

func TestEngine_SourceRefRegistry(t *testing.T) {
	t.Parallel()
	e := New()

	// No refs initially.
	_, ok := e.GetSourceRef(1)
	assert.False(t, ok, "should not find non-existent ref")

	// Allocate a ref.
	ref1 := e.AllocSourceRef("test.lisp", "(+ 1 2)")
	assert.Positive(t, ref1)

	content, ok := e.GetSourceRef(ref1)
	assert.True(t, ok)
	assert.Equal(t, "(+ 1 2)", content)

	// Allocate another ref — IDs should be unique.
	ref2 := e.AllocSourceRef("other.lisp", "(defun f () nil)")
	assert.NotEqual(t, ref1, ref2)

	content2, ok := e.GetSourceRef(ref2)
	assert.True(t, ok)
	assert.Equal(t, "(defun f () nil)", content2)

	// First ref still accessible.
	content1, ok := e.GetSourceRef(ref1)
	assert.True(t, ok)
	assert.Equal(t, "(+ 1 2)", content1)
}

func TestEngine_StepOutTailPosition(t *testing.T) {
	t.Parallel()
	stoppedCh := make(chan pauseSnapshot, 8)
	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			stoppedCh <- snapshotPause(evt)
		}
	}))
	e.Enable()
	env := newTestEnv(t, e)

	// All calls are in tail position: outer → middle → inner.
	// Step-out from inner should pause at the call site in middle.
	program := "(defun inner (x)\n" + //  1
		"  (+ x 100))\n" + //  2
		"(defun middle (x)\n" + //  3
		"  (inner (* x 2)))\n" + //  4
		"(defun outer ()\n" + //  5
		"  (middle 5))\n" + //  6
		"(outer)\n" //  7

	// Set a breakpoint inside inner (line 2).
	e.Breakpoints().Set("test", 2, "")

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test", program)
		resultCh <- res
	}()

	// Wait for breakpoint inside inner.
	firstStop := waitForStoppedEvent(t, stoppedCh, "engine did not pause at breakpoint")
	expr := firstStop.expr
	require.NotNil(t, expr)
	require.True(t, hasSourceLoc(expr))
	assert.Equal(t, 2, mustSourceLoc(expr).Line, "should pause on line 2")
	innerDepth := firstStop.stackDepth

	// Clear breakpoints and step out.
	e.Breakpoints().ClearFile("test")
	e.StepOut()

	// Should pause at the call site (NOT run to completion).
	secondStop := waitForStoppedEvent(t, stoppedCh, "step-out did not produce a stopped event")
	expr = secondStop.expr
	require.NotNil(t, expr)
	require.True(t, hasSourceLoc(expr), "paused expression should have source location")
	assert.Equal(t, "test", mustSourceLoc(expr).File)
	assert.NotEqual(t, 2, mustSourceLoc(expr).Line,
		"should NOT still be on inner's body line after step-out")
	outsideDepth := secondStop.stackDepth
	assert.Less(t, outsideDepth, innerDepth,
		"step-out should decrease stack depth (inner=%d, outside=%d)", innerDepth, outsideDepth)

	// Resume to finish.
	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result, got %v", res)
		assert.Equal(t, 110, res.Int) // inner(5*2) = 10+100 = 110
	case <-time.After(debugEventBackstop):
		if e.IsPaused() {
			e.Resume()
		}
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_StepOutSafetyNet(t *testing.T) {
	t.Parallel()
	e := New()
	e.Enable()
	env := newTestEnv(t, e)

	// Simulate the safety net path: stepOutReturned is set (by OnFunReturn)
	// but AfterFunCall did not consume it (e.g., the call-site expression
	// had no source location). The next OnEval should catch it.
	e.stepper.SetStepOut(3)
	e.stepOutReturned = true

	// Create a minimal expression with a source location for OnEval.
	expr := lisp.Int(42)
	expr.SetSource(&token.Location{File: "test", Line: 1})

	// OnEval should return true (wants to pause) and clear the flag.
	shouldPause := e.OnEval(env, expr)
	assert.True(t, shouldPause, "safety net should trigger pause when stepOutReturned is set")
	assert.False(t, e.stepOutReturned, "stepOutReturned should be cleared")
	assert.Equal(t, StepNone, e.stepper.Mode(), "stepper should reset to StepNone")
}

func TestEngine_SourceLibrary(t *testing.T) {
	t.Parallel()

	// No library by default.
	e := New()
	assert.Nil(t, e.SourceLibrary())

	// With library.
	lib := &lisp.FSLibrary{}
	e2 := New(WithSourceLibrary(lib))
	assert.Equal(t, lib, e2.SourceLibrary())

	// SetSourceLibrary after construction.
	e3 := New()
	assert.Nil(t, e3.SourceLibrary())
	lib2 := &lisp.FSLibrary{}
	e3.SetSourceLibrary(lib2)
	assert.Equal(t, lib2, e3.SourceLibrary())
}

// testScopeProvider is a minimal ScopeProvider for testing.
type testScopeProvider struct {
	name      string
	expensive bool
	vars      func(env *lisp.LEnv) []ScopeVariable
}

func (p *testScopeProvider) Name() string    { return p.name }
func (p *testScopeProvider) Expensive() bool { return p.expensive }
func (p *testScopeProvider) Variables(env *lisp.LEnv) []ScopeVariable {
	if p.vars != nil {
		return p.vars(env)
	}
	return nil
}

func TestEngine_ScopeProviders(t *testing.T) {
	t.Parallel()

	t.Run("WithScopeProviders option", func(t *testing.T) {
		t.Parallel()
		p1 := &testScopeProvider{name: "State DB", expensive: true}
		p2 := &testScopeProvider{name: "Cache", expensive: false}
		e := New(WithScopeProviders(p1, p2))

		providers := e.ScopeProviders()
		require.Len(t, providers, 2)
		assert.Equal(t, "State DB", providers[0].Name())
		assert.True(t, providers[0].Expensive())
		assert.Equal(t, "Cache", providers[1].Name())
		assert.False(t, providers[1].Expensive())
	})

	t.Run("RegisterScopeProvider", func(t *testing.T) {
		t.Parallel()
		e := New()
		assert.Nil(t, e.ScopeProviders())

		p := &testScopeProvider{name: "Custom", expensive: false}
		e.RegisterScopeProvider(p)

		providers := e.ScopeProviders()
		require.Len(t, providers, 1)
		assert.Equal(t, "Custom", providers[0].Name())
	})

	t.Run("ScopeProviders returns copy", func(t *testing.T) {
		t.Parallel()
		p := &testScopeProvider{name: "Original"}
		e := New(WithScopeProviders(p))

		// Mutating the returned slice should not affect the engine.
		providers := e.ScopeProviders()
		providers[0] = &testScopeProvider{name: "Mutated"}

		fresh := e.ScopeProviders()
		assert.Equal(t, "Original", fresh[0].Name())
	})

	t.Run("combined option and register", func(t *testing.T) {
		t.Parallel()
		p1 := &testScopeProvider{name: "A"}
		e := New(WithScopeProviders(p1))

		p2 := &testScopeProvider{name: "B"}
		e.RegisterScopeProvider(p2)

		providers := e.ScopeProviders()
		require.Len(t, providers, 2)
		assert.Equal(t, "A", providers[0].Name())
		assert.Equal(t, "B", providers[1].Name())
	})
}

func TestEngine_StepInTarget(t *testing.T) {
	t.Parallel()
	stoppedCh := make(chan pauseSnapshot, 8)
	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			stoppedCh <- snapshotPause(evt)
		}
	}))
	e.Enable()
	// Set breakpoint inside main's body (line 4: the call to f).
	e.Breakpoints().Set("test", 4, "")
	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test",
			"(defun f (x) (+ x 1))\n"+ // line 1
				"(defun g (x) (+ x 2))\n"+ // line 2
				"(defun main ()\n"+ // line 3
				"  (f (g 10)))\n"+ // line 4
				"(main)") // line 5
		resultCh <- res
	}()

	// Hit breakpoint on line 4 inside main.
	firstStop := waitForStoppedEvent(t, stoppedCh, "engine did not pause at breakpoint")
	bpExpr := firstStop.expr
	require.NotNil(t, bpExpr)
	require.True(t, hasSourceLoc(bpExpr))
	assert.Equal(t, 4, mustSourceLoc(bpExpr).Line, "breakpoint should hit on line 4")

	// Clear breakpoint so it doesn't interfere.
	e.Breakpoints().Remove("test", 4)

	// Set step-in target to "f" and use StepOver as base mode.
	e.SetStepInTarget("user:f", 0)
	e.StepOver()

	// Should pause inside f's body (line 1).
	secondStop := waitForStoppedEvent(t, stoppedCh, "targeted step-in did not stop")
	stepExpr := secondStop.expr
	require.NotNil(t, stepExpr)
	require.True(t, hasSourceLoc(stepExpr))
	assert.Equal(t, 1, mustSourceLoc(stepExpr).Line,
		"targeted step-in should pause inside f's body on line 1")

	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type, "expected int result")
		assert.Equal(t, 13, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_StepInTarget_SkipsNonTarget(t *testing.T) {
	t.Parallel()

	stoppedCh := make(chan pauseSnapshot, 8)
	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			stoppedCh <- snapshotPause(evt)
		}
	}))
	e.Enable()
	// Set breakpoint on line 4 (inside main).
	e.Breakpoints().Set("test", 4, "")
	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test",
			"(defun f (x) (+ x 1))\n"+ // line 1
				"(defun g (x) (+ x 2))\n"+ // line 2
				"(defun main ()\n"+ // line 3
				"  (f (g 10)))\n"+ // line 4
				"(main)") // line 5
		resultCh <- res
	}()

	// Hit breakpoint on line 4.
	waitForStoppedEvent(t, stoppedCh, "engine did not pause at breakpoint")

	// Clear breakpoint.
	e.Breakpoints().Remove("test", 4)

	// Target "f" — should NOT pause inside "g" even though g is called first.
	e.SetStepInTarget("user:f", 0)
	e.StepOver()

	stop := waitForStoppedEvent(t, stoppedCh, "targeted step-in should pause in f")
	stepExpr := stop.expr
	require.NotNil(t, stepExpr)
	require.True(t, hasSourceLoc(stepExpr))

	// Verify we're in f, not g. Check the top frame on the stack.
	assert.Equal(t, "f", stop.topFrameName,
		"should be inside f's frame, not g's")
	assert.Equal(t, 1, mustSourceLoc(stepExpr).Line,
		"should pause on f's body line (line 1)")

	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 13, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_StepInTarget_SecondOccurrence(t *testing.T) {
	t.Parallel()
	stoppedCh := make(chan pauseSnapshot, 8)
	e := New(WithEventCallback(func(evt Event) {
		if evt.Type == EventStopped {
			stoppedCh <- snapshotPause(evt)
		}
	}))
	e.Enable()
	// Breakpoint inside main body (line 3).
	e.Breakpoints().Set("test", 3, "")
	env := newTestEnv(t, e)

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		res := env.LoadString("test",
			"(defun f (x) (+ x 1))\n"+ // line 1
				"(defun main ()\n"+ // line 2
				"  (+ (f 10) (f 20)))\n"+ // line 3: f called twice
				"(main)") // line 4
		resultCh <- res
	}()

	// Hit breakpoint on line 3.
	waitForStoppedEvent(t, stoppedCh, "engine did not pause at breakpoint")
	e.Breakpoints().Remove("test", 3)

	// Target second occurrence of f (count=1).
	e.SetStepInTarget("user:f", 1)
	e.StepOver()

	// Should pause inside f's body on the second call (f 20).
	stop := waitForStoppedEvent(t, stoppedCh, "targeted step-in should pause in second f invocation")
	pausedEnv, stepExpr := stop.env, stop.expr
	require.NotNil(t, stepExpr)
	require.True(t, hasSourceLoc(stepExpr))
	require.Equal(t, "f", stop.topFrameName, "should be inside f")
	assert.Equal(t, 1, mustSourceLoc(stepExpr).Line,
		"targeted step-in (2nd occurrence) should pause inside f's body")

	// Verify we're in the second invocation (f 20), not the first (f 10).
	xVal := e.EvalInContext(pausedEnv, "x")
	require.Equal(t, lisp.LInt, xVal.Type, "x should be an int")
	assert.Equal(t, 20, xVal.Int, "x should be 20 (second call), not 10 (first call)")

	e.Resume()

	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 32, res.Int) // (+ 11 21)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

func TestEngine_Commands(t *testing.T) {
	t.Parallel()

	t.Run("RegisterCommand", func(t *testing.T) {
		t.Parallel()
		e := New()
		e.RegisterCommand("reload", func(args string) (string, bool, error) {
			return "reloaded: " + args, true, nil
		})

		h := e.Command("reload")
		require.NotNil(t, h, "registered command should be found")

		resp, refresh, err := h("all")
		require.NoError(t, err)
		assert.Equal(t, "reloaded: all", resp)
		assert.True(t, refresh)
	})

	t.Run("WithCommands", func(t *testing.T) {
		t.Parallel()
		e := New(WithCommands(map[string]CommandHandler{
			"ping": func(args string) (string, bool, error) {
				return "pong", false, nil
			},
			"reset": func(args string) (string, bool, error) {
				return "done", true, nil
			},
		}))

		assert.NotNil(t, e.Command("ping"))
		assert.NotNil(t, e.Command("reset"))

		resp, refresh, err := e.Command("ping")("")
		require.NoError(t, err)
		assert.Equal(t, "pong", resp)
		assert.False(t, refresh)
	})

	t.Run("CommandNames", func(t *testing.T) {
		t.Parallel()
		e := New()
		e.RegisterCommand("zebra", func(args string) (string, bool, error) { return "", false, nil })
		e.RegisterCommand("alpha", func(args string) (string, bool, error) { return "", false, nil })
		e.RegisterCommand("middle", func(args string) (string, bool, error) { return "", false, nil })

		names := e.CommandNames()
		assert.Equal(t, []string{"alpha", "middle", "zebra"}, names)
	})

	t.Run("RegisterCommandWithDescription", func(t *testing.T) {
		t.Parallel()
		e := New()
		e.RegisterCommand("reload", func(args string) (string, bool, error) {
			return "reloaded", false, nil
		}, "Reload all modules")

		h := e.Command("reload")
		require.NotNil(t, h)
		resp, refresh, err := h("")
		require.NoError(t, err)
		assert.Equal(t, "reloaded", resp)
		assert.False(t, refresh)

		assert.Equal(t, "Reload all modules", e.CommandDescription("reload"))
	})

	t.Run("RegisterCommandMultipleDescriptions", func(t *testing.T) {
		// Variadic desc uses only the first element; extras are ignored.
		t.Parallel()
		e := New()
		e.RegisterCommand("multi", func(args string) (string, bool, error) {
			return "", false, nil
		}, "first", "second")

		assert.Equal(t, "first", e.CommandDescription("multi"))
	})

	t.Run("RegisterCommandWithoutDescription", func(t *testing.T) {
		t.Parallel()
		e := New()
		e.RegisterCommand("ping", func(args string) (string, bool, error) {
			return "pong", false, nil
		})

		require.NotNil(t, e.Command("ping"), "handler should still be registered without description")
		assert.Empty(t, e.CommandDescription("ping"))
	})

	t.Run("CommandDescriptions", func(t *testing.T) {
		t.Parallel()
		e := New()
		e.RegisterCommand("reload", func(args string) (string, bool, error) {
			return "", false, nil
		}, "Reload all modules")
		e.RegisterCommand("reset", func(args string) (string, bool, error) {
			return "", false, nil
		}, "Reset state")

		descs := e.CommandDescriptions()
		assert.Equal(t, map[string]string{
			"reload": "Reload all modules",
			"reset":  "Reset state",
		}, descs)

		// Mutating the returned map must not corrupt engine state.
		descs["reload"] = "MUTATED"
		descs2 := e.CommandDescriptions()
		assert.Equal(t, "Reload all modules", descs2["reload"])
	})

	t.Run("WithCommandsEmptyDescriptions", func(t *testing.T) {
		t.Parallel()
		e := New(WithCommands(map[string]CommandHandler{
			"ping": func(args string) (string, bool, error) {
				return "pong", false, nil
			},
		}))

		// WithCommands commands have empty descriptions.
		assert.Empty(t, e.CommandDescription("ping"))

		descs := e.CommandDescriptions()
		assert.Equal(t, map[string]string{"ping": ""}, descs)
	})

	t.Run("CommandDescriptionUnknown", func(t *testing.T) {
		t.Parallel()
		e := New()
		assert.Empty(t, e.CommandDescription("nonexistent"))
	})

	t.Run("CommandDescriptionsEmpty", func(t *testing.T) {
		t.Parallel()
		e := New()
		assert.Nil(t, e.CommandDescriptions())
	})

	t.Run("empty", func(t *testing.T) {
		t.Parallel()
		e := New()
		assert.Nil(t, e.Command("anything"))
		assert.Nil(t, e.CommandNames())
	})
}

// TestEngine_PausedUnannouncedExcludesInFlightStop pins the ordering
// contract between the paused state and the stopped event.
//
// WaitIfPaused publishes the pause before it hands EventStopped to the
// callback, so there is a window in which the engine is paused and the
// event is still in flight. dapserver's late-connect path in
// onConfigurationDone used to fire on (!stoppedSent && IsPaused()), which
// is true inside that window -- so it could send the client a second
// stopped event for a pause the engine was already announcing.
//
// The blocking callback holds the window open, so this is deterministic
// rather than a stress test.
func TestEngine_PausedUnannouncedExcludesInFlightStop(t *testing.T) {
	t.Parallel()

	entered := make(chan struct{})
	release := make(chan struct{})

	e := New(WithEventCallback(func(evt Event) {
		if evt.Type != EventStopped {
			return
		}
		close(entered)
		<-release
	}))
	e.Enable()

	env := newTestEnv(t, e)
	e.SetFunctionBreakpoints([]string{"add"})

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		resultCh <- env.LoadString("test", `(defun add (a b) (+ a b)) (add 10 20)`)
	}()

	select {
	case <-entered:
	case <-time.After(debugEventBackstop):
		t.Fatal("stopped event was never delivered")
	}

	// Inside the window. The pause is real...
	assert.True(t, e.IsPaused(), "engine should report the pause immediately")

	// ...but it is not unannounced: an event is in flight, so a consumer
	// must not synthesize its own.
	assert.False(t, e.PausedUnannounced(),
		"a stop already dispatched to a callback must not look unannounced")

	// Both answered while the callback is still blocked. That is the point:
	// neither may wait on the callback to return, because the callback is
	// allowed to block on the consumer asking the question. Gating either on
	// callback completion deadlocks the dapserver, whose callback writes to a
	// client connection that the caller has not read yet.

	// The paused state must also stay answerable throughout the window: a
	// DAP client replies to the stopped event with stackTrace and scopes
	// requests served on another goroutine, and those call PausedState.
	// This assertion fails anyone who "fixes" the window by deferring the
	// publish until after the callback.
	pausedEnv, pausedExpr := e.PausedState()
	assert.NotNil(t, pausedEnv, "PausedState must be answerable during the stopped callback")
	assert.NotNil(t, pausedExpr, "PausedState must be answerable during the stopped callback")

	close(release)

	e.Resume()
	select {
	case res := <-resultCh:
		assert.Equal(t, lisp.LInt, res.Type)
		assert.Equal(t, 30, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}
}

// TestEngine_PausedUnannouncedWithNoCallback covers the case the
// late-connect path exists for: the engine paused while no callback was
// installed, so nothing was told and a consumer must synthesize the event.
func TestEngine_PausedUnannouncedWithNoCallback(t *testing.T) {
	t.Parallel()

	e := New() // no event callback
	e.Enable()

	env := newTestEnv(t, e)
	e.SetFunctionBreakpoints([]string{"add"})

	resultCh := make(chan *lisp.LVal, 1)
	go func() {
		resultCh <- env.LoadString("test", `(defun add (a b) (+ a b)) (add 10 20)`)
	}()

	// This is one of the two waits in the debugger tree that cannot be made
	// event-driven, and the reason is the subject of the test: the pause
	// happens while no callback is installed, so the engine emits nothing to
	// wait on. Installing a watcher to get an event would set stopDispatched
	// and make PausedUnannounced false -- it would destroy the very
	// condition under test. Polling is therefore unavoidable here; what is
	// avoidable is letting a clock decide, so the poll runs against
	// debugEventBackstop and only a pause that never happens fails it. The
	// other such site is TestDAPServer_LateConnectStoppedEvent. See #489.
	require.Eventually(t, e.PausedUnannounced, debugEventBackstop, time.Millisecond,
		"a pause with no callback installed must report as unannounced")

	e.Resume()
	select {
	case res := <-resultCh:
		assert.Equal(t, 30, res.Int)
	case <-time.After(debugEventBackstop):
		t.Fatal("timeout waiting for eval result")
	}

	// Not asserted here: that WaitIfPaused clears stopDispatched on resume.
	// PausedUnannounced conjoins the flag with pausedEnv, which is nil once
	// the pause ends, so such an assertion passes whether or not the clear
	// happens -- it would be a test that cannot fail. The clear is in fact
	// redundant (every pause reassigns the flag before publishing) and is
	// kept only so the field never reads stale outside a pause.
}

// hasSourceLoc reports whether v carries a source location.
func hasSourceLoc(v *lisp.LVal) bool {
	_, ok := v.Source()
	return ok
}

// mustSourceLoc returns v's source location, or a zero Location when v has
// none (tests guard with hasSourceLoc first).
func mustSourceLoc(v *lisp.LVal) token.Location {
	loc, _ := v.Source()
	return loc
}

// TestEngine_FrameEnvsThroughHostFunction: the caller of a Go function keeps
// its environment whatever the host named the function. The engine once knew
// Go functions by the "<" that the ids of registered builtins start with, so
// an id without it hid every frame further out.
func TestEngine_FrameEnvsThroughHostFunction(t *testing.T) {
	t.Parallel()
	for _, fid := range []string{"<host-map>", "host-map"} {
		t.Run(fid, func(t *testing.T) {
			t.Parallel()
			e := New()
			e.Enable()
			w := watchStops(t, e)
			env := newTestEnv(t, e)
			host := lisp.FunInPackage(lisp.DefaultUserPackage, fid, lisp.Formals("f"), func(env *lisp.LEnv, args *lisp.LVal) *lisp.LVal {
				return env.FunCall(args.Cells[0], lisp.SExpr(nil))
			})
			rc := env.PutGlobal(lisp.Symbol("host-map"), host)
			require.NotEqual(t, lisp.LError, rc.Type, "%v", rc)
			e.Breakpoints().Set("test", 2, "")

			resultCh := make(chan *lisp.LVal, 1)
			go func() {
				resultCh <- env.LoadString("test", `(defun inner ()
  (+ 1 2))
(defun outer (o) (+ o (host-map inner)))
(outer 5)`)
			}()
			w.WaitStopped(t, "engine did not pause")
			// The oldest frame is outer's own.
			frame := e.FrameEnvs()[0]
			if assert.NotNil(t, frame, "outer's variables are not available") {
				assert.Equal(t, 5, frame.Get(lisp.Symbol("o")).Int)
			}
			e.Resume()
			select {
			case res := <-resultCh:
				assert.Equal(t, 8, res.Int, "%v", res)
			case <-time.After(debugEventBackstop):
				t.Fatal("timeout waiting for eval result")
			}
		})
	}
}
