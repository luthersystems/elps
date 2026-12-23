// Copyright © 2026 The ELPS authors

package dapserver

import (
	"bufio"
	"math"
	"net"
	"testing"
	"time"

	"github.com/google/go-dap"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/x/debugger"
	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"
)

// These tests pin the debugger defects of luthersystems/elps#1086 to #1090.
// Each drives the server over its protocol, because every one of them was
// invisible in the engine alone: the engine did as it was told.

func (s *dapTestSession) request(command string) dap.Request {
	return dap.Request{
		ProtocolMessage: dap.ProtocolMessage{Seq: s.nextSeq(), Type: "request"},
		Command:         command,
	}
}

func (s *dapTestSession) breakAt(lines ...int) {
	s.t.Helper()
	bps := make([]dap.SourceBreakpoint, len(lines))
	for i, line := range lines {
		bps[i].Line = line
	}
	s.send(&dap.SetBreakpointsRequest{
		Request: s.request("setBreakpoints"),
		Arguments: dap.SetBreakpointsArguments{
			Source:      dap.Source{Path: "test"},
			Breakpoints: bps,
		},
	})
	_, ok := s.read().(*dap.SetBreakpointsResponse)
	require.True(s.t, ok)
}

// run evaluates source in its own goroutine, as a host does.
func (s *dapTestSession) run(source string) (*lisp.LEnv, <-chan *lisp.LVal) {
	env := newDAPTestEnv(s.t, s.engine)
	result := make(chan *lisp.LVal, 1)
	go func() { result <- env.LoadString("test", source) }()
	return env, result
}

// locals maps the variables of a frame's Local scope to their values.
func (s *dapTestSession) locals(frameID int) map[string]string {
	vars := make(map[string]string)
	for _, v := range s.variables(s.localScopeRef(frameID)) {
		vars[v.Name] = v.Value
	}
	return vars
}

// frameNamed returns the id of the innermost frame of a function.
func (s *dapTestSession) frameNamed(name string) int {
	s.t.Helper()
	frames := s.stackTrace().Body.StackFrames
	for _, f := range frames {
		if f.Name == name || f.Name == "user:"+name {
			return f.Id
		}
	}
	s.t.Fatalf("no frame %q in %+v", name, frames)
	return 0
}

func TestDAPServer_CallerFrameVariables(t *testing.T) {
	t.Parallel()
	tests := []struct {
		name   string
		source string
		line   int
		frames map[string]map[string]string
	}{
		{
			name: "through a let",
			source: `(defun inner (x)
  (+ x 100))
(defun outer (o)
  (let ([l 7]) (+ l (inner (* o 2)))))
(outer 5)`,
			line: 2,
			frames: map[string]map[string]string{
				"inner":    {"x": "10"},
				"lisp:let": {"l": "7"},
				"outer":    {"o": "5"},
			},
		},
		{
			name: "through a builtin that calls back",
			source: `(defun inner (x)
  (+ x 100))
(defun outer (o)
  (+ o (foldl (lambda (acc y) (+ acc (inner y))) 0 '(3))))
(outer 5)`,
			line: 2,
			frames: map[string]map[string]string{
				"inner": {"x": "3"},
				"outer": {"o": "5"},
			},
		},
		{
			name: "after a sibling call returned",
			source: `(defun other (z) (+ z 1))
(defun inner (x)
  (+ x 100))
(defun outer (o)
  (+ (other 1) (inner (other o))))
(outer 5)`,
			line: 3,
			frames: map[string]map[string]string{
				"inner": {"x": "6"},
				"outer": {"o": "5"},
			},
		},
		{
			// A tail call replaces the frame of its caller, so the frame
			// below belongs to the caller of the whole loop.
			name: "after tail calls",
			source: `(defun leaf (x)
  (+ x 100))
(defun ping (n) (if (= n 0) (+ 1 (leaf n)) (pong (- n 1))))
(defun pong (m) (if (= m 0) (+ 2 (leaf m)) (ping (- m 1))))
(defun outer (o)
  (+ o (ping 3)))
(outer 5)`,
			line: 2,
			frames: map[string]map[string]string{
				"leaf":  {"x": "0"},
				"pong":  {"m": "0"},
				"outer": {"o": "5"},
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			s := setupDAPSession(t)
			s.breakAt(tt.line)
			s.configDone()
			_, result := s.run(tt.source)
			s.waitStopped()
			for name, want := range tt.frames {
				id := s.frameNamed(name)
				got := s.locals(id)
				for k, v := range want {
					assert.Equal(t, v, got[k], "%s in %s, which has %v", k, name, got)
					assert.Equal(t, v, s.evaluate(k, id).Body.Result, "evaluate %s in %s", k, name)
				}
			}
			s.continueExec()
			assert.False(t, s.continueUntilResult(result).IsError())
			s.disconnect()
		})
	}
}

func TestDAPServer_MacroScopeIsOnThePausedFrame(t *testing.T) {
	t.Parallel()
	s := setupDAPSession(t)
	s.breakAt(2)
	s.configDone()
	// defun is a macro written in Go. The code it builds has no source of its
	// own, which is the code that carries expansion details; code from a
	// quasiquote template keeps the location of the template instead.
	_, result := s.run(`(defun f ()
  (defun g (y) y))
(defun outer () (+ 1 (progn (f) 1)))
(outer)`)
	s.waitStopped()
	// The breakpoint stops on the macro call. Step until the program pauses
	// on an expression that the macro produced.
	expanded := false
	for range 30 {
		_, expr := s.engine.PausedState()
		if _, expanded = expr.MacroExpansion(); expanded {
			break
		}
		s.send(&dap.StepInRequest{Request: s.request("stepIn"), Arguments: dap.StepInArguments{ThreadId: elpsThreadID, Granularity: "instruction"}})
		s.read() // StepInResponse
		s.waitStopped()
	}
	require.True(t, expanded, "the test must pause in an expansion")

	frames := s.stackTrace().Body.StackFrames
	require.Greater(t, len(frames), 1)
	for i, f := range frames {
		s.send(&dap.ScopesRequest{Request: s.request("scopes"), Arguments: dap.ScopesArguments{FrameId: f.Id}})
		resp, ok := s.read().(*dap.ScopesResponse)
		require.True(t, ok)
		found := false
		for _, scope := range resp.Body.Scopes {
			found = found || scope.Name == "Macro Expansion"
		}
		assert.Equal(t, i == 0, found, "frame %s", f.Name)
	}
	s.continueExec()
	s.continueUntilResult(result)
	s.disconnect()
}

func TestDAPServer_SecondContinueKeepsTheNextBreakpoint(t *testing.T) {
	t.Parallel()
	s := setupDAPSession(t)
	s.breakAt(1, 3)
	s.configDone()
	env := newDAPTestEnv(t, s.engine)
	gate := newPauseGate(t, env)
	result := make(chan *lisp.LVal, 1)
	go func() {
		result <- env.LoadString("test", "(set 'a 1)\n(debug-test-gate)\n(set 'b 2)")
	}()
	s.waitStopped()
	s.continueExec()
	gate.WaitEntered(t)
	// The program runs. One extra continue used to end the next pause at
	// once, and the one after it blocked the message loop for good.
	for range 3 {
		s.continueExec()
	}
	gate.Release()
	s.waitStopped()
	_, more := s.tryRead(50 * time.Millisecond)
	assert.False(t, more, "the server must wait for a command")
	assert.Empty(t, result, "the program must not run past the breakpoint")
	assert.True(t, s.engine.IsPaused())
	s.continueExec()
	s.continueUntilResult(result)
	s.disconnect()
}

func TestDAPServer_EvaluateLeavesNoPendingStop(t *testing.T) {
	t.Parallel()
	s := setupDAPSession(t)
	s.breakAt(2)
	s.send(&dap.SetFunctionBreakpointsRequest{
		Request:   s.request("setFunctionBreakpoints"),
		Arguments: dap.SetFunctionBreakpointsArguments{Breakpoints: []dap.FunctionBreakpoint{{Name: "h"}}},
	})
	s.read() // SetFunctionBreakpointsResponse
	s.configDone()
	_, result := s.run("(defun h (x) (+ x 1))\n(set 'a 1)\n(set 'b 2)\n(+ a b)")
	s.waitStopped()
	assert.Equal(t, "2", s.evaluate("(h 1)", 0).Body.Result)
	s.continueExec()
	s.startRead()
	select {
	case v := <-result:
		assert.Equal(t, 3, v.Int)
	case msg := <-s.pendingMsg:
		t.Fatalf("the program stopped again: %+v", msg)
	case <-time.After(debugEventBackstop):
		t.Fatal("the program did not finish")
	}
}

func TestDAPServer_StackTracePageOutOfRange(t *testing.T) {
	t.Parallel()
	s := setupDAPSession(t)
	s.breakAt(2)
	s.configDone()
	_, result := s.run("(defun g ()\n  (+ 1 1))\n(defun f () (+ 1 (g)))\n(f)")
	s.waitStopped()
	total := s.stackTrace().Body.TotalFrames
	require.Equal(t, 2, total)
	for _, page := range []struct{ start, levels, want int }{
		{-1, 0, total},
		{math.MinInt, 1, 1},
		{0, math.MaxInt, total},
		{1, math.MaxInt, total - 1},
		{0, -1, total},
		{math.MaxInt, math.MaxInt, 0},
	} {
		s.send(&dap.StackTraceRequest{
			Request:   s.request("stackTrace"),
			Arguments: dap.StackTraceArguments{ThreadId: elpsThreadID, StartFrame: page.start, Levels: page.levels},
		})
		resp, ok := s.read().(*dap.StackTraceResponse)
		require.True(t, ok)
		assert.Len(t, resp.Body.StackFrames, page.want, "%+v", page)
	}
	s.continueExec()
	s.continueUntilResult(result)
	s.disconnect()
}

// connect opens one more connection to srv, as ServeTCPLoop does for a
// client that comes back.
func connect(t *testing.T, srv *Server, e *debugger.Engine) (*dapTestSession, <-chan struct{}) {
	t.Helper()
	client, server := net.Pipe()
	t.Cleanup(func() { client.Close() }) //nolint:errcheck,gosec // best-effort cleanup
	done := make(chan struct{})
	srv.reset()
	go func() {
		defer close(done)
		_ = srv.ServeConn(server)
	}()
	s := &dapTestSession{
		t:          t,
		engine:     e,
		client:     client,
		reader:     bufio.NewReader(client),
		pendingMsg: make(chan dap.Message, 1),
		pendingErr: make(chan error, 1),
	}
	s.send(&dap.InitializeRequest{Request: s.request("initialize")})
	s.read() // InitializeResponse
	s.read() // InitializedEvent
	return s, done
}

func TestDAPServer_ReconnectWhilePaused(t *testing.T) {
	t.Parallel()
	e := debugger.New()
	e.Enable()
	srv := New(e)
	first, done := connect(t, srv, e)
	first.breakAt(1)
	first.configDone()
	_, result := first.run("(set 'a 1)\n(+ a 1)")
	first.waitStopped()
	// The client drops: no disconnect request, so the program stays paused.
	require.NoError(t, first.client.Close())
	<-done
	assert.Empty(t, e.Breakpoints().All(), "nobody is left to resume the program at them")

	second, _ := connect(t, srv, e)
	// stopOnEntry false asks to run past the entry pause, not this one.
	second.send(&dap.AttachRequest{
		Request:   second.request("attach"),
		Arguments: []byte(`{"stopOnEntry": false}`),
	})
	second.read() // AttachResponse
	second.configDone()
	assert.Equal(t, "breakpoint", second.waitStopped().Body.Reason)
	second.continueExec()
	assert.Equal(t, 2, second.continueUntilResult(result).Int)
	second.disconnect()
}

func TestDAPServer_ReconnectAfterDisconnect(t *testing.T) {
	t.Parallel()
	e := debugger.New()
	e.Enable()
	srv := New(e)
	first, done := connect(t, srv, e)
	first.configDone()
	first.disconnect()
	<-done
	assert.False(t, e.IsEnabled(), "no client: the program must run undisturbed")

	second, done := connect(t, srv, e)
	second.breakAt(1)
	second.configDone()
	_, result := second.run("(set 'a 1)\n(+ a 1)")
	second.waitStopped()
	second.continueExec()
	second.continueUntilResult(result)
	second.disconnect()
	<-done

	// What the embedder turned off stays off.
	e.Disable()
	connect(t, srv, e)
	assert.False(t, e.IsEnabled())
}

// A client that disconnects takes its breakpoints and its unfinished step
// with it: the next client never asked for them.
func TestDAPServer_NextClientStartsClean(t *testing.T) {
	t.Parallel()
	e := debugger.New()
	e.Enable()
	srv := New(e)
	// The host's own breakpoints, one of them in a file the client uses too.
	e.Breakpoints().Set("test", 70, "")
	e.Breakpoints().SetExceptionBreak(debugger.ExceptionBreakAll)
	first, done := connect(t, srv, e)
	first.breakAt(1, 4)
	first.send(&dap.SetExceptionBreakpointsRequest{Request: first.request("setExceptionBreakpoints")})
	first.read() // SetExceptionBreakpointsResponse
	first.send(&dap.SetFunctionBreakpointsRequest{
		Request:   first.request("setFunctionBreakpoints"),
		Arguments: dap.SetFunctionBreakpointsArguments{Breakpoints: []dap.FunctionBreakpoint{{Name: "h"}}},
	})
	first.read() // SetFunctionBreakpointsResponse
	first.configDone()
	env := newDAPTestEnv(t, e)
	gate := newPauseGate(t, env)
	result := make(chan *lisp.LVal, 1)
	go func() {
		result <- env.LoadString("test", "(debug-test-gate)\n(defun h (x) x)\n(set 'a 1)\n(h 3)")
	}()
	first.waitStopped()
	first.send(&dap.NextRequest{Request: first.request("next"), Arguments: dap.NextArguments{ThreadId: elpsThreadID}})
	first.read() // NextResponse
	gate.WaitEntered(t)
	first.disconnect()
	<-done

	second, _ := connect(t, srv, e)
	second.configDone()
	kept := e.Breakpoints().All()
	require.Len(t, kept, 1, "the breakpoint that the host set must stay")
	assert.Equal(t, 70, kept[0].Line)
	assert.Equal(t, debugger.ExceptionBreakAll, e.Breakpoints().ExceptionBreak())
	gate.Release()
	second.startRead()
	select {
	case v := <-result:
		assert.Equal(t, 3, v.Int)
	case msg := <-second.pendingMsg:
		t.Fatalf("the program stopped for the client that left: %+v", msg)
	case <-time.After(debugEventBackstop):
		t.Fatal("the program did not finish")
	}
}

// The host may ask for a pause while no client is connected, to stop for the
// next one.
func TestDAPServer_HostPauseWaitsForTheNextClient(t *testing.T) {
	t.Parallel()
	e := debugger.New()
	e.Enable()
	srv := New(e)
	first, done := connect(t, srv, e)
	first.disconnect()
	<-done
	e.RequestPause()
	second, _ := connect(t, srv, e)
	second.configDone()
	_, result := second.run("(+ 1 1)")
	assert.Equal(t, "pause", second.waitStopped().Body.Reason)
	second.continueExec()
	second.continueUntilResult(result)
	second.disconnect()
}
