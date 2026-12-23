// Copyright © 2018 The ELPS authors

// Package debugger implements the ELPS debugger engine (Layer 1).
// It provides breakpoint management, stepping, variable inspection,
// and debug evaluation without any external protocol dependencies.
//
// The engine implements the lisp.Debugger interface and communicates
// with external consumers (such as a DAP server) through event
// callbacks and a channel-based pause/resume mechanism.
//
// Concurrency model: The ELPS eval goroutine calls the Debugger hook
// methods (OnEval, WaitIfPaused, etc.). When paused, it blocks on a
// channel. The external consumer (DAP server goroutine) sends commands
// via Resume/StepInto/StepOver/StepOut. This is thread-safe by design.
package debugger

import (
	"fmt"
	"maps"
	"slices"
	"strings"
	"sync"
	"sync/atomic"

	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/parser/token"
)

// CommandHandler handles a custom slash command in the debug console.
// args is the text after the command name (may be empty).
// response is the text shown to the user.
// refresh indicates whether the Variables pane should be invalidated.
type CommandHandler func(args string) (response string, refresh bool, err error)

// EventType identifies the kind of debug event.
type EventType int

const (
	// EventStopped indicates execution has paused (breakpoint, step, exception).
	EventStopped EventType = iota
	// EventContinued indicates execution has resumed.
	EventContinued
	// EventExited indicates the program has finished.
	EventExited
	// EventOutput indicates the program produced output.
	EventOutput
)

// StopReason describes why execution paused.
type StopReason string

const (
	StopBreakpoint         StopReason = "breakpoint"
	StopStep               StopReason = "step"
	StopException          StopReason = "exception"
	StopEntry              StopReason = "entry"
	StopPause              StopReason = "pause"
	StopFunctionBreakpoint StopReason = "function breakpoint"
)

// Event is sent to the event callback when the debugger state changes.
type Event struct {
	Type     EventType
	Reason   StopReason
	ExitCode int    // set for EventExited
	Output   string // set for EventOutput (log points)
	Env      *lisp.LEnv
	Expr     *lisp.LVal
	BP       *Breakpoint // non-nil for breakpoint stops
}

// EventCallback is called when the debugger state changes. It runs on
// the eval goroutine, so it must not block.
type EventCallback func(Event)

// Engine implements lisp.Debugger and provides the core debugging
// primitives: breakpoints, stepping, variable inspection, and debug eval.
type Engine struct {
	breakpoints *BreakpointStore
	stepper     *Stepper
	onEvent     EventCallback
	sourceRoot  string // absolute path prefix for resolving relative Source.Path values
	evalCount   atomic.Int64

	mu                  sync.Mutex
	enabled             bool
	stopOnEntry         bool
	stoppedOnEntry      bool              // set by OnEval when stopOnEntry fires, read by WaitIfPaused
	pauseRequested      bool              // set by RequestPause(), cleared in WaitIfPaused
	pauseReason         StopReason        // reason for pauseRequested (StopPause or StopFunctionBreakpoint)
	evaluatingCondition bool              // re-entrancy guard for conditional breakpoints
	lastContinuedKey    string            // suppress breakpoint re-hit after continue on same line
	funBreakpoints      map[string]string // qualified name → user-provided name

	stepInTarget      string // qualified function name to target (smart step-into)
	stepInTargetCount int    // how many OnFunEntry matches to skip (0 = first match)
	stepInTargetSeen  int    // matches seen so far

	stepGranularity string // DAP stepping granularity ("instruction" or line-level default)
	stepOutReturned bool   // set by OnFunReturn when step-out condition detected pre-pop

	// pauseCh is used by the eval goroutine to block in WaitIfPaused.
	// The DAP server sends DebugAction values to resume execution.
	pauseCh chan lisp.DebugAction

	// pausedEnv/pausedExpr hold the state when paused, protected by mu.
	pausedEnv    *lisp.LEnv
	pausedExpr   *lisp.LVal
	pausedReason StopReason

	// resumed records that the current pause was given its resume action.
	// A pause takes one: see resume.
	resumed bool

	// disconnected records that Disconnect, not the embedder, disabled the
	// engine, so that Reconnect may enable it again.
	disconnected bool

	// dropStep asks the eval goroutine to forget a step in progress. The
	// stepper belongs to that goroutine, so Reconnect cannot reset it itself.
	dropStep bool

	// calls holds, for each depth of the call stack that a user function
	// runs at, the environment that called it. See FrameEnvs.
	calls []callRecord

	// stopDispatched records whether an EventStopped was handed to a
	// callback for the current pause. It is written in the same critical
	// section that publishes pausedEnv, and cleared when the pause ends, so
	// the pair is never observed torn -- see PausedUnannounced.
	stopDispatched bool

	// readyCh is closed when SignalReady is called, indicating that the
	// external consumer (e.g., DAP client) has finished configuration.
	// Embedders can wait on ReadyCh() before starting evaluation.
	readyCh   chan struct{}
	readyOnce sync.Once

	// formatters maps Go type names (fmt.Sprintf("%T", v)) to custom
	// formatters for LNative values. Write-once at startup, read-only
	// during debugging. Protected by mu.
	formatters map[string]VariableFormatter

	// sourceLib provides access to source files for the source request
	// handler. Set once via WithSourceLibrary. Read-only during debugging.
	sourceLib lisp.SourceLibrary

	// sourceRefs maps integer reference IDs to source content for virtual
	// sources (e.g., go:embed files served via DAP source request).
	sourceRefs    map[int]sourceRefEntry
	nextSourceRef int

	// scopeProviders holds custom scope providers registered by embedders.
	// Read during debugging (onScopes/onVariables), written at startup.
	scopeProviders []ScopeProvider

	// commands holds custom slash command handlers registered by embedders.
	// Read during debugging (onEvaluate), written at startup.
	commands map[string]commandEntry
}

// callRecord is the entry of a user function at one depth of the stack.
type callRecord struct {
	fid    string
	caller *lisp.LEnv
}

// matches reports whether the record is for the frame fid of rt. One engine
// may serve several runtimes, and a frame that ended without a return hook
// leaves its record behind, so the depth alone does not identify a frame.
func (c callRecord) matches(fid string, rt *lisp.Runtime) bool {
	return c.caller != nil && c.fid == fid && c.caller.Runtime == rt
}

// commandEntry pairs a command handler with an optional description.
type commandEntry struct {
	handler CommandHandler
	desc    string
}

type sourceRefEntry struct {
	name    string
	content string
}

// Verify Engine implements lisp.Debugger at compile time.
var _ lisp.Debugger = (*Engine)(nil)

// Option configures an Engine.
type Option func(*Engine)

// WithEventCallback sets the function called on debugger state changes.
func WithEventCallback(cb EventCallback) Option {
	return func(e *Engine) {
		e.onEvent = cb
	}
}

// WithStopOnEntry makes the debugger pause before the first expression.
func WithStopOnEntry(stop bool) Option {
	return func(e *Engine) {
		e.stopOnEntry = stop
	}
}

// SetStopOnEntry overrides the stop-on-entry flag at runtime. This allows
// a DAP handler to reflect the client's stopOnEntry preference, which may
// differ from the embedder's WithStopOnEntry option. It is safe to call
// before evaluation starts. If called while the engine is already paused on
// entry, the caller must also Resume the engine to unblock it.
func (e *Engine) SetStopOnEntry(stop bool) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.stopOnEntry = stop
}

// WithSourceRoot sets an absolute directory path used to resolve relative
// Source.Path values into absolute paths. This allows DAP clients (VS Code)
// to open source files from stack frames. Embedders should pass the root
// directory of the ELPS source files (e.g., the phylum directory).
func WithSourceRoot(dir string) Option {
	return func(e *Engine) {
		e.sourceRoot = dir
	}
}

// SourceRoot returns the configured source root directory, or empty string
// if not set.
func (e *Engine) SourceRoot() string {
	return e.sourceRoot
}

// SetSourceRoot overrides the source root directory at runtime. This allows
// a DAP handler to reflect the client's sourceRoot preference from launch/
// attach arguments. It is safe to call before evaluation starts.
func (e *Engine) SetSourceRoot(dir string) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.sourceRoot = dir
}

// WithFormatters sets the custom native type formatters for LNative values.
// Keys are Go type names as returned by fmt.Sprintf("%T", value).
func WithFormatters(fmts map[string]VariableFormatter) Option {
	return func(e *Engine) {
		e.formatters = fmts
	}
}

// WithScopeProviders sets the custom scope providers for the debugger.
// These appear as additional scopes (alongside Local and Package) in the
// debugger's Variables panel.
func WithScopeProviders(providers ...ScopeProvider) Option {
	return func(e *Engine) {
		e.scopeProviders = append(e.scopeProviders, providers...)
	}
}

// WithSourceLibrary sets the source library used to serve source content
// for the DAP source request handler.
func WithSourceLibrary(lib lisp.SourceLibrary) Option {
	return func(e *Engine) {
		e.sourceLib = lib
	}
}

// WithCommands sets the custom slash command handlers for the debug console.
// Keys are command names without the leading "/" (e.g., "reload").
// Commands registered via WithCommands have empty descriptions; use
// RegisterCommand to provide descriptions.
func WithCommands(cmds map[string]CommandHandler) Option {
	return func(e *Engine) {
		if e.commands == nil {
			e.commands = make(map[string]commandEntry)
		}
		for name, h := range cmds {
			e.commands[name] = commandEntry{handler: h}
		}
	}
}

// RegisterFormatter registers a custom formatter for a native Go type.
// typeName should match fmt.Sprintf("%T", value) for the values you want
// to format. Safe to call before debugging starts.
func (e *Engine) RegisterFormatter(typeName string, f VariableFormatter) {
	e.mu.Lock()
	defer e.mu.Unlock()
	if e.formatters == nil {
		e.formatters = make(map[string]VariableFormatter)
	}
	e.formatters[typeName] = f
}

// FormatNative returns a formatted string for a native Go value using
// the registered formatter. Returns empty string if no formatter is
// registered for the value's type.
func (e *Engine) FormatNative(v any) string {
	if v == nil {
		return ""
	}
	e.mu.Lock()
	f := e.formatters[fmt.Sprintf("%T", v)]
	e.mu.Unlock()
	if f == nil {
		return ""
	}
	return f.FormatValue(v)
}

// NativeChildren returns the expandable child bindings for a native Go
// value using the registered formatter. Returns nil if no formatter is
// registered or the formatter returns no children.
func (e *Engine) NativeChildren(v any) []NativeChild {
	if v == nil {
		return nil
	}
	e.mu.Lock()
	f := e.formatters[fmt.Sprintf("%T", v)]
	e.mu.Unlock()
	if f == nil {
		return nil
	}
	return f.Children(v)
}

// SourceLibrary returns the configured source library, or nil if not set.
func (e *Engine) SourceLibrary() lisp.SourceLibrary {
	e.mu.Lock()
	defer e.mu.Unlock()
	return e.sourceLib
}

// SetSourceLibrary sets or replaces the source library used to serve source
// content for the DAP source request handler. This is safe to call after
// construction, allowing embedders to wire the library once it becomes
// available (e.g., after loading a phylum archive).
func (e *Engine) SetSourceLibrary(lib lisp.SourceLibrary) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.sourceLib = lib
}

// RegisterScopeProvider adds a custom scope provider at runtime. Safe to
// call before debugging starts.
func (e *Engine) RegisterScopeProvider(p ScopeProvider) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.scopeProviders = append(e.scopeProviders, p)
}

// ScopeProviders returns a copy of the registered scope providers.
func (e *Engine) ScopeProviders() []ScopeProvider {
	e.mu.Lock()
	defer e.mu.Unlock()
	if len(e.scopeProviders) == 0 {
		return nil
	}
	cp := make([]ScopeProvider, len(e.scopeProviders))
	copy(cp, e.scopeProviders)
	return cp
}

// RegisterCommand registers a custom slash command handler at runtime.
// name is the command name without the leading "/" (e.g., "reload").
// An optional description string can be provided as the third argument.
// Safe to call before debugging starts.
func (e *Engine) RegisterCommand(name string, h CommandHandler, desc ...string) {
	e.mu.Lock()
	defer e.mu.Unlock()
	if e.commands == nil {
		e.commands = make(map[string]commandEntry)
	}
	d := ""
	if len(desc) > 0 {
		d = desc[0]
	}
	e.commands[name] = commandEntry{handler: h, desc: d}
}

// Command returns the handler registered for the given command name, or nil
// if no handler is registered.
func (e *Engine) Command(name string) CommandHandler {
	e.mu.Lock()
	defer e.mu.Unlock()
	entry, ok := e.commands[name]
	if !ok {
		return nil
	}
	return entry.handler
}

// CommandNames returns the sorted list of registered command names.
func (e *Engine) CommandNames() []string {
	e.mu.Lock()
	defer e.mu.Unlock()
	if len(e.commands) == 0 {
		return nil
	}
	names := make([]string, 0, len(e.commands))
	for name := range e.commands {
		names = append(names, name)
	}
	slices.Sort(names)
	return names
}

// CommandDescriptions returns a map of command name to description for all
// registered commands. Commands without descriptions have empty strings.
func (e *Engine) CommandDescriptions() map[string]string {
	e.mu.Lock()
	defer e.mu.Unlock()
	if len(e.commands) == 0 {
		return nil
	}
	m := make(map[string]string, len(e.commands))
	for name, entry := range e.commands {
		m[name] = entry.desc
	}
	return m
}

// CommandDescription returns the description for a single command, or empty
// string if the command is not registered or has no description.
func (e *Engine) CommandDescription(name string) string {
	e.mu.Lock()
	defer e.mu.Unlock()
	return e.commands[name].desc
}

// AllocSourceRef allocates a source reference ID for virtual source content.
// Returns the reference ID that can be used in DAP source requests.
func (e *Engine) AllocSourceRef(name, content string) int {
	e.mu.Lock()
	defer e.mu.Unlock()
	if e.sourceRefs == nil {
		e.sourceRefs = make(map[int]sourceRefEntry)
	}
	e.nextSourceRef++
	id := e.nextSourceRef
	e.sourceRefs[id] = sourceRefEntry{name: name, content: content}
	return id
}

// GetSourceRef retrieves virtual source content by reference ID.
// Returns the content and true if found, or empty string and false if not.
func (e *Engine) GetSourceRef(id int) (string, bool) {
	e.mu.Lock()
	defer e.mu.Unlock()
	entry, ok := e.sourceRefs[id]
	if !ok {
		return "", false
	}
	return entry.content, true
}

// New creates a new debugger engine.
func New(opts ...Option) *Engine {
	e := &Engine{
		breakpoints: NewBreakpointStore(),
		stepper:     NewStepper(),
		pauseCh:     make(chan lisp.DebugAction, 1),
		readyCh:     make(chan struct{}),
	}
	for _, opt := range opts {
		opt(e)
	}
	return e
}

// Breakpoints returns the breakpoint store for external management
// (e.g., by a DAP server handling setBreakpoints requests).
func (e *Engine) Breakpoints() *BreakpointStore {
	return e.breakpoints
}

// SetEventCallback sets or replaces the event callback. It is safe to call
// after construction (e.g., when a DAP handler wires itself up).
func (e *Engine) SetEventCallback(cb EventCallback) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.onEvent = cb
	// The new callback has not heard of a pause that began before it. A
	// client that reconnects while the program is paused must learn that,
	// or the program waits for a client that sees it as running
	// (luthersystems/elps#1089).
	e.stopDispatched = false
}

// Enable activates the debugger. Hook calls are only made when enabled.
func (e *Engine) Enable() {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.enabled = true
	e.disconnected = false
}

// Disable deactivates the debugger without detaching it.
func (e *Engine) Disable() {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.enabled = false
	e.disconnected = false
	// Returns are not reported from here on, so the records would go stale.
	e.calls = nil
}

// IsEnabled implements lisp.Debugger.
func (e *Engine) IsEnabled() bool {
	e.mu.Lock()
	defer e.mu.Unlock()
	return e.enabled
}

// IsPaused returns true if the eval goroutine is currently blocked in
// WaitIfPaused.
//
// It goes true *before* the EventStopped callback for that pause has run to
// completion, and callers must not treat it as a signal that the callback
// has finished. Waiting on IsPaused() and then reading state the callback
// produces is a race: there is no happens-before between the two, so the
// read can return the value from before the stop. Wait on something the
// callback itself signals instead.
//
// It cannot be made to mean "the callback has returned". The callback runs
// on the eval goroutine and is allowed to block on its consumer -- the DAP
// server writes the stopped event to the client connection from inside it.
// A consumer that both blocks the callback and waits on IsPaused() would
// deadlock. (Tried; it hangs five dapserver tests, whose pipe writes block
// until the test reads.)
//
// PausedUnannounced is the safe question for "is this a pause nobody has
// been told about", and it is answered without waiting on any consumer.
func (e *Engine) IsPaused() bool {
	e.mu.Lock()
	defer e.mu.Unlock()
	return e.pausedEnv != nil
}

// PausedUnannounced reports whether the eval goroutine is paused *and* no
// EventStopped was handed to a callback for that pause -- so nothing has
// told the consumer about it and it is safe to synthesize a stopped event.
//
// Sampling IsPaused() alone cannot answer this. WaitIfPaused must publish
// the paused state before invoking the callback, because a DAP client
// answers the stopped event with stackTrace/scopes requests served on
// another goroutine, and those call PausedState -- deferring the publish
// would answer them with an empty stack. That leaves a window where the
// engine is paused and the event is in flight, and a consumer polling
// IsPaused() inside it will synthesize a duplicate.
//
// Both fields are written under one lock acquisition, so an observer sees
// either "not paused" or "paused, and the event is already accounted for".
func (e *Engine) PausedUnannounced() bool {
	e.mu.Lock()
	defer e.mu.Unlock()
	return e.pausedEnv != nil && !e.stopDispatched
}

// PausedReason returns why execution is paused, or "" if it is not paused.
func (e *Engine) PausedReason() StopReason {
	e.mu.Lock()
	defer e.mu.Unlock()
	return e.pausedReason
}

// FrameEnvs returns the environment of each frame of the paused call stack.
// Index 0 is the oldest frame, as in lisp.CallStack.Frames. An entry is nil
// when the environment is not known, and the result is nil when execution is
// not paused.
//
// The stack does not hold environments, and they cannot be derived from one
// another: the parent of a function's environment is the scope that defined
// the function, not the scope that called it (luthersystems/elps#1086). So
// the engine records the calling environment at each function entry.
func (e *Engine) FrameEnvs() []*lisp.LEnv {
	e.mu.Lock()
	defer e.mu.Unlock()
	if e.pausedEnv == nil {
		return nil
	}
	frames := e.pausedEnv.Runtime.Stack.Frames
	envs := make([]*lisp.LEnv, len(frames))
	env := e.pausedEnv
	for i := len(frames) - 1; i >= 0; i-- {
		envs[i] = env
		switch {
		case i < len(e.calls) && e.calls[i].matches(frames[i].FID, e.pausedEnv.Runtime):
			env = e.calls[i].caller
		case strings.HasPrefix(frames[i].FID, "<"):
			// A builtin or special operator, <builtin-function ``map''>,
			// runs in the environment of its caller.
		default:
			// A macro, for which there is no entry hook, or a function
			// entered while the debugger was disabled. A frame further
			// out may still have a record.
			env = nil
		}
	}
	return envs
}

// PausedState returns the env and expr where execution is paused, or
// nil if not paused.
func (e *Engine) PausedState() (*lisp.LEnv, *lisp.LVal) {
	e.mu.Lock()
	defer e.mu.Unlock()
	return e.pausedEnv, e.pausedExpr
}

// SignalReady signals that the external consumer has finished its
// configuration (e.g., DAP configurationDone). Embedders waiting on
// ReadyCh() will be unblocked. Safe to call multiple times.
func (e *Engine) SignalReady() {
	e.readyOnce.Do(func() {
		close(e.readyCh)
	})
}

// ReadyCh returns a channel that is closed when SignalReady is called.
// Embedders can select on this to wait for the DAP client to finish
// setting breakpoints before starting evaluation.
func (e *Engine) ReadyCh() <-chan struct{} {
	return e.readyCh
}

// EvalCount returns the number of times OnEval has been called. This is
// useful for tests that need to wait for evaluation to start.
func (e *Engine) EvalCount() int64 {
	return e.evalCount.Load()
}

// OnEval implements lisp.Debugger. Called before each expression with
// a real source location.
func (e *Engine) OnEval(env *lisp.LEnv, expr *lisp.LVal) bool {
	e.evalCount.Add(1)

	e.mu.Lock()
	if e.evaluatingCondition || e.disconnected {
		e.mu.Unlock()
		return false
	}

	e.takeDropStep()

	// Clear lastContinuedKey when we move to a different source line.
	// This allows breakpoints to re-fire when the program loops back.
	if src, ok := expr.Source(); ok && e.lastContinuedKey != "" {
		key := breakpointKey(src.File, src.Line)
		if key != e.lastContinuedKey {
			e.lastContinuedKey = ""
		}
	}

	// Check stop-on-entry (first expression only).
	if e.stopOnEntry {
		e.stopOnEntry = false
		e.stoppedOnEntry = true
		e.mu.Unlock()
		return true
	}

	// Check pause request (from DAP pause command).
	if e.pauseRequested {
		e.mu.Unlock()
		return true
	}
	e.mu.Unlock()

	// Safety net: if stepOutReturned is still set (AfterFunCall didn't
	// consume it), pause here. This handles edge cases where the post-call
	// check in Eval was not reached.
	if e.stepOutReturned {
		e.stepOutReturned = false
		e.stepper.ShouldPausePostCall(len(env.Runtime.Stack.Frames))
		return true
	}

	// Check stepping.
	loc := exprStepLocation(env, expr)
	if e.stepper.ShouldPause(loc) {
		return true
	}

	// Check breakpoints.
	bp := e.breakpoints.Match(exprSourceLoc(expr))
	if bp == nil {
		return false
	}

	// Suppress re-hit on the same line after continue.
	e.mu.Lock()
	if e.lastContinuedKey == bp.key() {
		e.mu.Unlock()
		return false
	}
	e.mu.Unlock()

	// Evaluate condition if present.
	if bp.Condition != "" {
		e.mu.Lock()
		e.evaluatingCondition = true
		e.mu.Unlock()
		result := EvalCondition(env, bp.Condition)
		e.mu.Lock()
		e.evaluatingCondition = false
		e.mu.Unlock()
		if !result {
			return false
		}
	}

	// Check hit count condition. The hit count is incremented under the
	// breakpoint store lock to avoid races.
	e.breakpoints.mu.Lock()
	hitOK := bp.IncrementHitCount()
	e.breakpoints.mu.Unlock()
	if !hitOK {
		return false
	}

	// Handle log points: emit output instead of pausing.
	if bp.LogMessage != "" {
		e.mu.Lock()
		e.evaluatingCondition = true
		e.mu.Unlock()
		output := InterpolateLogMessage(env, bp.LogMessage)
		e.mu.Lock()
		e.evaluatingCondition = false
		// Suppress re-hits on the same line (sub-expressions on the same
		// line would otherwise fire the log point repeatedly).
		e.lastContinuedKey = bp.key()
		cb := e.onEvent
		e.mu.Unlock()
		if cb != nil {
			cb(Event{
				Type:   EventOutput,
				Output: output,
				Env:    env,
				Expr:   expr,
				BP:     bp,
			})
		}
		return false // log points do not pause
	}

	return true
}

// WaitIfPaused implements lisp.Debugger. Blocks the eval goroutine
// until the DAP server sends a resume command.
func (e *Engine) WaitIfPaused(env *lisp.LEnv, expr *lisp.LVal) lisp.DebugAction {
	// Determine stop reason.
	reason := StopStep
	bp := e.breakpoints.Match(exprSourceLoc(expr))
	if bp != nil {
		reason = StopBreakpoint
	}
	if expr.IsError() {
		reason = StopException
	}

	e.mu.Lock()
	e.takeDropStep()
	if e.stoppedOnEntry {
		reason = StopEntry
		e.stoppedOnEntry = false
	}
	if e.pauseRequested {
		reason = e.pauseReason
		e.pauseRequested = false
		e.pauseReason = ""
	}
	if e.disconnected {
		// The client disconnected after OnEval decided to pause here.
		// Nobody is left to resume the program. The check shares the
		// critical section that publishes the pause, so Disconnect either
		// is seen here or finds the pause and resumes it.
		e.mu.Unlock()
		return lisp.DebugContinue
	}
	e.pausedEnv = env
	e.pausedExpr = expr
	e.pausedReason = reason
	e.resumed = false
	// Latch whether this pause gets an EventStopped in the same critical
	// section that publishes it, so no observer can see the pause before it
	// knows an event is coming. Set before the callback runs, never after:
	// the callback may block on the very consumer doing the observing.
	cb := e.onEvent
	e.stopDispatched = cb != nil
	e.mu.Unlock()

	// Notify the DAP server that we're paused.
	if cb != nil {
		cb(Event{
			Type:   EventStopped,
			Reason: reason,
			Env:    env,
			Expr:   expr,
			BP:     bp,
		})
	}

	// Block until a resume command arrives.
	action := <-e.pauseCh

	e.mu.Lock()
	e.pausedEnv = nil
	e.pausedExpr = nil
	e.pausedReason = ""
	// Redundant for correctness -- every pause reassigns the flag before
	// publishing itself -- but keeps the field from reading stale outside a
	// pause, for anyone who later reads it without the pausedEnv conjunction.
	e.stopDispatched = false
	e.mu.Unlock()

	// Suppress breakpoint re-hit on the same source line for all resume
	// actions (continue, step-in, step-over, step-out). Without this,
	// stepping from a breakpoint would immediately re-trigger the same
	// breakpoint, making the debugger appear stuck.
	if src, ok := expr.Source(); ok {
		e.mu.Lock()
		e.lastContinuedKey = breakpointKey(src.File, src.Line)
		e.mu.Unlock()
	}

	// Configure stepper based on action.
	loc := exprStepLocation(env, expr)
	e.mu.Lock()
	gran := e.stepGranularity
	e.stepGranularity = "" // consume
	e.mu.Unlock()
	switch action {
	case lisp.DebugStepInto:
		e.stepper.SetStepInto(loc, gran)
	case lisp.DebugStepOver:
		e.stepper.SetStepOver(loc, gran)
	case lisp.DebugStepOut:
		e.stepper.SetStepOut(loc.Depth)
	default:
		e.stepper.Reset()
	}

	// Clear step-in target unless we're stepping over with an active target
	// (StepOver is the base mode for targeted step-in; OnFunEntry handles
	// the actual target match).
	if action != lisp.DebugStepOver || e.stepInTarget == "" {
		e.stepInTarget = ""
		e.stepInTargetCount = 0
		e.stepInTargetSeen = 0
	}

	// Notify continued.
	e.mu.Lock()
	cb = e.onEvent
	e.mu.Unlock()
	if cb != nil {
		cb(Event{Type: EventContinued})
	}
	return action
}

// SetFunctionBreakpoints replaces the set of function breakpoints.
// Each name should be a function name as the user would type it (e.g., "add"
// or "user:add"). Returns the names that were set.
func (e *Engine) SetFunctionBreakpoints(names []string) []string {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.funBreakpoints = make(map[string]string, len(names))
	result := make([]string, len(names))
	for i, name := range names {
		e.funBreakpoints[name] = name
		result[i] = name
	}
	return result
}

// SaveBreakpoints returns a function that puts the line, function and
// exception breakpoints back as they are now. A server calls it before a
// client changes them. The engine keeps one set for the embedder and the
// clients, so this is how a client's breakpoints end with its connection and
// those of the embedder survive it. What the embedder changes in between is
// put back too.
func (e *Engine) SaveBreakpoints() func() {
	restoreStore := e.breakpoints.save()
	e.mu.Lock()
	defer e.mu.Unlock()
	saved := maps.Clone(e.funBreakpoints)
	return func() {
		restoreStore()
		e.mu.Lock()
		defer e.mu.Unlock()
		e.funBreakpoints = saved
	}
}

// OnFunEntry implements lisp.Debugger. Checks function breakpoints and
// step-in targets (smart step-into), and records the call for FrameEnvs.
//
// It ignores calls that the debugger itself makes, in a breakpoint condition,
// a log message or the debug console. A function breakpoint matched there
// left a pending pause, which stopped the program later at an unrelated line
// (luthersystems/elps#1088).
func (e *Engine) OnFunEntry(env *lisp.LEnv, fun *lisp.LVal, fenv *lisp.LEnv) {
	if fun.Type != lisp.LFun {
		return
	}
	e.mu.Lock()
	if e.evaluatingCondition || e.disconnected {
		// disconnected: the caller's IsEnabled check came just before
		// Disconnect. A pause requested here would wait for the next client.
		e.mu.Unlock()
		return
	}
	e.takeDropStep()
	e.recordCall(len(env.Runtime.Stack.Frames), fun.FID(), env)

	// Build qualified and unqualified names from the function value.
	localName := fun.Str
	if localName == "" {
		localName = fun.FID()
	}
	qualifiedName := localName
	if pkg := fun.Package(); pkg != "" {
		qualifiedName = pkg + ":" + localName
	}

	// Check function breakpoints.
	if len(e.funBreakpoints) > 0 {
		_, matchQualified := e.funBreakpoints[qualifiedName]
		_, matchLocal := e.funBreakpoints[localName]
		if matchQualified || matchLocal {
			e.pauseRequested = true
			e.pauseReason = StopFunctionBreakpoint
			e.mu.Unlock()
			return
		}
	}

	// Check step-in target (smart step-into).
	if e.stepInTarget != "" {
		if qualifiedName == e.stepInTarget || localName == e.stepInTarget {
			if e.stepInTargetSeen >= e.stepInTargetCount {
				e.stepInTarget = ""
				e.stepInTargetSeen = 0
				e.stepInTargetCount = 0
				e.pauseRequested = true
				e.pauseReason = StopStep
				e.mu.Unlock()
				return
			}
			e.stepInTargetSeen++
		}
	}

	e.mu.Unlock()
}

// OnFunReturn implements lisp.Debugger. Detects the step-out condition
// before the frame is popped: if the stepper is in StepOut mode and the
// post-return depth will be less than the recorded depth, set the
// stepOutReturned flag so that AfterFunCall (or OnEval as a safety net)
// can pause at the call-site expression.
func (e *Engine) OnFunReturn(env *lisp.LEnv, fun, result *lisp.LVal) {
	e.mu.Lock()
	evaluating := e.evaluatingCondition
	if !evaluating {
		e.takeDropStep()
		e.dropCalls(len(env.Runtime.Stack.Frames))
	}
	e.mu.Unlock()
	if evaluating || e.stepper.Mode() != StepOut {
		return
	}
	// After Pop(), depth will be currentDepth - 1. Check if that satisfies
	// the step-out condition (postReturnDepth < stepper.depth).
	currentDepth := len(env.Runtime.Stack.Frames)
	postReturnDepth := currentDepth - 1
	if postReturnDepth < e.stepper.Depth() {
		e.stepOutReturned = true
	}
}

// recordCall notes that caller called the function fid, whose frame is at
// depth, counted from 1. The caller holds e.mu.
func (e *Engine) recordCall(depth int, fid string, caller *lisp.LEnv) {
	if depth < 1 {
		return
	}
	for len(e.calls) < depth {
		e.calls = append(e.calls, callRecord{})
	}
	e.dropCalls(depth + 1)
	e.calls[depth-1] = callRecord{fid: fid, caller: caller}
}

// dropCalls forgets the calls at depth and deeper, so that the engine does
// not keep the environments of functions that returned. The caller holds
// e.mu.
func (e *Engine) dropCalls(depth int) {
	if depth >= 1 && depth <= len(e.calls) {
		clear(e.calls[depth-1:])
		e.calls = e.calls[:depth-1]
	}
}

// takeDropStep resets the stepping state if Reconnect asked for it. Every
// hook that reads that state calls it first, on the eval goroutine. The
// caller holds e.mu.
func (e *Engine) takeDropStep() {
	if !e.dropStep {
		return
	}
	e.dropStep = false
	e.stepper.Reset()
	e.stepOutReturned = false
	e.stepInTarget = ""
	e.stepInTargetCount = 0
	e.stepInTargetSeen = 0
}

// AfterFunCall implements lisp.Debugger. Called in Eval after EvalSExpr
// returns. Uses the stepper's ShouldPausePostCall to check if step-out
// should fire at the current (post-pop) depth, and clears the
// stepOutReturned flag.
func (e *Engine) AfterFunCall(env *lisp.LEnv) bool {
	e.mu.Lock()
	e.takeDropStep()
	e.mu.Unlock()
	if !e.stepOutReturned {
		return false
	}
	e.stepOutReturned = false
	depth := len(env.Runtime.Stack.Frames)
	return e.stepper.ShouldPausePostCall(depth)
}

// OnError implements lisp.Debugger. Called when an error condition is
// created. Returns true if execution should pause.
func (e *Engine) OnError(env *lisp.LEnv, lerr *lisp.LVal) bool {
	e.mu.Lock()
	if e.evaluatingCondition {
		e.mu.Unlock()
		return false
	}
	e.mu.Unlock()
	return e.breakpoints.ExceptionBreak() == ExceptionBreakAll
}

// SetStepGranularity sets the stepping granularity for the next step command.
// The value is consumed by WaitIfPaused when configuring the stepper.
// Use "instruction" for expression-level stepping; any other value (including
// empty) defaults to line-level stepping.
func (e *Engine) SetStepGranularity(g string) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.stepGranularity = g
}

// resume gives the paused eval goroutine its action. It does nothing when
// the program is not paused or the pause already has an action.
//
// A client can send such a request without an error on its side: two quick
// presses of F5 send two. An action accepted while the program runs would
// wait in the channel and end the next pause as it began, so that a
// breakpoint is reported and not obeyed, and one more would block the
// client's message loop (luthersystems/elps#1087).
func (e *Engine) resume(action lisp.DebugAction) {
	e.mu.Lock()
	defer e.mu.Unlock()
	if e.pausedEnv == nil || e.resumed {
		return
	}
	e.resumed = true
	// The channel holds one action and each pause takes one, so there is
	// always room, and the send cannot block while mu is held.
	e.pauseCh <- action
}

// Resume continues the paused program. It does nothing when the program is
// not paused.
func (e *Engine) Resume() {
	e.resume(lisp.DebugContinue)
}

// StepInto steps the paused program into the next call. It does nothing when
// the program is not paused.
func (e *Engine) StepInto() {
	e.resume(lisp.DebugStepInto)
}

// StepOver steps the paused program over the next call. It does nothing when
// the program is not paused.
func (e *Engine) StepOver() {
	e.resume(lisp.DebugStepOver)
}

// StepOut runs the paused program until the current function returns. It
// does nothing when the program is not paused.
func (e *Engine) StepOut() {
	e.resume(lisp.DebugStepOut)
}

// RequestPause requests that the eval goroutine pause at the next expression.
// This is used by the DAP pause command. The flag is cleared when the engine
// actually pauses in WaitIfPaused.
func (e *Engine) RequestPause() {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.pauseRequested = true
	e.pauseReason = StopPause
}

// NotifyExit fires an EventExited event to notify the DAP server that the
// program has finished. This should be called from the eval goroutine after
// evaluation completes, while the DAP server is still running.
func (e *Engine) NotifyExit(exitCode int) {
	e.mu.Lock()
	cb := e.onEvent
	e.mu.Unlock()
	if cb != nil {
		cb(Event{Type: EventExited, ExitCode: exitCode})
	}
}

// EvalInContext evaluates all expressions in source in a paused environment,
// returning the last result (progn semantics). Sets the evaluatingCondition
// guard so that the OnEval hook does not re-enter breakpoint logic (which
// would deadlock since EvalInContext runs on the DAP server goroutine, not
// the eval goroutine).
func (e *Engine) EvalInContext(env *lisp.LEnv, source string) *lisp.LVal {
	e.mu.Lock()
	e.evaluatingCondition = true
	e.mu.Unlock()
	defer func() {
		e.mu.Lock()
		e.evaluatingCondition = false
		e.mu.Unlock()
	}()
	return EvalInContext(env, source)
}

// EvalSingleInContext evaluates only the first expression in source in a
// paused environment. Used for hover tooltips where multi-expression
// evaluation is inappropriate. Sets the same evaluatingCondition reentrancy
// guard as EvalInContext.
func (e *Engine) EvalSingleInContext(env *lisp.LEnv, source string) *lisp.LVal {
	e.mu.Lock()
	e.evaluatingCondition = true
	e.mu.Unlock()
	defer func() {
		e.mu.Lock()
		e.evaluatingCondition = false
		e.mu.Unlock()
	}()
	return EvalSingleInContext(env, source)
}

// SetStepInTarget configures targeted step-in. The engine will use StepOver
// mode but pause via OnFunEntry when the Nth matching function is entered.
// count=0 means first match.
func (e *Engine) SetStepInTarget(qualifiedName string, count int) {
	e.mu.Lock()
	defer e.mu.Unlock()
	e.stepInTarget = qualifiedName
	e.stepInTargetCount = count
	e.stepInTargetSeen = 0
}

// exprSourceLoc returns a copy of expr's source location, or nil when expr
// carries none.  lisp.LVal exposes locations by value only (issue #362), so
// callers that need a *token.Location get a private copy.
func exprSourceLoc(expr *lisp.LVal) *token.Location {
	if expr == nil {
		return nil
	}
	if loc, ok := expr.Source(); ok {
		return &loc
	}
	return nil
}

// exprStepLocation builds a StepLocation from the current environment and
// expression, extracting stack depth, source location, and macro expansion ID.
func exprStepLocation(env *lisp.LEnv, expr *lisp.LVal) StepLocation {
	loc := StepLocation{
		Depth: len(env.Runtime.Stack.Frames),
	}
	if expr != nil {
		if src, ok := expr.Source(); ok {
			loc.File = src.File
			loc.Line = src.Line
			loc.Col = src.Col
		}
	}
	if expr != nil {
		loc.IsSExpr = expr.Type == lisp.LSExpr
		if m, ok := expr.MacroExpansion(); ok {
			loc.MacroID = m.ID
		}
	}
	return loc
}

// Disconnect atomically disables the debugger and resumes execution if paused.
func (e *Engine) Disconnect() {
	e.mu.Lock()
	e.disconnected = e.disconnected || e.enabled
	e.enabled = false
	e.calls = nil
	// A pause that this client asked for must not stop a later client.
	e.pauseRequested = false
	e.pauseReason = ""
	e.stoppedOnEntry = false
	e.mu.Unlock()
	e.Resume()
}

// Reconnect enables the debugger again after Disconnect. A server that
// accepts one client after another calls it for each, because Disconnect
// left the engine disabled and the breakpoints of every later client were
// accepted and never hit (luthersystems/elps#1089). An engine that the
// embedder disabled, or never enabled, stays as it is.
//
// It also drops the unfinished step of the client before it, which would stop
// the program for a client that did not ask for it. Breakpoints stay, because
// the embedder may have set them: see SaveBreakpoints. A pause that the
// embedder requested while no client was connected stays too.
func (e *Engine) Reconnect() {
	e.mu.Lock()
	defer e.mu.Unlock()
	if e.disconnected {
		e.lastContinuedKey = ""
		e.dropStep = true
		e.enabled = true
		e.disconnected = false
	}
}
