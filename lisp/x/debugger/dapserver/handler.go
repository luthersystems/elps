// Copyright © 2018 The ELPS authors

package dapserver

import (
	"encoding/json"
	"fmt"
	"log"
	"regexp"
	"strings"
	"sync"

	"github.com/google/go-dap"
	"github.com/luthersystems/elps/internal/funraw"
	"github.com/luthersystems/elps/lisp"
	"github.com/luthersystems/elps/lisp/x/debugger"
)

// scopeRef constants encode scope type into variable references.
// The frame index is embedded: ref = base + frameIndex.
// variableRefBase is used for structured variable expansion (lists, maps, etc.).
//
// Reference space layout:
//
//	1000-2999: Local scopes (scopeLocalBase + frameID)
//	3000-3999: Package scopes (scopePackageBase + frameID)
//	4000-4999: Macro Expansion scopes (scopeMacroBase + frameID)
//	5000-9999: Structured variable expansion (variableRefBase, dynamic)
//	10000+:    Custom scope providers (customScopeBase + providerIdx*customScopeStride + frameID)
const (
	scopeLocalBase    = 1000
	scopePackageBase  = 3000
	scopeMacroBase    = 4000
	variableRefBase   = 5000
	customScopeBase   = 10000
	customScopeStride = 1000 // max frames per provider
)

// handler dispatches incoming DAP messages to the appropriate method.
type handler struct {
	server *Server
	engine *debugger.Engine

	mu              sync.Mutex
	initialized     bool
	stopOnEntry     bool // client's stopOnEntry preference from attach/launch args
	stopOnEntrySet  bool // true if client sent attach/launch with stopOnEntry preference
	stoppedSent     bool // true if a stopped event has been sent via the event callback
	skipBuiltins    bool // auto step-over builtins on untargeted step-in (default true)
	lastStopWasStep bool // true if the most recent stop was from a step operation

	// frameEnvs caches the environments for each stack frame when paused.
	// Indexed by frame ID (1-based, most recent first).
	frameEnvs map[int]*lisp.LEnv

	// varRefs maps variable reference IDs to LVal pointers for structured
	// variable expansion (lists, sorted-maps, arrays, tagged values).
	// Cleared when execution resumes (LVal pointers only valid while paused).
	varRefs    map[int]*lisp.LVal
	nextVarRef int

	// customVarRefs maps reference IDs to ScopeVariable children for
	// drill-down into custom scope provider variables.
	// Cleared when execution resumes.
	customVarRefs    map[int][]debugger.ScopeVariable
	nextCustomVarRef int

	// stepInTargets caches the targets from the last stepInTargets request.
	// Maps target ID → target info (function name, occurrence index).
	stepInTargets map[int]stepInTargetInfo
	nextTargetID  int

	// mapKeyFilter is a compiled regex for filtering sorted-map entries by key
	// in the Variables pane. Set via "/filter <regex>" in the debug console.
	// nil means no filter (show all entries). Protected by mu.
	mapKeyFilter *regexp.Regexp

	// clientSupportsInvalidatedEvent tracks whether the client declared
	// support for the InvalidatedEvent in its InitializeRequestArguments.
	clientSupportsInvalidatedEvent bool

	// restoreBreakpoints puts back the breakpoints from before this client's
	// first change, or is nil if it changed none. Only the message loop uses
	// it.
	restoreBreakpoints func()
}

type stepInTargetInfo struct {
	qualifiedName string
	occurrence    int // 0-based: which call to this function (for same-name disambiguation)
}

func newHandler(s *Server, e *debugger.Engine) *handler {
	h := &handler{
		server:       s,
		engine:       e,
		skipBuiltins: true,
	}
	// Wire the engine's event callback to forward events to the DAP client.
	e.SetEventCallback(func(evt debugger.Event) {
		switch evt.Type {
		case debugger.EventStopped:
			h.mu.Lock()
			h.stoppedSent = true
			h.mu.Unlock()
			var bpIDs []int
			if evt.BP != nil {
				bpIDs = []int{evt.BP.ID}
			}
			h.sendStoppedEvent(evt.Reason, bpIDs)
		case debugger.EventContinued:
			h.mu.Lock()
			// The environments belong to the running program again: a late
			// request must not read them from this goroutine.
			h.frameEnvs = nil
			h.varRefs = nil
			h.nextVarRef = 0
			h.customVarRefs = nil
			h.nextCustomVarRef = 0
			h.stepInTargets = nil
			h.nextTargetID = 0
			h.mu.Unlock()
		case debugger.EventOutput:
			h.sendOutputEvent(evt.Output)
		case debugger.EventExited:
			// Guard against server already closed (e.g., disconnect raced).
			select {
			case <-h.server.done:
				return
			default:
			}
			h.sendExitedEvent(evt.ExitCode)
			h.sendTerminatedEvent()
			h.server.close()
		}
	})
	return h
}

// send sends a DAP message and logs any write error.
func (h *handler) send(msg dap.Message) {
	if err := h.server.send(msg); err != nil {
		log.Printf("dap: send error: %v", err)
	}
}

func (h *handler) handle(msg dap.Message) {
	switch req := msg.(type) {
	case *dap.InitializeRequest:
		h.onInitialize(req)
	case *dap.SetBreakpointsRequest:
		h.onSetBreakpoints(req)
	case *dap.SetFunctionBreakpointsRequest:
		h.onSetFunctionBreakpoints(req)
	case *dap.SetExceptionBreakpointsRequest:
		h.onSetExceptionBreakpoints(req)
	case *dap.ConfigurationDoneRequest:
		h.onConfigurationDone(req)
	case *dap.ThreadsRequest:
		h.onThreads(req)
	case *dap.StackTraceRequest:
		h.onStackTrace(req)
	case *dap.ScopesRequest:
		h.onScopes(req)
	case *dap.VariablesRequest:
		h.onVariables(req)
	case *dap.ContinueRequest:
		h.onContinue(req)
	case *dap.NextRequest:
		h.onNext(req)
	case *dap.StepInRequest:
		h.onStepIn(req)
	case *dap.StepInTargetsRequest:
		h.onStepInTargets(req)
	case *dap.StepOutRequest:
		h.onStepOut(req)
	case *dap.SetVariableRequest:
		h.onSetVariable(req)
	case *dap.EvaluateRequest:
		h.onEvaluate(req)
	case *dap.CompletionsRequest:
		h.onCompletions(req)
	case *dap.AttachRequest:
		h.onAttach(req)
	case *dap.LaunchRequest:
		h.onLaunch(req)
	case *dap.PauseRequest:
		h.onPause(req)
	case *dap.SourceRequest:
		h.onSource(req)
	case *dap.DisconnectRequest:
		h.onDisconnect(req)
	default:
		log.Printf("dap: unhandled message type: %T", msg)
	}
}

func (h *handler) onInitialize(req *dap.InitializeRequest) {
	h.mu.Lock()
	h.initialized = true
	h.clientSupportsInvalidatedEvent = req.Arguments.SupportsInvalidatedEvent
	h.mu.Unlock()
	h.engine.Reconnect()

	resp := &dap.InitializeResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	resp.Body = dap.Capabilities{
		SupportsConfigurationDoneRequest:  true,
		SupportsFunctionBreakpoints:       true,
		SupportsConditionalBreakpoints:    true,
		SupportsHitConditionalBreakpoints: true,
		SupportsLogPoints:                 true,
		SupportsSetVariable:               true,
		SupportsEvaluateForHovers:         true,
		SupportTerminateDebuggee:          true,
		SupportsSteppingGranularity:       true,
		SupportsStepInTargetsRequest:      true,
		SupportsCompletionsRequest:        true,
		CompletionTriggerCharacters:       []string{"(", ":", "'", "/"},
		ExceptionBreakpointFilters: []dap.ExceptionBreakpointsFilter{
			{
				Filter:  "all",
				Label:   "All Exceptions",
				Default: false,
			},
		},
	}
	h.send(resp)

	// Send initialized event to tell the client it can send configuration.
	h.send(&dap.InitializedEvent{
		Event: h.newEvent("initialized"),
	})
}

// saveBreakpoints runs before each change this client makes to breakpoints.
func (h *handler) saveBreakpoints() {
	if h.restoreBreakpoints == nil {
		h.restoreBreakpoints = h.engine.SaveBreakpoints()
	}
}

// dropBreakpoints ends the breakpoints of this client. It runs when the
// client disconnects and also when its connection is lost: nobody is left to
// resume the program at them, and the next client cannot see them.
func (h *handler) dropBreakpoints() {
	if h.restoreBreakpoints != nil {
		h.restoreBreakpoints()
		h.restoreBreakpoints = nil
	}
}

func (h *handler) onSetBreakpoints(req *dap.SetBreakpointsRequest) {
	file := req.Arguments.Source.Path
	if file == "" {
		file = req.Arguments.Source.Name
	}

	specs := make([]debugger.BreakpointSpec, len(req.Arguments.Breakpoints))
	for i, bp := range req.Arguments.Breakpoints {
		specs[i] = debugger.BreakpointSpec{
			Line:         bp.Line,
			Condition:    bp.Condition,
			HitCondition: bp.HitCondition,
			LogMessage:   bp.LogMessage,
		}
	}

	h.saveBreakpoints()
	bps := h.engine.Breakpoints().SetForFileSpecs(file, specs)

	resp := &dap.SetBreakpointsResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	resp.Body.Breakpoints = translateBreakpoints(bps)
	h.send(resp)
}

func (h *handler) onSetFunctionBreakpoints(req *dap.SetFunctionBreakpointsRequest) {
	names := make([]string, len(req.Arguments.Breakpoints))
	for i, fb := range req.Arguments.Breakpoints {
		names[i] = fb.Name
	}

	h.saveBreakpoints()
	set := h.engine.SetFunctionBreakpoints(names)

	resp := &dap.SetFunctionBreakpointsResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	bps := make([]dap.Breakpoint, len(set))
	for i, name := range set {
		bps[i] = dap.Breakpoint{
			Id:       i + 1,
			Verified: true,
			Source:   &dap.Source{Name: name},
		}
	}
	resp.Body.Breakpoints = bps
	h.send(resp)
}

func (h *handler) onSetExceptionBreakpoints(req *dap.SetExceptionBreakpointsRequest) {
	mode := debugger.ExceptionBreakNever
	for _, filter := range req.Arguments.Filters {
		if filter == "all" {
			mode = debugger.ExceptionBreakAll
		}
	}
	h.saveBreakpoints()
	h.engine.Breakpoints().SetExceptionBreak(mode)

	resp := &dap.SetExceptionBreakpointsResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)
}

func (h *handler) onConfigurationDone(req *dap.ConfigurationDoneRequest) {
	resp := &dap.ConfigurationDoneResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)

	// Signal that the client has finished configuration (breakpoints set).
	h.engine.SignalReady()

	// If the eval goroutine already paused (e.g., stopOnEntry fired before
	// the client connected), handle according to client preference:
	// - If client sent attach/launch with stopOnEntry:false, resume silently
	// - Otherwise, send the stopped event (late-connect case)
	// PausedUnannounced, not IsPaused. The engine publishes the paused state
	// before it hands the stopped event to our callback, so IsPaused() is
	// true for a window in which the event is already in flight -- landing
	// here inside that window would send the client a second stopped event
	// for the same pause. PausedUnannounced excludes it.
	//
	// stoppedSent is still needed for the pause the engine announced to a
	// callback installed before this handler existed. Read it under the same
	// lock acquisition rather than sampling separately.
	//
	// Lock order h.mu -> engine.mu is safe: the engine always releases its
	// own mutex before invoking a callback (see WaitIfPaused), so it never
	// holds engine.mu while acquiring h.mu.
	h.mu.Lock()
	alreadySent := h.stoppedSent
	clientSet := h.stopOnEntrySet
	clientStopOnEntry := h.stopOnEntry
	unannounced := h.engine.PausedUnannounced()
	h.mu.Unlock()
	if !alreadySent && unannounced {
		// stopOnEntry is about the entry pause only. A client that
		// reconnects while the program is paused at a breakpoint must see
		// that pause, whatever its launch settings say.
		reason := h.engine.PausedReason()
		if reason == debugger.StopEntry && clientSet && !clientStopOnEntry {
			h.engine.Resume()
		} else {
			h.sendStoppedEvent(reason, nil)
		}
	}
}

func (h *handler) onThreads(req *dap.ThreadsRequest) {
	resp := &dap.ThreadsResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	resp.Body.Threads = []dap.Thread{
		{Id: elpsThreadID, Name: "ELPS Main"},
	}
	h.send(resp)
}

func (h *handler) onStackTrace(req *dap.StackTraceRequest) {
	env, pausedExpr := h.engine.PausedState()

	resp := &dap.StackTraceResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	if env == nil {
		resp.Body.StackFrames = []dap.StackFrame{}
		h.send(resp)
		return
	}

	frames := translateStackFrames(env.Runtime.Stack, pausedExpr, h.engine.SourceRoot(), env)
	resp.Body.TotalFrames = len(frames)

	// Apply paging. The numbers come from the client, and a panic here ends
	// the process that hosts the debugger, so both are clamped to the frames
	// that exist (luthersystems/elps#1090).
	start := min(max(req.Arguments.StartFrame, 0), len(frames))
	page := frames[start:]
	if levels := req.Arguments.Levels; levels > 0 && levels < len(page) {
		page = page[:levels]
	}
	resp.Body.StackFrames = page

	// Cache frame environments for variable inspection.
	h.cacheFrameEnvs()

	h.send(resp)
}

// cacheFrameEnvs maps frame IDs to the environments of the paused stack.
// Frame IDs must match translateStackFrames: the top stack frame (most
// recent call) gets Id = len(Stack.Frames), and deeper frames count down
// to 1.
func (h *handler) cacheFrameEnvs() {
	envs := h.engine.FrameEnvs()
	h.mu.Lock()
	defer h.mu.Unlock()
	h.frameEnvs = make(map[int]*lisp.LEnv, len(envs))
	for i, env := range envs {
		if env != nil {
			h.frameEnvs[i+1] = env
		}
	}
}

func (h *handler) onScopes(req *dap.ScopesRequest) {
	resp := &dap.ScopesResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	frameID := req.Arguments.FrameId
	scopes := []dap.Scope{
		{
			Name:               "Local",
			VariablesReference: scopeLocalBase + frameID,
			Expensive:          false,
		},
		{
			Name:               "Package",
			VariablesReference: scopePackageBase + frameID,
			Expensive:          true,
		},
	}

	// Add "Macro Expansion" scope when the top frame's paused expression
	// has macro expansion info. Frame IDs count up to the top frame.
	env, pausedExpr := h.engine.PausedState()
	if env != nil && frameID == len(env.Runtime.Stack.Frames) {
		if _, ok := pausedExpr.MacroExpansion(); ok {
			scopes = append(scopes, dap.Scope{
				Name:               "Macro Expansion",
				VariablesReference: scopeMacroBase + frameID,
				Expensive:          false,
			})
		}
	}

	for i, p := range h.engine.ScopeProviders() {
		scopes = append(scopes, dap.Scope{
			Name:               p.Name(),
			VariablesReference: customScopeBase + i*customScopeStride + frameID,
			Expensive:          p.Expensive(),
		})
	}

	resp.Body.Scopes = scopes
	h.send(resp)
}

func (h *handler) onVariables(req *dap.VariablesRequest) {
	resp := &dap.VariablesResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	ref := req.Arguments.VariablesReference

	allocRef := func(v *lisp.LVal) int {
		h.mu.Lock()
		defer h.mu.Unlock()
		return h.allocVarRef(v)
	}

	switch {
	case ref >= customScopeBase:
		// Custom scope provider or child variable drill-down.
		h.mu.Lock()
		children := h.customVarRefs[ref]
		h.mu.Unlock()
		if children != nil {
			// Expanding a cached ScopeVariable's children.
			resp.Body.Variables = h.translateScopeVariables(children)
		} else {
			// Top-level: decode provider index and call Variables().
			providerIdx := (ref - customScopeBase) / customScopeStride
			frameID := (ref - customScopeBase) % customScopeStride
			providers := h.engine.ScopeProviders()
			if providerIdx < len(providers) {
				env := h.getFrameEnv(frameID)
				if env != nil {
					vars := providers[providerIdx].Variables(env)
					resp.Body.Variables = h.translateScopeVariables(vars)
				}
			}
		}
	case ref >= variableRefBase:
		// Expand a structured variable (list, map, array, tagged, native).
		h.mu.Lock()
		parent := h.varRefs[ref]
		filter := h.mapKeyFilter
		h.mu.Unlock()
		if parent != nil {
			resp.Body.Variables = expandVariable(parent, allocRef, h.engine, filter)
		}
	case ref >= scopeMacroBase && ref < variableRefBase:
		// Macro Expansion scope.
		_, pausedExpr := h.engine.PausedState()
		if pausedExpr != nil {
			bindings := debugger.InspectMacroExpansion(pausedExpr)
			resp.Body.Variables = translateVariables(bindings, allocRef, h.engine)
		}
	case ref >= scopePackageBase:
		frameID := ref - scopePackageBase
		env := h.getFrameEnv(frameID)
		if env != nil && env.Runtime.Package != nil {
			pkg := env.Runtime.Package
			var bindings []debugger.ScopeBinding
			for _, name := range pkg.SymbolNames() {
				v := pkg.Get(lisp.Symbol(name))
				if !v.IsError() {
					bindings = append(bindings, debugger.ScopeBinding{Name: name, Value: v})
				}
			}
			resp.Body.Variables = translateVariables(bindings, allocRef, h.engine)
		}
	case ref >= scopeLocalBase:
		frameID := ref - scopeLocalBase
		env := h.getFrameEnv(frameID)
		if env != nil {
			bindings := debugger.InspectFunctionLocals(env)
			resp.Body.Variables = translateVariables(bindings, allocRef, h.engine)
		}
	}

	// Apply pagination (Start/Count) from the client.
	vars := resp.Body.Variables
	if start := req.Arguments.Start; start > 0 {
		if start < len(vars) {
			vars = vars[start:]
		} else {
			vars = []dap.Variable{}
		}
	}
	if count := req.Arguments.Count; count > 0 && count < len(vars) {
		vars = vars[:count]
	}
	if vars == nil {
		vars = []dap.Variable{}
	}
	resp.Body.Variables = vars

	h.send(resp)
}

func (h *handler) getFrameEnv(frameID int) *lisp.LEnv {
	h.mu.Lock()
	defer h.mu.Unlock()
	if h.frameEnvs == nil {
		return nil
	}
	return h.frameEnvs[frameID]
}

// allocVarRef assigns a variable reference ID for structured types that
// support drill-down. Returns 0 if the value has no expandable children.
// Must be called with h.mu held.
func (h *handler) allocVarRef(v *lisp.LVal) int {
	if !hasChildren(v, h.engine) {
		return 0
	}
	if h.varRefs == nil {
		h.varRefs = make(map[int]*lisp.LVal)
	}
	id := variableRefBase + h.nextVarRef
	h.nextVarRef++
	h.varRefs[id] = v
	return id
}

// translateScopeVariables converts ScopeVariable slices to DAP variables,
// allocating custom var refs for children that support drill-down.
func (h *handler) translateScopeVariables(vars []debugger.ScopeVariable) []dap.Variable {
	result := make([]dap.Variable, len(vars))
	for i, v := range vars {
		result[i] = dap.Variable{
			Name:               v.Name,
			Value:              v.Value,
			Type:               v.Type,
			VariablesReference: h.allocCustomVarRef(v.Children),
		}
	}
	return result
}

// allocCustomVarRef stores children in customVarRefs and returns a reference
// ID for drill-down. Returns 0 if children is nil/empty (leaf variable).
func (h *handler) allocCustomVarRef(children []debugger.ScopeVariable) int {
	if len(children) == 0 {
		return 0
	}
	h.mu.Lock()
	defer h.mu.Unlock()
	if h.customVarRefs == nil {
		h.customVarRefs = make(map[int][]debugger.ScopeVariable)
	}
	// Allocate refs in a range that won't collide with scope-level refs.
	// Scope-level refs are customScopeBase + providerIdx*stride + frameID,
	// which stays small. Child refs start at a high offset.
	id := customScopeBase + 900000 + h.nextCustomVarRef
	h.nextCustomVarRef++
	h.customVarRefs[id] = children
	return id
}

// hasChildren returns true if the LVal has expandable child elements.
func hasChildren(v *lisp.LVal, eng *debugger.Engine) bool {
	if v == nil {
		return false
	}
	switch v.Type {
	case lisp.LSExpr:
		return !v.IsNil()
	case lisp.LSortMap:
		return v.Len() > 0
	case lisp.LArray:
		return v.Len() > 0
	case lisp.LTaggedVal:
		return len(v.Cells) > 0
	case lisp.LNative:
		return eng != nil && len(eng.NativeChildren(v.Native)) > 0
	default:
		return false
	}
}

func (h *handler) onContinue(req *dap.ContinueRequest) {
	resp := &dap.ContinueResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	resp.Body.AllThreadsContinued = true
	h.send(resp)
	h.engine.Resume()
}

func (h *handler) onNext(req *dap.NextRequest) {
	resp := &dap.NextResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)
	h.engine.SetStepGranularity(string(req.Arguments.Granularity))
	h.engine.StepOver()
}

func (h *handler) onStepIn(req *dap.StepInRequest) {
	resp := &dap.StepInResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)

	if req.Arguments.TargetId > 0 {
		h.mu.Lock()
		target, ok := h.stepInTargets[req.Arguments.TargetId]
		h.mu.Unlock()
		if ok {
			h.engine.SetStepInTarget(target.qualifiedName, target.occurrence)
			h.engine.SetStepGranularity(string(req.Arguments.Granularity))
			h.engine.StepOver() // StepOver as base mode; OnFunEntry handles the target pause
			return
		}
	}
	// No target or invalid target — check if paused on a builtin call.
	// Only skip when the stop was NOT from stepping (e.g., breakpoint or
	// entry), so that sub-expression stepping is not disrupted.
	h.mu.Lock()
	skip := h.skipBuiltins
	stepping := h.lastStopWasStep
	h.mu.Unlock()
	if skip && !stepping {
		env, pausedExpr := h.engine.PausedState()
		if env != nil && pausedExpr != nil && isBuiltinCall(env, pausedExpr) {
			h.engine.SetStepGranularity(string(req.Arguments.Granularity))
			h.engine.StepOver()
			return
		}
	}
	// Regular step-in.
	h.engine.SetStepGranularity(string(req.Arguments.Granularity))
	h.engine.StepInto()
}

func (h *handler) onStepOut(req *dap.StepOutRequest) {
	resp := &dap.StepOutResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)
	h.engine.SetStepGranularity(string(req.Arguments.Granularity))
	h.engine.StepOut()
}

func (h *handler) onEvaluate(req *dap.EvaluateRequest) {
	resp := &dap.EvaluateResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	env, _ := h.engine.PausedState()
	if env == nil {
		resp.Success = false
		resp.Message = "not paused"
		h.send(resp)
		return
	}

	// Use the frame env if specified.
	if req.Arguments.FrameId > 0 {
		if fenv := h.getFrameEnv(req.Arguments.FrameId); fenv != nil {
			env = fenv
		}
	}

	// Intercept /help command.
	if handled := h.handleHelpCommand(req); handled {
		return
	}

	// Intercept /filter commands before evaluation.
	if handled := h.handleFilterCommand(req); handled {
		return
	}

	// Intercept custom slash commands registered by embedders.
	if handled := h.handleSlashCommand(req); handled {
		return
	}

	// Context-aware evaluation: hover uses a child env and single-expression
	// eval to minimize side effects. The child env inherits all bindings via
	// scope chain lookup but any scope-level writes stay in the child.
	// Note: package-level mutations (via set) still reach Runtime.Package
	// since it is shared; the child env isolates only scope-level bindings.
	// All other contexts use the direct env with multi-expression eval
	// (progn semantics).
	var result *lisp.LVal
	if req.Arguments.Context == "hover" {
		child := lisp.NewEnv(env)
		child.Runtime = env.Runtime
		result = h.engine.EvalSingleInContext(child, req.Arguments.Expression)
	} else {
		result = h.engine.EvalInContext(env, req.Arguments.Expression)
	}

	if result.IsError() {
		resp.Success = false
		resp.Message = debugger.FormatValueWith(result, h.engine)
	} else {
		resp.Body.Result = debugger.FormatValueWith(result, h.engine)
		resp.Body.Type = lvalTypeName(result)
		h.mu.Lock()
		resp.Body.VariablesReference = h.allocVarRef(result)
		h.mu.Unlock()
		indexed, named := childInfo(result)
		if indexed > 0 {
			resp.Body.IndexedVariables = indexed
		}
		if named > 0 {
			resp.Body.NamedVariables = named
		}
	}
	h.send(resp)
}

// onSetVariable handles the DAP setVariable request. It evaluates the new
// value expression in the paused environment and updates the named binding
// in the appropriate scope (local or package).
func (h *handler) onSetVariable(req *dap.SetVariableRequest) {
	resp := &dap.SetVariableResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	env, _ := h.engine.PausedState()
	if env == nil {
		resp.Success = false
		resp.Message = "not paused"
		h.send(resp)
		return
	}

	ref := req.Arguments.VariablesReference
	name := req.Arguments.Name
	valueExpr := req.Arguments.Value

	// A Locals edit writes a lexical binding and nothing else.  LEnv.Update
	// sends a package-qualified name (pkg:x) straight to that package, past
	// the lisp seal (it is a trusted Go API), so a client-supplied qualified
	// name must not reach it from here.  Refuse before evaluating the value
	// so a rejected request has no side effects.
	if ref >= scopeLocalBase && ref < scopePackageBase && strings.IndexByte(name, ':') > 0 {
		resp.Success = false
		resp.Message = "cannot set package-qualified name in local scope: " + name
		h.send(resp)
		return
	}

	// Parse and evaluate the new value expression.
	result := h.engine.EvalSingleInContext(env, valueExpr)
	if result.IsError() {
		resp.Success = false
		resp.Message = "failed to evaluate value: " + debugger.FormatValueWith(result, h.engine)
		h.send(resp)
		return
	}

	// Determine scope and update the binding.
	var updateErr *lisp.LVal
	switch {
	case ref >= scopePackageBase && ref < scopeMacroBase:
		// Package scope: update the symbol directly in the package.
		frameID := ref - scopePackageBase
		fenv := h.getFrameEnv(frameID)
		if fenv == nil || fenv.Runtime.Package == nil {
			resp.Success = false
			resp.Message = "invalid frame for package scope"
			h.send(resp)
			return
		}
		updateErr = fenv.Runtime.Package.Update(lisp.Symbol(name), result)
	case ref >= scopeLocalBase && ref < scopePackageBase:
		// Local scope: walk the env chain to find and update the binding.
		frameID := ref - scopeLocalBase
		fenv := h.getFrameEnv(frameID)
		if fenv == nil {
			resp.Success = false
			resp.Message = "invalid frame for local scope"
			h.send(resp)
			return
		}
		updateErr = fenv.Update(lisp.Symbol(name), result)
	default:
		resp.Success = false
		resp.Message = "setVariable not supported for this scope"
		h.send(resp)
		return
	}

	if updateErr.IsError() {
		resp.Success = false
		resp.Message = "failed to update variable: " + debugger.FormatValueWith(updateErr, h.engine)
		h.send(resp)
		return
	}

	resp.Body.Value = debugger.FormatValueWith(result, h.engine)
	resp.Body.Type = lvalTypeName(result)
	h.mu.Lock()
	resp.Body.VariablesReference = h.allocVarRef(result)
	h.mu.Unlock()
	h.send(resp)
}

// handleHelpCommand checks if the evaluate expression is "/help" and returns
// a formatted table of all available commands. Returns true if handled.
func (h *handler) handleHelpCommand(req *dap.EvaluateRequest) bool {
	expr := strings.TrimSpace(req.Arguments.Expression)
	if expr != "/help" {
		return false
	}

	resp := &dap.EvaluateResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	// Collect all commands: built-ins + engine-registered.
	type cmdInfo struct {
		name string
		desc string
	}
	cmds := []cmdInfo{
		{name: "filter", desc: "Filter map keys by regex"},
		{name: "help", desc: "Show available commands"},
	}
	descs := h.engine.CommandDescriptions()
	for _, name := range h.engine.CommandNames() {
		cmds = append(cmds, cmdInfo{name: name, desc: descs[name]})
	}

	// Find the longest command name for alignment.
	maxLen := 0
	for _, c := range cmds {
		if len(c.name) > maxLen {
			maxLen = len(c.name)
		}
	}

	var b strings.Builder
	b.WriteString("Available commands:")
	for _, c := range cmds {
		fmt.Fprintf(&b, "\n  /%-*s", maxLen, c.name)
		if c.desc != "" {
			b.WriteString("  " + c.desc)
		}
	}

	resp.Body.Result = b.String()
	h.send(resp)
	return true
}

// handleFilterCommand checks if the evaluate expression is a /filter command
// and handles it. Returns true if the command was handled, false otherwise.
// /filter <regex> sets a map key filter; /filter (no args) clears it.
func (h *handler) handleFilterCommand(req *dap.EvaluateRequest) bool {
	expr := strings.TrimSpace(req.Arguments.Expression)
	if expr != "/filter" && !strings.HasPrefix(expr, "/filter ") {
		return false
	}

	resp := &dap.EvaluateResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	pattern := strings.TrimSpace(strings.TrimPrefix(expr, "/filter"))
	if pattern == "" {
		// Clear filter.
		h.mu.Lock()
		h.mapKeyFilter = nil
		h.mu.Unlock()
		resp.Body.Result = "filter cleared"
		h.send(resp)
		h.sendInvalidatedVariables()
		return true
	}

	// Compile the regex.
	re, err := regexp.Compile(pattern)
	if err != nil {
		resp.Success = false
		resp.Message = fmt.Sprintf("invalid regex: %v", err)
		h.send(resp)
		return true
	}

	h.mu.Lock()
	h.mapKeyFilter = re
	h.mu.Unlock()
	resp.Body.Result = "filter set: " + pattern
	h.send(resp)
	h.sendInvalidatedVariables()
	return true
}

// handleSlashCommand checks if the evaluate expression is a registered
// custom slash command and dispatches it. Returns true if handled.
func (h *handler) handleSlashCommand(req *dap.EvaluateRequest) bool {
	expr := strings.TrimSpace(req.Arguments.Expression)
	if !strings.HasPrefix(expr, "/") {
		return false
	}

	// Parse "/name args" — name is the first word after "/".
	cmd := strings.TrimPrefix(expr, "/")
	name, args, _ := strings.Cut(cmd, " ")
	args = strings.TrimSpace(args)

	handler := h.engine.Command(name)
	if handler == nil {
		return false
	}

	resp := &dap.EvaluateResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	response, refresh, err := handler(args)
	if err != nil {
		resp.Success = false
		resp.Message = err.Error()
		h.send(resp)
		return true
	}

	resp.Body.Result = response
	h.send(resp)
	if refresh {
		h.sendInvalidatedVariables()
	}
	return true
}

func (h *handler) onCompletions(req *dap.CompletionsRequest) {
	resp := &dap.CompletionsResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	env, _ := h.engine.PausedState()
	if env == nil {
		// Return empty list when not paused (VS Code handles this gracefully).
		resp.Body.Targets = []dap.CompletionItem{}
		h.send(resp)
		return
	}

	// Use the frame env if specified.
	if req.Arguments.FrameId > 0 {
		if fenv := h.getFrameEnv(req.Arguments.FrameId); fenv != nil {
			env = fenv
		}
	}

	// Slash command completions: when the text starts with "/", offer
	// built-in and registered command names instead of Lisp completions.
	text := strings.TrimSpace(req.Arguments.Text)
	if strings.HasPrefix(text, "/") {
		resp.Body.Targets = h.completeCommands(text)
		h.send(resp)
		return
	}

	prefix := debugger.ExtractPrefix(req.Arguments.Text, req.Arguments.Column)
	candidates := debugger.CompleteInContext(env, prefix)

	items := make([]dap.CompletionItem, len(candidates))
	for i, c := range candidates {
		items[i] = dap.CompletionItem{
			Label:  c.Label,
			Type:   dap.CompletionItemType(c.Type),
			Detail: c.Detail,
		}
	}
	resp.Body.Targets = items
	h.send(resp)
}

// completeCommands returns completion items for slash commands matching the
// given text (which starts with "/"). Includes the built-in /filter and /help
// commands and all registered custom commands with their descriptions.
func (h *handler) completeCommands(text string) []dap.CompletionItem {
	prefix := strings.TrimPrefix(text, "/")

	type cmdEntry struct {
		name   string
		detail string
	}
	// Built-in commands.
	all := []cmdEntry{
		{name: "filter", detail: "Filter map keys by regex"},
		{name: "help", detail: "Show available commands"},
	}
	// Registered custom commands (with descriptions).
	descs := h.engine.CommandDescriptions()
	for _, name := range h.engine.CommandNames() {
		all = append(all, cmdEntry{name: name, detail: descs[name]})
	}

	var items []dap.CompletionItem
	for _, cmd := range all {
		if strings.HasPrefix(cmd.name, prefix) {
			items = append(items, dap.CompletionItem{
				Label:  "/" + cmd.name,
				Type:   "function",
				Detail: cmd.detail,
			})
		}
	}
	return items
}

func (h *handler) onAttach(req *dap.AttachRequest) {
	resp := &dap.AttachResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)

	h.applyLaunchConfig(parseLaunchConfig(req.Arguments))
}

func (h *handler) onLaunch(req *dap.LaunchRequest) {
	resp := &dap.LaunchResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)

	h.applyLaunchConfig(parseLaunchConfig(req.Arguments))
}

// applyLaunchConfig applies parsed launch/attach configuration to the
// handler and engine.
func (h *handler) applyLaunchConfig(cfg launchConfig) {
	h.mu.Lock()
	h.stopOnEntry = cfg.StopOnEntry
	h.stopOnEntrySet = true
	if cfg.SkipBuiltins != nil {
		h.skipBuiltins = *cfg.SkipBuiltins
	}
	h.mu.Unlock()
	h.engine.SetStopOnEntry(cfg.StopOnEntry)
	if cfg.SourceRoot != "" {
		h.engine.SetSourceRoot(cfg.SourceRoot)
	}
}

func (h *handler) onPause(req *dap.PauseRequest) {
	// Arm the engine BEFORE acknowledging. A client that receives a
	// successful pause response is entitled to assume the request has taken
	// effect; replying first leaves a window in which a short-lived program
	// can run to completion and terminate without ever stopping, even though
	// the client was told the pause succeeded.
	h.engine.RequestPause()

	resp := &dap.PauseResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)
}

func (h *handler) onSource(req *dap.SourceRequest) {
	resp := &dap.SourceResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)

	// Try source reference first (integer ID for virtual sources).
	if ref := req.Arguments.SourceReference; ref > 0 {
		if content, ok := h.engine.GetSourceRef(ref); ok {
			resp.Body.Content = content
			resp.Body.MimeType = "text/x-lisp"
			h.send(resp)
			return
		}
	}

	// Try loading from the source library by path.
	path := ""
	if req.Arguments.Source != nil {
		path = req.Arguments.Source.Path
		if path == "" {
			path = req.Arguments.Source.Name
		}
	}
	if path != "" {
		if lib := h.engine.SourceLibrary(); lib != nil {
			_, _, data, err := lib.LoadSource(lisp.NewSourceContext("", ""), path)
			if err == nil {
				resp.Body.Content = string(data)
				resp.Body.MimeType = "text/x-lisp"
				h.send(resp)
				return
			}
		}
	}

	resp.Success = false
	resp.Message = "source not available"
	h.send(resp)
}

func (h *handler) onDisconnect(req *dap.DisconnectRequest) {
	resp := &dap.DisconnectResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	h.send(resp)

	h.dropBreakpoints()
	h.engine.Disconnect()

	h.sendTerminatedEvent()
	h.server.close()
}

// sendExitedEvent sends a DAP exited event to the client.
func (h *handler) sendExitedEvent(exitCode int) {
	evt := &dap.ExitedEvent{
		Event: h.newEvent("exited"),
	}
	evt.Body.ExitCode = exitCode
	h.send(evt)
}

// sendTerminatedEvent sends a DAP terminated event to the client.
func (h *handler) sendTerminatedEvent() {
	h.send(&dap.TerminatedEvent{
		Event: h.newEvent("terminated"),
	})
}

// sendOutputEvent sends a DAP output event to the client (used for log points).
func (h *handler) sendOutputEvent(output string) {
	evt := &dap.OutputEvent{
		Event: h.newEvent("output"),
	}
	evt.Body.Category = "console"
	evt.Body.Output = output + "\n"
	h.send(evt)
}

// sendInvalidatedVariables sends a DAP InvalidatedEvent with area "variables"
// if the client declared support for it. This causes VS Code to re-request
// variable data, reflecting filter changes.
func (h *handler) sendInvalidatedVariables() {
	h.mu.Lock()
	supported := h.clientSupportsInvalidatedEvent
	h.mu.Unlock()
	if !supported {
		return
	}
	evt := &dap.InvalidatedEvent{
		Event: h.newEvent("invalidated"),
	}
	evt.Body.Areas = []dap.InvalidatedAreas{"variables"}
	h.send(evt)
}

// sendStoppedEvent sends a DAP stopped event to the client.
func (h *handler) sendStoppedEvent(reason debugger.StopReason, bpIDs []int) {
	h.mu.Lock()
	h.lastStopWasStep = (reason == debugger.StopStep)
	h.mu.Unlock()

	evt := &dap.StoppedEvent{
		Event: h.newEvent("stopped"),
	}
	evt.Body.Reason = string(reason)
	evt.Body.ThreadId = elpsThreadID
	evt.Body.AllThreadsStopped = true
	if len(bpIDs) > 0 {
		evt.Body.HitBreakpointIds = bpIDs
	} else {
		evt.Body.HitBreakpointIds = []int{}
	}
	h.send(evt)
}

// --- helpers ---

func (h *handler) newResponse(reqSeq int, command string) dap.Response {
	return dap.Response{
		ProtocolMessage: dap.ProtocolMessage{Seq: h.server.nextSeq(), Type: "response"},
		RequestSeq:      reqSeq,
		Success:         true,
		Command:         command,
	}
}

func (h *handler) newEvent(event string) dap.Event {
	return dap.Event{
		ProtocolMessage: dap.ProtocolMessage{Seq: h.server.nextSeq(), Type: "event"},
		Event:           event,
	}
}

// launchConfig holds configuration fields parsed from DAP launch/attach
// request arguments.
type launchConfig struct {
	StopOnEntry  bool   `json:"stopOnEntry"`
	SourceRoot   string `json:"sourceRoot"`
	SkipBuiltins *bool  `json:"skipBuiltins"`
}

// parseLaunchConfig extracts configuration from raw JSON launch/attach
// arguments. Returns a zero-value config if the JSON is nil/empty or
// parsing fails.
func parseLaunchConfig(args json.RawMessage) launchConfig {
	if len(args) == 0 {
		return launchConfig{}
	}
	var cfg launchConfig
	_ = json.Unmarshal(args, &cfg)
	return cfg
}

// isBuiltinCall returns true if expr is an s-expression whose head symbol
// resolves to a Go-implemented builtin function (not a special operator or
// macro), AND there are no user-defined function calls anywhere in the
// expression tree. If a nested argument contains a user-defined call (e.g.,
// (set 'x (my-func 1))), step-in should still enter that function.
func isBuiltinCall(env *lisp.LEnv, expr *lisp.LVal) bool {
	if expr == nil || expr.Type != lisp.LSExpr || expr.IsNil() {
		return false
	}
	head := expr.Cells[0]
	if head == nil || head.Type != lisp.LSymbol {
		return false
	}
	resolved := env.Get(lisp.Symbol(head.Str))
	if resolved == nil || resolved.Type != lisp.LFun || resolved.FunType != lisp.LFunNone {
		return false
	}
	if resolved.Builtin() == nil || funraw.Env(resolved) != nil {
		return false
	}
	// The head is a builtin, but check if any argument contains a
	// user-defined function call — if so, step-in should enter it.
	return !hasUserFunCall(env, expr)
}

// sharedWalkBudget is lisp's budget of the same name (lisp/sharing.go): the
// work after which a walk begins to remember, by identity, the expressions
// it has entered.
const sharedWalkBudget = 4096

// exprWalk is the sharing guard of the expression walks below
// (lisp/sharing.go).  The paused expression can embed a program-built value
// -- (eval (list 'length (list 'quote x))) -- and a value built as
// (set! x (list x x)) D times has D containers and 2^D paths, so a walk
// that treats it as a tree does 2^D work while the debugger holds the
// program paused.  The walk counts its work -- one per expression entered
// plus one per cell it holds -- and past sharedWalkBudget records each
// expression it enters, by identity; enter reports an expression entered
// again.  Below the budget nothing is recorded, so an expression that
// shares a small subexpression -- a macro expansion that uses an argument
// twice -- is walked exactly as a tree.  A tree never enters an expression
// twice, so its walk is unchanged at any size.
type exprWalk struct {
	seen map[*lisp.LVal]struct{}
	work int
}

// enter counts the work of entering expression v and reports whether the
// walk entered it before, past the budget.
func (w *exprWalk) enter(v *lisp.LVal) bool {
	if w.seen != nil {
		if _, ok := w.seen[v]; ok {
			return true
		}
	}
	w.work += 1 + len(v.Cells)
	if w.seen == nil && w.work > sharedWalkBudget {
		w.seen = make(map[*lisp.LVal]struct{})
	}
	if w.seen != nil {
		w.seen[v] = struct{}{}
	}
	return false
}

// hasUserFunCall recursively checks whether any sub-expression in expr
// contains a call to a user-defined function.
//
// The answer is a disjunction over the sub-expressions, so skipping one the
// walk entered before cannot change it: that expression's heads are checked
// by its first visit, which either answered true -- ending the walk -- or is
// still under way (a cycle) or found none (see exprWalk).
func hasUserFunCall(env *lisp.LEnv, expr *lisp.LVal) bool {
	if expr == nil || expr.Type != lisp.LSExpr || expr.IsNil() {
		return false
	}
	var w exprWalk
	w.enter(expr)
	return w.hasUserFunCall(env, expr)
}

func (w *exprWalk) hasUserFunCall(env *lisp.LEnv, expr *lisp.LVal) bool {
	for _, child := range expr.Cells[1:] {
		if child == nil || child.Type != lisp.LSExpr || child.IsNil() {
			continue
		}
		ch := child.Cells[0]
		if ch != nil && ch.Type == lisp.LSymbol {
			resolved := env.Get(lisp.Symbol(ch.Str))
			if resolved != nil && resolved.Type == lisp.LFun && resolved.FunType == lisp.LFunNone {
				if funraw.Env(resolved) != nil {
					return true
				}
			}
		}
		if w.enter(child) {
			continue
		}
		if w.hasUserFunCall(env, child) {
			return true
		}
	}
	return false
}

func (h *handler) onStepInTargets(req *dap.StepInTargetsRequest) {
	resp := &dap.StepInTargetsResponse{}
	resp.Response = h.newResponse(req.Seq, req.Command)
	resp.Body.Targets = []dap.StepInTarget{}

	env, pausedExpr := h.engine.PausedState()
	if env != nil && pausedExpr != nil {
		targets := h.collectStepInTargets(env, pausedExpr)
		resp.Body.Targets = targets
	}
	h.send(resp)
}

// collectStepInTargets walks the paused expression to find callable
// sub-expressions whose head symbol resolves to a user-defined function.
func (h *handler) collectStepInTargets(env *lisp.LEnv, expr *lisp.LVal) []dap.StepInTarget {
	h.mu.Lock()
	h.stepInTargets = make(map[int]stepInTargetInfo)
	h.nextTargetID = 0
	h.mu.Unlock()

	// Track occurrence counts for disambiguation when the same function
	// appears multiple times.
	occurrences := map[string]int{}
	var targets []dap.StepInTarget

	// Walk all child s-expressions of the paused expression. The paused
	// expression itself is typically the outer call (e.g., (f (g x) (h y))),
	// and its children include the nested calls.
	//
	// SHARING (see exprWalk).  Past the budget, the first expression the
	// walk enters again ENDS the walk: the targets returned are then a
	// prefix of the tree walk's, each with the occurrence index the tree
	// walk gives it, rather than one target per path through a shared
	// value.  Skipping only the repeated expression would keep walking, but
	// would number every later target of the same function short of the
	// index the tree walk gives it.  (That index counts calls in the walk's
	// preorder, which is not always the order the engine enters them --
	// arguments are entered before the call that holds them -- so it is
	// the tree walk's numbering, not the engine's, that is preserved.)
	var ew exprWalk
	stopped := false
	var walk func(v *lisp.LVal)
	walk = func(v *lisp.LVal) {
		if stopped || v == nil || v.Type != lisp.LSExpr || v.IsNil() {
			return
		}
		if ew.enter(v) {
			stopped = true
			return
		}
		head := v.Cells[0]
		if head != nil && head.Type == lisp.LSymbol {
			name := head.Str
			resolved := env.Get(lisp.Symbol(name))
			if resolved != nil && resolved.Type == lisp.LFun && resolved.FunType == lisp.LFunNone {
				if funraw.Env(resolved) != nil {
					// User-defined function — include as target.
					qualifiedName := name
					if pkg := resolved.Package(); pkg != "" {
						qualifiedName = pkg + ":" + name
					}
					occ := occurrences[qualifiedName]
					occurrences[qualifiedName]++

					h.mu.Lock()
					h.nextTargetID++
					id := h.nextTargetID
					h.stepInTargets[id] = stepInTargetInfo{
						qualifiedName: qualifiedName,
						occurrence:    occ,
					}
					h.mu.Unlock()

					target := dap.StepInTarget{
						Id:    id,
						Label: name,
					}
					if loc, ok := head.Source(); ok {
						target.Line = loc.Line
						target.Column = loc.Col
					}
					targets = append(targets, target)
				}
			}
		}
		// Recurse into children to find nested calls.
		for _, child := range v.Cells[1:] {
			walk(child)
		}
	}

	// Walk each child of the paused expression (skip the head — that's the
	// outer call's function name, which we handle separately).
	if expr.Type == lisp.LSExpr && !expr.IsNil() {
		ew.enter(expr)
		// Include the outer expression itself as a target if its head is
		// a user-defined function.
		head := expr.Cells[0]
		if head != nil && head.Type == lisp.LSymbol {
			name := head.Str
			resolved := env.Get(lisp.Symbol(name))
			if resolved != nil && resolved.Type == lisp.LFun && resolved.FunType == lisp.LFunNone {
				if funraw.Env(resolved) != nil {
					qualifiedName := name
					if pkg := resolved.Package(); pkg != "" {
						qualifiedName = pkg + ":" + name
					}
					occ := occurrences[qualifiedName]
					occurrences[qualifiedName]++

					h.mu.Lock()
					h.nextTargetID++
					id := h.nextTargetID
					h.stepInTargets[id] = stepInTargetInfo{
						qualifiedName: qualifiedName,
						occurrence:    occ,
					}
					h.mu.Unlock()

					target := dap.StepInTarget{
						Id:    id,
						Label: name,
					}
					if loc, ok := head.Source(); ok {
						target.Line = loc.Line
						target.Column = loc.Col
					}
					targets = append(targets, target)
				}
			}
		}
		// Walk the arguments (children after head) for nested calls.
		for _, child := range expr.Cells[1:] {
			walk(child)
		}
	}

	return targets
}
