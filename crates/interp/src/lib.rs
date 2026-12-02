use crate::binder::{
    BindErrors, Binder, BoundExpr, BoundFunction, BoundObjectEntry, BoundProgram, CaptureSpec,
    FunctionId, ObjectKey, ResolvedVar, SyntheticFun,
};
use ast::{Program, Span};
use serde_json::Value;
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::{Arc, OnceLock};
use stdlib::Registry;
use thiserror::Error;
use value::JsltValue;
use value::Map;

pub mod binder;

/// Evaluation result. The error is boxed so a result is no larger than a value.
type Eval<T> = Result<T, Box<RuntimeError>>;

pub fn bind(program: &Program) -> Result<BoundProgram, BindErrors> {
    let mut b = Binder::new();
    b.bind_program(program)
}

/// Configuration for the interpreter.
///
/// max_step: Max number of expression steps (nodes) to evaluate. None = unlimited
/// max_call_depth: Max recursion depth (function calls). None = unlimited
/// budget_check_at: Budget check at. Delays the check until after this many steps.
///     None = no budget check.
/// max_string_repeat_bytes: Max size of a string built by `string * n`. None = unlimited
#[derive(Debug, Clone)]
pub struct EvalConfig {
    // Max number of expression steps (nodes) to evaluate. None = unlimited
    pub max_steps: Option<u64>,
    // Max recursion depth (function calls). None = unlimited
    pub max_call_depth: Option<usize>,
    // Budget check at. Delays the check until after this many steps.
    pub budget_check_at: Option<u64>,
    // Max size in bytes of a string built by `string * n`. None = unlimited
    pub max_string_repeat_bytes: Option<usize>,
}

impl Default for EvalConfig {
    fn default() -> Self {
        Self {
            max_steps: Some(100_000_000),
            max_call_depth: Some(10_000),
            budget_check_at: Some(1024),
            max_string_repeat_bytes: Some(64 * 1024 * 1024),
        }
    }
}

#[derive(Debug, Error)]
pub enum RuntimeError {
    #[error("type error at {span:?}: {msg}")]
    TypeError { msg: String, span: Span },

    #[error("division by zero at {span:?}:")]
    DivByZero { span: Span },

    #[error("function arity  mismatch for `{name}` at {span:?}: expected {expected}, got {got}")]
    ArityMismatch { name: String, expected: usize, got: usize, span: Span },

    #[error("unknown function id {0:?}")]
    UnknownFunction(FunctionId),

    #[error("evaluation budget exceeded (max steps = {0})")]
    BudgetExceeded(u64),

    #[error("recursion depth exceeded (max depth = {0})")]
    RecursionExceeded(usize),

    #[error("string repetition result too large at {span:?}: limit is {max} bytes")]
    StringTooLarge { max: usize, span: Span },

    #[error("unexpected NaN/Inf at {span:?}:")]
    NonFiniteNumber { span: Span },

    #[error("No such variable '{name}' at {span:?}")]
    NoSuchVariable { name: String, span: Span },

    #[error("internal error: {0}")]
    Internal(String),
}

#[derive(Debug, Clone)]
struct Closure<'p> {
    fun: &'p BoundFunction,
    // Values for `fun.captures`, in the same order.
    captures: Vec<JsltValue>,
}

/// Closures by function id. `None` when the program defines no functions, so a call to such a
/// program does not allocate the table.
type Closures<'p> = Option<Rc<Vec<Option<Closure<'p>>>>>;

/// Runtimes of imported modules by import name. `None` when there are no imports.
type Modules<'p> = Option<Rc<HashMap<String, ModuleRuntime<'p>>>>;

#[derive(Debug, Clone)]
struct Frame {
    locals: Vec<JsltValue>, // parameters and potential future locals
    this_val: JsltValue,    // current context '.'
    active_fun: Option<FunctionId>,
}

#[derive(Debug, Clone)]
struct ModuleRuntime<'p> {
    top_frame: Frame,
    closures: Closures<'p>,
    // Body of the module program (used when the module is imported as a callable)
    body: &'p BoundExpr,
    // Sub-modules imported by this module (preserves hierarchy)
    sub_modules: Modules<'p>,
}

struct Evaluator<'p> {
    prog: &'p BoundProgram,
    closures: Closures<'p>,
    cfg: EvalConfig,
    steps: u64,
    budget_check_at: u64,
    call_depth: usize,
    stack: Vec<Frame>,
    registry: &'static Registry,
    builtin_count: usize,
    // Builtin `fallback` is evaluated lazily, like the Java macro.
    fallback_id: Option<usize>,
    modules: Modules<'p>,
    // Values for undeclared variables, supplied by the caller.
    variables: Option<HashMap<String, JsltValue>>,
    // Arguments of the builtin calls being evaluated, innermost last.
    arg_stack: Vec<JsltValue>,
}

thread_local! {
    /// A frame stack kept between evaluations, so each call does not allocate one.
    static SPARE_STACK: std::cell::Cell<Vec<Frame>> = const { std::cell::Cell::new(Vec::new()) };
}

impl Drop for Evaluator<'_> {
    fn drop(&mut self) {
        let mut stack = std::mem::take(&mut self.stack);
        stack.clear();
        // Very deep stacks are not kept.
        if stack.capacity() <= 1024 {
            let _ = SPARE_STACK.try_with(|spare| spare.set(stack));
        }
    }
}

impl<'p> Evaluator<'p> {
    fn new(prog: &'p BoundProgram, cfg: EvalConfig) -> Self {
        // ids 0..builtin_count must match binding seeding
        let registry = Registry::shared();
        let builtin_count = prog.builtin_count;
        static FALLBACK_ID: OnceLock<Option<usize>> = OnceLock::new();
        let fallback_id = FALLBACK_ID
            .get_or_init(|| registry.get_id("fallback"))
            .filter(|id| *id < builtin_count);

        Self {
            prog,
            closures: None,
            budget_check_at: cfg.budget_check_at.unwrap_or(u64::MAX),
            cfg,
            steps: 0,
            call_depth: 0,
            stack: SPARE_STACK.try_with(|spare| spare.take()).unwrap_or_default(),
            registry,
            builtin_count,
            fallback_id,
            modules: None,
            variables: None,
            arg_stack: Vec::new(),
        }
    }

    fn bump_steps(&mut self) -> Eval<()> {
        if self.cfg.max_steps.is_none() {
            return Ok(());
        }
        self.steps = self.steps.wrapping_add(1);
        if self.steps >= self.budget_check_at {
            if let Some(max) = self.cfg.max_steps {
                if self.steps > max {
                    return Err(Box::new(RuntimeError::BudgetExceeded(max)));
                }
                // Check again after the next chunk of work
                self.budget_check_at =
                    self.steps.saturating_add(self.cfg.budget_check_at.unwrap_or(1024));
            }
        }
        Ok(())
    }

    fn push_frame(&mut self, frame: Frame) {
        self.stack.push(frame);
    }
    fn pop_frame(&mut self) {
        // Drops the frame in place; `pop` would move it out first.
        self.stack.truncate(self.stack.len().saturating_sub(1));
    }

    fn current_frame(&self) -> &Frame {
        self.stack.last().expect("frame present")
    }
    fn current_frame_mut(&mut self) -> &mut Frame {
        self.stack.last_mut().expect("frame present")
    }

    #[inline]
    fn enter_call(&mut self) -> Eval<()> {
        self.call_depth += 1;
        if let Some(max) = self.cfg.max_call_depth {
            if self.call_depth > max {
                // Roll back depth before returning error
                self.call_depth -= 1;
                return Err(Box::new(RuntimeError::RecursionExceeded(max)));
            }
        }
        Ok(())
    }

    #[inline]
    fn exit_call(&mut self) {
        if self.call_depth > 0 {
            self.call_depth -= 1;
        }
    }

    fn init_module_runtime(
        &mut self,
        child: &'p BoundProgram,
        input: &JsltValue,
    ) -> Eval<ModuleRuntime<'p>> {
        let mut sub_modules = HashMap::default();
        for (k, (sub_prog, _callable)) in &child.imported_modules {
            sub_modules.insert(k.clone(), self.init_module_runtime(sub_prog, input)?);
        }

        let mut top = Frame { locals: Vec::new(), this_val: input.clone(), active_fun: None };
        top.locals.resize(child.lets.len(), JsltValue::null());
        let saved_len = self.stack.len();
        self.stack.push(top);

        // Module lets run in the module's own function and import context.
        let saved_closures = std::mem::take(&mut self.closures);
        let saved_modules = std::mem::replace(&mut self.modules, shared_modules(sub_modules));
        let result = self.eval_top_lets(child);
        let closures = std::mem::replace(&mut self.closures, saved_closures);
        let sub_modules = std::mem::replace(&mut self.modules, saved_modules);

        if let Err(e) = result {
            self.stack.truncate(saved_len);
            return Err(e);
        }
        let module_top = self.stack.pop().expect("module frame present");
        debug_assert_eq!(self.stack.len(), saved_len);

        Ok(ModuleRuntime { top_frame: module_top, closures, body: &child.body, sub_modules })
    }

    /// Evaluates `prog`'s lets into the top frame and leaves its closures in `self.closures`.
    /// Captures are refreshed before each let so a let can call functions that read earlier lets.
    fn eval_top_lets(&mut self, prog: &'p BoundProgram) -> Eval<()> {
        if prog.lets.is_empty() && prog.functions.is_empty() {
            return Ok(());
        }
        let closures = self.build_closures_for(prog)?;
        self.closures = (!closures.is_empty()).then(|| Rc::new(closures));
        for (i, (_name, expr)) in prog.lets.iter().enumerate() {
            if i > 0 {
                self.refresh_captures()?;
            }
            let v = self.eval_expr(expr)?;
            self.current_frame_mut().locals[i] = v;
        }
        if !prog.lets.is_empty() {
            self.refresh_captures()?;
        }
        Ok(())
    }

    /// Re-reads every closure's captured values from the stack.
    fn refresh_captures(&mut self) -> Eval<()> {
        let mut closures = std::mem::take(&mut self.closures);
        let all = closures.as_mut().into_iter().flat_map(|c| Rc::make_mut(c).iter_mut());
        let result = all.flatten().try_for_each(|c| {
            for (val, cap) in c.captures.iter_mut().zip(&c.fun.captures) {
                *val = self.lookup_captures_from_stack(*cap)?;
            }
            Ok(())
        });
        self.closures = closures;
        result
    }

    fn build_closures_for(&mut self, child: &'p BoundProgram) -> Eval<Vec<Option<Closure<'p>>>> {
        let mut out = Self::closure_slots(&child.functions);
        for f in &child.functions {
            let captures = f
                .captures
                .iter()
                .map(|cap| self.lookup_captures_from_stack(*cap))
                .collect::<Result<Vec<_>, _>>()?;
            out[f.id.0] = Some(Closure { fun: f, captures });
        }
        Ok(out)
    }

    // Pre-size closure slots so ids index directly.
    fn closure_slots(functions: &[BoundFunction]) -> Vec<Option<Closure<'p>>> {
        match functions.iter().map(|f| f.id.0).max() {
            Some(max_id) => vec![None; max_id + 1],
            None => Vec::new(),
        }
    }

    fn lookup_captures_from_stack(&self, cap: CaptureSpec) -> Eval<JsltValue> {
        if self.stack.is_empty() {
            return Err(Box::new(RuntimeError::Internal(
                "no frames for capture resolution".into(),
            )));
        }
        // Depth 1 => top frame, 2 => previous frame, etc.
        let idx = self.stack.len().checked_sub(cap.depth).ok_or_else(|| {
            RuntimeError::Internal(format!("invalid capture depth {}", cap.depth))
        })?;
        let frame = &self.stack[idx];
        let slot = cap.slot;
        let v = frame
            .locals
            .get(slot)
            .cloned()
            .ok_or_else(|| RuntimeError::Internal(format!("invalid capture slot {}", slot)))?;
        Ok(v)
    }

    fn closure(&self, id: &FunctionId) -> Option<&Closure<'p>> {
        self.closures.as_ref()?.get(id.0)?.as_ref()
    }

    fn eval_program(&mut self, input: JsltValue) -> Eval<JsltValue> {
        self.bump_steps()?;

        // Top-Level frame with lets as locals; '.' is input
        let locals = match self.prog.lets.len() {
            0 => Vec::new(),
            n => vec![JsltValue::null(); n],
        };
        self.push_frame(Frame { locals, this_val: input, active_fun: None });

        let prog = self.prog;
        self.eval_top_lets(prog)?;

        // Evaluate body with '.' = input
        let result = self.eval_expr(&self.prog.body)?;

        self.pop_frame();
        Ok(result)
    }

    /// Evaluates `e`. Leaf expressions are handled here; the rest go to `eval_node`, which has a
    /// much larger stack frame.
    fn eval_expr(&mut self, e: &BoundExpr) -> Eval<JsltValue> {
        self.bump_steps()?;
        use BoundExpr::*;
        match e {
            Null(_) => Ok(JsltValue::null()),
            Bool(b, _) => Ok(JsltValue::bool(*b)),
            NumberInt(n, _) => Ok(JsltValue::number_i64(*n)),
            String(s, _) => Ok(JsltValue::String(s.clone())),
            This(_) | Var(ResolvedVar::This, _) => Ok(self.current_frame().this_val.clone()),
            Var(ResolvedVar::Local(slot), _) if *slot < self.current_frame().locals.len() => {
                Ok(self.current_frame().locals[*slot].clone())
            }
            _ => self.eval_node(e),
        }
    }

    #[inline(never)]
    fn eval_node(&mut self, e: &BoundExpr) -> Eval<JsltValue> {
        use BoundExpr::*;
        match e {
            Null(_)
            | Bool(..)
            | NumberInt(..)
            | String(..)
            | This(_)
            | Var(ResolvedVar::This, _) => {
                unreachable!("leaf expressions are evaluated by eval_expr")
            }
            NumberFloat(n, sp) => {
                if !n.is_finite() {
                    return Err(Box::new(RuntimeError::NonFiniteNumber { span: *sp }));
                }
                Ok(JsltValue::number_f64(*n))
            }
            LetBlock(bindings, body, _) => {
                // Scoped lets have their own slots in the current frame, so they can be
                // written in place.
                self.eval_iteration_lets(bindings)?;
                let result = self.eval_expr(body);
                self.clear_scoped_lets(bindings);
                result
            }
            GroupBy { array, key, value, span } => self.eval_group_by(array, key, value, *span),
            External(name, sp) => {
                self.variables.as_ref().and_then(|v| v.get(name)).cloned().ok_or_else(|| {
                    Box::new(RuntimeError::NoSuchVariable { name: name.clone(), span: *sp })
                })
            }
            Var(ResolvedVar::Local(slot), _) => {
                let f = self.current_frame();
                let v = f.locals.get(*slot).cloned().ok_or_else(|| {
                    RuntimeError::Internal(format!("invalid local slot {}", slot))
                })?;
                Ok(v)
            }
            Var(ResolvedVar::Captured { depth, slot }, _) => {
                // Resolve via active function's closure
                let fid = self.current_frame().active_fun.ok_or_else(|| {
                    RuntimeError::Internal("captured var without active function".into())
                })?;
                let clo = self.closure(&fid).ok_or(RuntimeError::UnknownFunction(fid))?;
                let idx = clo
                    .fun
                    .captures
                    .iter()
                    .position(|c| c.depth == *depth && c.slot == *slot)
                    .ok_or_else(|| {
                        RuntimeError::Internal(format!(
                            "missing caputre mapping for {:?}:{:?}",
                            *depth, *slot
                        ))
                    })?;
                let val = clo.captures.get(idx).cloned().ok_or_else(|| {
                    RuntimeError::Internal(format!("capture index OOB for {:?}", (*depth, *slot)))
                })?;
                Ok(val)
            }

            If { cond, then_br, else_br, .. } => {
                let c = self.eval_expr(cond)?;
                if c.truthy() {
                    self.eval_expr(then_br)
                } else {
                    self.eval_expr(else_br)
                }
            }

            Not(inner, _) => {
                let v = self.eval_expr(inner)?;
                Ok(JsltValue::bool(!v.truthy()))
            }
            Neg(inner, sp) => {
                let v = self.eval_expr(inner)?;
                if let Some(i) = v.as_i64() {
                    return Ok(JsltValue::number_i64(i.wrapping_neg()));
                }
                let n = v.as_f64_checked().ok_or_else(|| RuntimeError::TypeError {
                    msg: "unary '-' expects number".into(),
                    span: *sp,
                })?;
                Ok(JsltValue::number_f64(-n))
            }

            Add(l, r, sp) => self.eval_add(l, r, *sp),
            Sub(l, r, sp) => self.eval_num_binop(l, r, *sp, i64::wrapping_sub, |a, b| a - b),
            Mul(l, r, sp) => {
                let lv = self.eval_expr(l)?;
                let rv = self.eval_expr(r)?;
                let (text, count) = match (&lv, &rv) {
                    (JsltValue::String(_), JsltValue::String(_)) => {
                        return Err(Box::new(RuntimeError::TypeError {
                            msg: "can't multiply two strings".into(),
                            span: *sp,
                        }))
                    }
                    (JsltValue::String(t), other) | (other, JsltValue::String(t)) => (t, other),
                    _ => return numeric_op(&lv, &rv, *sp, i64::wrapping_mul, |a, b| a * b),
                };
                let n = repeat_count(count);
                let max = self.cfg.max_string_repeat_bytes.unwrap_or(usize::MAX);
                match text.len().checked_mul(n) {
                    Some(len) if len <= max => Ok(JsltValue::string(text.repeat(n))),
                    _ => Err(Box::new(RuntimeError::StringTooLarge { max, span: *sp })),
                }
            }
            Div(l, r, sp) => {
                let lv = self.eval_expr(l)?;
                let rv = self.eval_expr(r)?;
                if lv.is_null() || rv.is_null() {
                    return Ok(JsltValue::null());
                }
                if let (Some(a), Some(b)) = (lv.as_i64(), rv.as_i64()) {
                    if b == 0 {
                        return Err(Box::new(RuntimeError::DivByZero { span: *sp }));
                    }
                    if a.wrapping_rem(b) == 0 {
                        return Ok(JsltValue::number_i64(a.wrapping_div(b)));
                    }
                }
                let a = lv.as_f64_checked().ok_or_else(|| RuntimeError::TypeError {
                    msg: "division expects number".into(),
                    span: *sp,
                })?;
                let b = rv.as_f64_checked().ok_or_else(|| RuntimeError::TypeError {
                    msg: "division expects number".into(),
                    span: *sp,
                })?;
                if b == 0.0 {
                    return Err(Box::new(RuntimeError::DivByZero { span: *sp }));
                }
                let res = a / b;
                if !res.is_finite() {
                    return Err(Box::new(RuntimeError::NonFiniteNumber { span: *sp }));
                }
                Ok(JsltValue::number_f64(res))
            }
            Mod(l, r, sp) => {
                let lv = self.eval_expr(l)?;
                let rv = self.eval_expr(r)?;
                if lv.is_null() || rv.is_null() {
                    return Ok(JsltValue::null());
                }
                if let (Some(a), Some(b)) = (lv.as_i64(), rv.as_i64()) {
                    if b == 0 {
                        return Err(Box::new(RuntimeError::DivByZero { span: *sp }));
                    }
                    return Ok(JsltValue::number_i64(a.wrapping_rem(b)));
                }
                let a = lv.as_f64_checked().ok_or_else(|| RuntimeError::TypeError {
                    msg: "modulo expects number".into(),
                    span: *sp,
                })?;
                let b = rv.as_f64_checked().ok_or_else(|| RuntimeError::TypeError {
                    msg: "modulo expects number".into(),
                    span: *sp,
                })?;
                if b == 0.0 {
                    return Err(Box::new(RuntimeError::DivByZero { span: *sp }));
                }
                let res = a % b;
                if !res.is_finite() {
                    return Err(Box::new(RuntimeError::NonFiniteNumber { span: *sp }));
                }
                Ok(JsltValue::number_f64(res))
            }

            Eq(l, r, _) => {
                let lv = self.eval_expr(l)?;
                let rv = self.eval_expr(r)?;
                Ok(JsltValue::bool(lv.deep_eq(&rv)))
            }
            Ne(l, r, _) => {
                let lv = self.eval_expr(l)?;
                let rv = self.eval_expr(r)?;
                Ok(JsltValue::bool(!lv.deep_eq(&rv)))
            }
            Lt(l, r, sp) => self.eval_cmp(l, r, *sp, |o| o.is_lt()),
            Le(l, r, sp) => self.eval_cmp(l, r, *sp, |o| o.is_le()),
            Gt(l, r, sp) => self.eval_cmp(l, r, *sp, |o| o.is_gt()),
            Ge(l, r, sp) => self.eval_cmp(l, r, *sp, |o| o.is_ge()),

            And(l, r, _) => {
                let res = self.eval_expr(l)?.truthy() && self.eval_expr(r)?.truthy();
                Ok(JsltValue::bool(res))
            }
            Or(l, r, _) => {
                let res = self.eval_expr(l)?.truthy() || self.eval_expr(r)?.truthy();
                Ok(JsltValue::bool(res))
            }
            Pipe(l, r, _) => {
                let lv = self.eval_expr(l)?;
                self.eval_piped(lv, r)
            }

            ArrayLiteral(elems, _) => {
                let mut out = Vec::with_capacity(elems.len());
                for e in elems {
                    out.push(self.eval_expr(e)?);
                }
                Ok(JsltValue::array(out))
            }

            ObjectLiteral(entries, _sp) => self.eval_object_literal(entries),

            ArrayFor { seq, lets, elem, filter, .. } => {
                let seq_val = self.eval_expr(seq)?;
                match &seq_val {
                    JsltValue::Null => return Ok(JsltValue::null()),
                    JsltValue::Array(_) | JsltValue::Object(_) => {}
                    other => {
                        return Err(Box::new(RuntimeError::TypeError {
                            msg: format!("For loop can't iterate over {other}"),
                            span: seq.span(),
                        }));
                    }
                }
                let mut out = Vec::new();
                let saved_this = std::mem::take(&mut self.current_frame_mut().this_val);
                match &seq_val {
                    JsltValue::Array(items) => {
                        out.reserve(items.len());
                        for item in items.iter() {
                            self.current_frame_mut().this_val = item.clone();
                            self.eval_iteration_lets(lets)?;
                            let pass = if let Some(f) = filter {
                                self.eval_expr(f)?.truthy()
                            } else {
                                true
                            };
                            if pass {
                                out.push(self.eval_expr(elem)?);
                            }
                        }
                    }
                    JsltValue::Object(map) => {
                        out.reserve(map.len());
                        for (k, v) in map.iter() {
                            set_key_value_pair(&mut self.current_frame_mut().this_val, k, v);
                            self.eval_iteration_lets(lets)?;
                            let pass = if let Some(f) = filter {
                                self.eval_expr(f)?.truthy()
                            } else {
                                true
                            };
                            if pass {
                                out.push(self.eval_expr(elem)?);
                            }
                        }
                    }
                    _ => unreachable!(),
                }
                self.clear_scoped_lets(lets);
                self.current_frame_mut().this_val = saved_this;
                Ok(JsltValue::array(out))
            }

            ObjectFor { seq, lets, key, value, filter, .. } => {
                let seq_val = self.eval_expr(seq)?;
                match &seq_val {
                    JsltValue::Null => return Ok(JsltValue::null()),
                    JsltValue::Array(_) | JsltValue::Object(_) => {}
                    other => {
                        return Err(Box::new(RuntimeError::TypeError {
                            msg: format!("Object comprehension can't loop over {other}"),
                            span: seq.span(),
                        }));
                    }
                }
                let mut out = value::map_with_capacity(match &seq_val {
                    JsltValue::Array(items) => items.len(),
                    JsltValue::Object(map) => map.len(),
                    _ => 0,
                });
                let saved_this = std::mem::take(&mut self.current_frame_mut().this_val);
                match &seq_val {
                    JsltValue::Array(items) => {
                        for item in items.iter() {
                            self.current_frame_mut().this_val = item.clone();
                            self.eval_iteration_lets(lets)?;
                            let pass = if let Some(f) = filter {
                                self.eval_expr(f)?.truthy()
                            } else {
                                true
                            };
                            if pass {
                                let k = self.eval_expr(key)?;
                                let kstr = match k {
                                    JsltValue::String(s) => s,
                                    _ => {
                                        return Err(Box::new(RuntimeError::TypeError {
                                            msg: "object key must be a  string".into(),
                                            span: key.span(),
                                        }));
                                    }
                                };
                                let v = self.eval_expr(value)?;
                                let v_json = v;
                                if should_omit_object_field(&v_json) {
                                    continue;
                                }
                                out.insert(kstr, v_json);
                            }
                        }
                    }
                    JsltValue::Object(map) => {
                        for (k_raw, v_raw) in map.iter() {
                            set_key_value_pair(
                                &mut self.current_frame_mut().this_val,
                                k_raw,
                                v_raw,
                            );
                            self.eval_iteration_lets(lets)?;
                            let pass = if let Some(f) = filter {
                                self.eval_expr(f)?.truthy()
                            } else {
                                true
                            };
                            if pass {
                                let k = self.eval_expr(key)?;
                                let kstr = match k {
                                    JsltValue::String(s) => s,
                                    _ => {
                                        return Err(Box::new(RuntimeError::TypeError {
                                            msg: "object key must be a  string".into(),
                                            span: key.span(),
                                        }));
                                    }
                                };
                                let v = self.eval_expr(value)?;
                                let v_json = v;
                                if should_omit_object_field(&v_json) {
                                    continue;
                                }
                                out.insert(kstr, v_json);
                            }
                        }
                    }
                    _ => unreachable!(),
                }
                self.clear_scoped_lets(lets);
                self.current_frame_mut().this_val = saved_this;
                Ok(JsltValue::object(out))
            }

            Member(target, key, _) => {
                let tv = self.eval_expr(target)?;
                Ok(obj_get(&tv, key))
            }

            Index(target, index, _) => {
                let tv = self.eval_expr(target)?;
                match &tv {
                    JsltValue::Array(_) => {
                        let i = self.eval_sequence_index(index)?;
                        Ok(tv.index(i))
                    }
                    JsltValue::String(s) => {
                        let i = self.eval_sequence_index(index)?;
                        let len = s.chars().count() as i64;
                        let resolved = if i < 0 { len.saturating_add(i) } else { i };
                        if !(0..len).contains(&resolved) {
                            return Err(Box::new(RuntimeError::TypeError {
                                msg: format!("String index out of range: {resolved}"),
                                span: index.span(),
                            }));
                        }
                        Ok(tv.index(resolved))
                    }
                    _ => Ok(JsltValue::null()),
                }
            }

            Slice { target, start, end, .. } => {
                let tv = self.eval_expr(target)?;
                match &tv {
                    JsltValue::Array(_) | JsltValue::String(_) => {
                        let sidx = match start {
                            Some(s) => Some(self.eval_sequence_index(s)?),
                            None => None,
                        };
                        let eidx = match end {
                            Some(e2) => Some(self.eval_sequence_index(e2)?),
                            None => None,
                        };
                        Ok(tv.slice(sidx, eidx))
                    }
                    _ => Ok(JsltValue::null()),
                }
            }

            Call { id, args, span } if Some(id.0) == self.fallback_id => {
                self.eval_fallback(id.0, args, *span)
            }
            Call { id, args, span } if id.0 < self.builtin_count => {
                let base = self.arg_stack.len();
                let mut evaluated = Ok(());
                for a in args {
                    match self.eval_expr(a) {
                        Ok(v) => self.arg_stack.push(v),
                        Err(e) => {
                            evaluated = Err(e);
                            break;
                        }
                    }
                }
                let result = evaluated.and_then(|()| {
                    self.registry.call_by_id(id.0, &self.arg_stack[base..]).map_err(|err| {
                        let fname =
                            self.registry.get_by_id(id.0).map(|f| f.name()).unwrap_or("<builtin>");
                        Box::new(map_stdlib_error(err, fname, *span))
                    })
                });
                self.arg_stack.truncate(base);
                result
            }
            Call { id, args, span } => {
                let mut evaluated_args = Vec::with_capacity(args.len());
                for a in args {
                    evaluated_args.push(self.eval_expr(a)?);
                }
                // User-defined or imported function
                let fun_arc =
                    self.closure(id).map(|c| c.fun).ok_or(RuntimeError::UnknownFunction(*id))?;
                let fun_id = fun_arc.id;

                // synthetic import dispatch
                if let Some(syn) = &fun_arc._synthetic {
                    return match syn {
                        SyntheticFun::ImportedLocal { module_key, target_id } => {
                            // Proxy call: redirect to imported module's function by id
                            self.call_imported_local_function(
                                module_key,
                                target_id,
                                evaluated_args,
                                *span,
                            )
                        }
                        SyntheticFun::ImportedCallable { module_key } => {
                            // Callable module: arity must be 1; its argument becomes '.'
                            let do_val = match evaluated_args.first() {
                                Some(v) => v.clone(),
                                None => {
                                    return Err(Box::new(RuntimeError::ArityMismatch {
                                        name: fun_arc.name.clone(),
                                        expected: 1,
                                        got: 0,
                                        span: *span,
                                    }))
                                }
                            };
                            self.call_imported_callable_function(module_key, do_val)
                        }
                    };
                }

                // user defined function
                let expected_params = fun_arc.params.len();

                if evaluated_args.len() != expected_params {
                    return Err(Box::new(RuntimeError::ArityMismatch {
                        name: fun_arc.name.clone(),
                        expected: expected_params,
                        got: evaluated_args.len(),
                        span: *span,
                    }));
                }
                // New frame: '.' carries through from caller
                let caller_this = self.current_frame().this_val.clone();
                // Allocate locals for params + function-local lets
                let mut locals = evaluated_args;
                locals.resize(expected_params + fun_arc.lets.len(), JsltValue::null());
                let fun_body = &fun_arc.body;
                let fun_lets = &fun_arc.lets;
                let new_frame = Frame { locals, this_val: caller_this, active_fun: Some(fun_id) };
                self.enter_call()?;
                self.push_frame(new_frame);
                let result = (|| -> Eval<JsltValue> {
                    // Evaluate function-local lets in order into their slots
                    for (i, (_name, expr)) in fun_lets.iter().enumerate() {
                        let v = self.eval_expr(expr)?;
                        let idx = expected_params + i;
                        if let Some(slot) = self.current_frame_mut().locals.get_mut(idx) {
                            *slot = v;
                        }
                    }
                    let result = self.eval_expr(fun_body)?;
                    Ok(result)
                })();
                self.pop_frame();
                self.exit_call();
                result
            }
        }
    }

    fn eval_add(&mut self, l: &BoundExpr, r: &BoundExpr, span: Span) -> Eval<JsltValue> {
        let lv = self.eval_expr(l)?;
        let rv = self.eval_expr(r)?;
        match (&lv, &rv) {
            (JsltValue::String(_), _) | (_, JsltValue::String(_)) => {
                let str_len = |v: &JsltValue| v.as_str().map_or(0, str::len);
                let mut out = std::string::String::with_capacity(str_len(&lv) + str_len(&rv));
                push_concat_part(&mut out, &lv);
                push_concat_part(&mut out, &rv);
                Ok(JsltValue::string(out.as_str()))
            }
            (JsltValue::Object(a), JsltValue::Object(b)) => {
                // Object addition: merge with left operand winning on key conflicts
                let mut merged = Map::clone(b);
                merged.extend(a.iter().map(|(k, v)| (k.clone(), v.clone())));
                Ok(JsltValue::object(merged))
            }
            (JsltValue::Array(a), JsltValue::Array(b)) => {
                // Array addition: concatenate arrays in order (left then right)
                let mut out = Vec::with_capacity(a.len() + b.len());
                out.extend(a.iter().cloned());
                out.extend(b.iter().cloned());
                Ok(JsltValue::array(out))
            }
            (JsltValue::Object(_) | JsltValue::Array(_), JsltValue::Null) => Ok(lv),
            (JsltValue::Null, JsltValue::Object(_) | JsltValue::Array(_)) => Ok(rv),
            _ => numeric_op(&lv, &rv, span, i64::wrapping_add, |a, b| a + b),
        }
    }

    fn eval_num_binop(
        &mut self,
        l: &BoundExpr,
        r: &BoundExpr,
        span: Span,
        int_op: fn(i64, i64) -> i64,
        float_op: fn(f64, f64) -> f64,
    ) -> Eval<JsltValue> {
        let lv = self.eval_expr(l)?;
        let rv = self.eval_expr(r)?;
        numeric_op(&lv, &rv, span, int_op, float_op)
    }

    fn eval_cmp(
        &mut self,
        l: &BoundExpr,
        r: &BoundExpr,
        span: Span,
        pred: impl Fn(std::cmp::Ordering) -> bool,
    ) -> Eval<JsltValue> {
        let lv = self.eval_expr(l)?;
        let rv = self.eval_expr(r)?;
        let res = match (&lv, &rv) {
            (JsltValue::Number(a), JsltValue::Number(b)) => {
                let (af, bf) = (a.as_f64().unwrap(), b.as_f64().unwrap());
                pred(af.partial_cmp(&bf).ok_or(RuntimeError::NonFiniteNumber { span })?)
            }
            (JsltValue::String(a), JsltValue::String(b)) => pred(a.cmp(b)),
            (JsltValue::Null, JsltValue::Null) => pred(std::cmp::Ordering::Equal),
            (JsltValue::Null, _) => pred(std::cmp::Ordering::Less),
            (_, JsltValue::Null) => pred(std::cmp::Ordering::Greater),
            _ => {
                return Err(Box::new(RuntimeError::TypeError {
                    msg: "comparison expects number vs number or string vs string".into(),
                    span,
                }))
            }
        };
        Ok(JsltValue::bool(res))
    }

    // Helper to call a function inside a ModuleRuntime (ImportedLocal)
    fn call_imported_local_function(
        &mut self,
        module_key: &str,
        target_id: &FunctionId,
        mut evaluated_args: Vec<JsltValue>,
        span: Span,
    ) -> Eval<JsltValue> {
        // 1) find module runtime and clone needed parts to avoid borrowing issues
        let (mr_top, mr_closures, mr_submods, target_fun) = {
            let mr = self.modules.as_ref().and_then(|m| m.get(module_key)).ok_or_else(|| {
                RuntimeError::Internal(format!("missing ModuleRuntime for module `{}`", module_key))
            })?;
            let target = mr
                .closures
                .as_ref()
                .and_then(|c| c.get(target_id.0)?.as_ref())
                .ok_or(RuntimeError::UnknownFunction(*target_id))?
                .fun;
            (mr.top_frame.clone(), mr.closures.clone(), mr.sub_modules.clone(), target)
        };

        // 3) arity check
        let expected_params = target_fun.params.len();
        if evaluated_args.len() != expected_params {
            return Err(Box::new(RuntimeError::ArityMismatch {
                name: target_fun.name.clone(),
                expected: expected_params,
                got: evaluated_args.len(),
                span,
            }));
        }

        // 4) build call frame with space for params + function-local lets
        let caller_this = self.current_frame().this_val.clone();
        let fun_lets_len = target_fun.lets.len();
        evaluated_args.resize(expected_params + fun_lets_len, JsltValue::null());
        let call_frame =
            Frame { locals: evaluated_args, this_val: caller_this, active_fun: Some(*target_id) };

        // 5) push module top-frame context + the call frame onto stack
        self.stack.push(mr_top);
        self.stack.push(call_frame);

        // 6) eval body within module context: swap closures and sub-modules
        let fun_body = &target_fun.body;
        let fun_lets = &target_fun.lets;
        let saved_closures = std::mem::replace(&mut self.closures, mr_closures);
        let saved_modules = std::mem::replace(&mut self.modules, mr_submods);
        self.enter_call()?;
        let result = (|| -> Eval<JsltValue> {
            // Evaluate function-local lets into their slots before running the body
            for (i, (_name, expr)) in fun_lets.iter().enumerate() {
                let v = self.eval_expr(expr)?;
                let idx = expected_params + i;
                if let Some(slot) = self.current_frame_mut().locals.get_mut(idx) {
                    *slot = v;
                }
            }
            let v = self.eval_expr(fun_body)?;
            Ok(v)
        })();
        // restore evaluator context
        self.closures = saved_closures;
        self.modules = saved_modules;
        self.exit_call();

        // 7) pop both frames from stack
        self.stack.pop();
        self.stack.pop();

        result
    }

    fn call_imported_callable_function(
        &mut self,
        module_key: &str,
        arg: JsltValue,
    ) -> Eval<JsltValue> {
        // 1) find module runtime and clone needed parts to avoid borrowing issues
        let (mut mr_top, mr_closures, mr_submods, fun_body) = {
            let mr = self.modules.as_ref().and_then(|m| m.get(module_key)).ok_or_else(|| {
                RuntimeError::Internal(format!("missing ModuleRuntime for module `{}`", module_key))
            })?;
            (mr.top_frame.clone(), mr.closures.clone(), mr.sub_modules.clone(), mr.body)
        };

        // Build call
        // Call frame will be top frame of module with caller_this as this_val
        mr_top.this_val = arg;
        let call_frame = mr_top;

        // Push module top-frame context + the call frame onto stack
        self.stack.push(call_frame);

        // swap into module context for duration of evaluation
        let saved_closures = std::mem::replace(&mut self.closures, mr_closures);
        let saved_modules = std::mem::replace(&mut self.modules, mr_submods);
        self.enter_call()?;
        let result = self.eval_expr(fun_body);
        // restore
        self.closures = saved_closures;
        self.modules = saved_modules;
        self.exit_call();

        // Pop both frames from stack
        self.stack.pop();

        result
    }

    /// Evaluates an object field value. A nested object literal, or one on the left of a
    /// pipe, matches against `match_source` (the parent's value for this key).
    /// Returns the first argument that is a value (not null, `[]` or `{}`), evaluating no
    /// arguments after it.
    fn eval_fallback(&mut self, id: usize, args: &[BoundExpr], span: Span) -> Eval<JsltValue> {
        if let Some(f) = self.registry.get_by_id(id) {
            f.arity().check(args.len()).map_err(|e| map_stdlib_error(e, f.name(), span))?;
        }
        for a in args {
            let v = self.eval_expr(a)?;
            if !should_omit_object_field(&v) {
                return Ok(v);
            }
        }
        Ok(JsltValue::null())
    }

    /// Releases the values of scoped lets whose scope has ended.
    fn clear_scoped_lets(&mut self, lets: &[(usize, BoundExpr)]) {
        let locals = &mut self.current_frame_mut().locals;
        for (slot, _) in lets {
            if let Some(v) = locals.get_mut(*slot) {
                *v = JsltValue::null();
            }
        }
    }

    /// Evaluates scoped lets into their slots in the current frame. The slots are cleared first,
    /// so no value carries over from an earlier scope or element.
    fn eval_iteration_lets(&mut self, lets: &[(usize, BoundExpr)]) -> Eval<()> {
        let locals = &mut self.current_frame_mut().locals;
        if let Some(max) = lets.iter().map(|(slot, _)| *slot).max() {
            if max >= locals.len() {
                locals.resize(max + 1, JsltValue::null());
            }
        }
        for (slot, _) in lets {
            locals[*slot] = JsltValue::null();
        }
        for (slot, expr) in lets {
            let v = self.eval_expr(expr)?;
            self.current_frame_mut().locals[*slot] = v;
        }
        Ok(())
    }

    /// Evaluates an array or string index, which must be a number.
    fn eval_sequence_index(&mut self, expr: &BoundExpr) -> Eval<i64> {
        let v = self.eval_expr(expr)?;
        match v.as_f64_checked() {
            Some(f) => Ok(f.trunc() as i64),
            None => Err(Box::new(RuntimeError::TypeError {
                msg: format!("Can't index array/string with {}", v),
                span: expr.span(),
            })),
        }
    }

    /// Experimental `group-by`: groups the elements of `array` (an object counts as its
    /// key/value pairs) by `key`, collecting `value` for each. Groups keep first-seen order.
    fn eval_group_by(
        &mut self,
        array: &BoundExpr,
        key: &BoundExpr,
        value: &BoundExpr,
        span: Span,
    ) -> Eval<JsltValue> {
        let arr = self.eval_expr(array)?;
        let elems: Vec<JsltValue> = match &arr {
            JsltValue::Null => return Ok(JsltValue::null()),
            JsltValue::Array(items) => items.to_vec(),
            JsltValue::Object(map) => map.iter().map(|(k, v)| key_value_pair(k, v)).collect(),
            other => {
                return Err(Box::new(RuntimeError::TypeError {
                    msg: format!("Can't group-by on {other}"),
                    span,
                }))
            }
        };

        let mut groups: Vec<(JsltValue, Vec<JsltValue>)> = Vec::new();
        let hash_state = foldhash::fast::RandomState::default();
        let mut index: HashMap<u64, Vec<usize>, foldhash::fast::RandomState> = HashMap::default();
        for elem in elems {
            let k = self.eval_piped(elem.clone(), key)?;
            let v = self.eval_piped(elem, value)?;
            let bucket = index.entry(json_hash(&k, &hash_state)).or_default();
            match bucket.iter().find(|&&ix| groups[ix].0 == k) {
                Some(&ix) => groups[ix].1.push(v),
                None => {
                    bucket.push(groups.len());
                    groups.push((k, vec![v]));
                }
            }
        }
        let out = groups
            .into_iter()
            .map(|(k, vs)| {
                let mut group = value::map_with_capacity(2);
                group.insert("key".into(), k);
                group.insert("values".into(), JsltValue::array(vs));
                JsltValue::object(group)
            })
            .collect();
        Ok(JsltValue::array(out))
    }

    /// Evaluates `expr` with '.' bound to `this`.
    fn eval_piped(&mut self, this: JsltValue, expr: &BoundExpr) -> Eval<JsltValue> {
        let saved_this = std::mem::replace(&mut self.current_frame_mut().this_val, this);
        let res = self.eval_expr(expr);
        self.current_frame_mut().this_val = saved_this;
        res
    }

    fn eval_object_literal(&mut self, entries: &[BoundObjectEntry]) -> Eval<JsltValue> {
        let mut capacity = entries.len();
        if let Some(BoundObjectEntry::Wildcard { path, .. }) = entries.last() {
            if let (true, JsltValue::Object(m)) = (path.is_empty(), &self.current_frame().this_val)
            {
                capacity += m.len();
            }
        }
        let mut obj = value::map_with_capacity(capacity);
        let has_dynamic_keys =
            entries.iter().any(|e| matches!(e, BoundObjectEntry::Pair { dynamic: true, .. }));
        // A matcher's keys are unique unless a dynamic key or another matcher can repeat them.
        let matcher_keys_unique = !has_dynamic_keys
            && entries.iter().filter(|e| matches!(e, BoundObjectEntry::Wildcard { .. })).count()
                <= 1;

        for entry in entries {
            match entry {
                BoundObjectEntry::Pair { key: kexpr, value: vexpr, .. } => {
                    let val_json = self.eval_expr(vexpr)?;
                    if should_omit_object_field(&val_json) {
                        continue;
                    }

                    let key = self.eval_expr(kexpr)?;
                    let s = match key {
                        JsltValue::String(s) => s,
                        _ => {
                            return Err(Box::new(RuntimeError::TypeError {
                                msg: "Object key must be string".into(),
                                span: kexpr.span(),
                            }));
                        }
                    };
                    if has_dynamic_keys && obj.contains_key(&s) {
                        return Err(Box::new(RuntimeError::TypeError {
                            msg: format!("Duplicate key '{s}' in object"),
                            span: kexpr.span(),
                        }));
                    }
                    obj.insert_unique(s, val_json);
                }
                BoundObjectEntry::Wildcard { value, skip_keys, path } => {
                    let this = self.current_frame().this_val.clone();
                    let mut source = Some(&this);
                    for key in path {
                        source = source.and_then(|v| v.get(key.as_str()));
                    }
                    if let Some(JsltValue::Object(m)) = source {
                        obj.reserve(m.len());
                        // `* : .` copies values as they are.
                        let copy = matches!(
                            value,
                            BoundExpr::This(_) | BoundExpr::Var(ResolvedVar::This, _)
                        );
                        for (k, v) in m.iter() {
                            if skip_keys.contains(k) {
                                continue;
                            }
                            let mapped = if copy {
                                self.bump_steps()?;
                                v.clone()
                            } else {
                                self.current_frame_mut().this_val = v.clone();
                                self.eval_expr(value)?
                            };
                            if matcher_keys_unique {
                                obj.insert_unique(k.clone(), mapped);
                            } else {
                                obj.insert(k.clone(), mapped);
                            }
                        }
                        if !copy {
                            self.current_frame_mut().this_val = this.clone();
                        }
                    }
                }
            }
        }

        Ok(JsltValue::object(obj))
    }
}

// Member access with null propagation
fn obj_get(target: &JsltValue, key: &ObjectKey) -> JsltValue {
    let k = match key {
        ObjectKey::Ident(s, _) => s,
        ObjectKey::String(s, _) => s,
    };
    target.get(k).cloned().unwrap_or_default()
}

// In object construction, null/empty object/empty array values are omitted.
fn should_omit_object_field(value: &JsltValue) -> bool {
    match value {
        JsltValue::Null => true,
        JsltValue::Object(m) => m.is_empty(),
        JsltValue::Array(a) => a.is_empty(),
        _ => false,
    }
}

/// Sets `slot` to the `{"key": k, "value": v}` object that iterating over an object binds
/// to `.`. Reuses the object already in `slot` when nothing else holds it.
fn set_key_value_pair(slot: &mut JsltValue, k: &Arc<str>, v: &JsltValue) {
    if let JsltValue::Object(pair) = slot {
        if let Some(m) = Arc::get_mut(pair) {
            if let Some((_, key)) = m.get_index_mut(0) {
                *key = JsltValue::String(k.clone());
            }
            if let Some((_, value)) = m.get_index_mut(1) {
                *value = v.clone();
                return;
            }
        }
    }
    *slot = key_value_pair(k, v);
}

/// The `{"key": k, "value": v}` object that iterating over an object binds to `.`.
fn key_value_pair(k: &Arc<str>, v: &JsltValue) -> JsltValue {
    static NAMES: OnceLock<[Arc<str>; 2]> = OnceLock::new();
    let [key_name, value_name] = NAMES.get_or_init(|| ["key".into(), "value".into()]);
    let mut m = value::map_with_capacity(2);
    m.insert(key_name.clone(), JsltValue::String(k.clone()));
    m.insert(value_name.clone(), v.clone());
    JsltValue::object(m)
}

// Public entry point: evaluate a bound program against input JSON.
pub fn apply(
    bound: &BoundProgram,
    input: &Value,
    cfg: Option<EvalConfig>,
) -> Result<Value, RuntimeError> {
    let cfg = cfg.unwrap_or_default();
    let mut ev = Evaluator::new(bound, cfg);
    ev.eval_program(JsltValue::from_json_ref(input)).map(JsltValue::into_json).map_err(|e| *e)
}

pub fn apply_with_modules(
    bound: &BoundProgram,
    modules: &HashMap<String, (BoundProgram, bool)>,
    input: &Value,
    cfg: Option<EvalConfig>,
) -> Result<Value, RuntimeError> {
    apply_with_variables(bound, modules, input, &HashMap::default(), cfg)
}

/// Like [`apply_with_modules`], with values for the program's undeclared variables. Names the
/// program does not use are ignored; an undeclared variable with no value is a runtime error.
pub fn apply_with_variables(
    bound: &BoundProgram,
    modules: &HashMap<String, (BoundProgram, bool)>,
    input: &Value,
    variables: &HashMap<String, Value>,
    cfg: Option<EvalConfig>,
) -> Result<Value, RuntimeError> {
    let variables =
        variables.iter().map(|(k, v)| (k.clone(), JsltValue::from_json_ref(v))).collect();
    apply_value(bound, modules, JsltValue::from_json_ref(input), Some(variables), cfg)
        .map(JsltValue::into_json)
}

/// Like [`apply_with_variables`], on [`JsltValue`]s, so no JSON conversion is needed.
/// `None` is the same as no variables.
pub fn apply_value(
    bound: &BoundProgram,
    modules: &HashMap<String, (BoundProgram, bool)>,
    input: JsltValue,
    variables: Option<HashMap<String, JsltValue>>,
    cfg: Option<EvalConfig>,
) -> Result<JsltValue, RuntimeError> {
    let cfg = cfg.unwrap_or_default();
    let mut ev = Evaluator::new(bound, cfg);
    ev.variables = variables.filter(|v| !v.is_empty());

    if !modules.is_empty() {
        let mut runtimes = HashMap::with_capacity(modules.len());
        for (key, (child, _callable)) in modules {
            runtimes.insert(key.clone(), ev.init_module_runtime(child, &input).map_err(|e| *e)?);
        }
        ev.modules = shared_modules(runtimes);
    }

    ev.eval_program(input).map_err(|e| *e)
}

fn shared_modules(modules: HashMap<String, ModuleRuntime<'_>>) -> Modules<'_> {
    (!modules.is_empty()).then(|| Rc::new(modules))
}

fn map_stdlib_error(err: stdlib::StdlibError, fname: &str, span: Span) -> RuntimeError {
    match err {
        stdlib::StdlibError::Arity { expected, got } => RuntimeError::TypeError {
            msg: format!("{} expects {} arguments, got {}", fname, expected, got),
            span,
        },
        stdlib::StdlibError::Type(msg) => RuntimeError::TypeError { msg, span },
        stdlib::StdlibError::Semantic(msg) => {
            RuntimeError::Internal(format!("builtin `{}` failed: {}", fname, msg))
        }
    }
}

/// Hash consistent with `Value` equality: object key order is ignored, and `0.0 == -0.0`.
fn json_hash(v: &JsltValue, state: &impl std::hash::BuildHasher) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut h = state.build_hasher();
    match v {
        JsltValue::Null => 0u8.hash(&mut h),
        JsltValue::Bool(b) => (1u8, b).hash(&mut h),
        JsltValue::Number(n) => match (n.as_i64(), n.as_u64()) {
            (Some(i), _) => (2u8, i).hash(&mut h),
            (None, Some(u)) => (3u8, u).hash(&mut h),
            _ => {
                let f = n.as_f64().unwrap_or(0.0);
                (4u8, if f == 0.0 { 0 } else { f.to_bits() }).hash(&mut h)
            }
        },
        JsltValue::String(s) => (5u8, s).hash(&mut h),
        JsltValue::Array(items) => {
            6u8.hash(&mut h);
            for item in items.iter() {
                json_hash(item, state).hash(&mut h);
            }
        }
        JsltValue::Object(map) => {
            let mut acc = 0u64;
            for (k, val) in map.iter() {
                acc = acc.wrapping_add(state.hash_one((k, json_hash(val, state))));
            }
            (7u8, acc).hash(&mut h);
        }
    }
    h.finish()
}

/// String concatenation renders non-string operands as JSON (`"a" + null` is `"anull"`).
/// Appends `v` to `out` as string concatenation does: strings as is, other values as JSON.
fn push_concat_part(out: &mut std::string::String, v: &JsltValue) {
    use std::fmt::Write;
    match v {
        JsltValue::String(s) => out.push_str(s),
        other => {
            let _ = write!(out, "{other}");
        }
    }
}

/// Repeat count for `string * n`: numbers truncate toward zero; anything else, or a
/// negative count, repeats zero times.
fn repeat_count(v: &JsltValue) -> usize {
    match v {
        JsltValue::Number(n) => {
            let count = n.as_i64().unwrap_or_else(|| n.as_f64().unwrap_or(0.0) as i64);
            usize::try_from(count).unwrap_or(0)
        }
        _ => 0,
    }
}

/// Null operands give null. Integer operands use (wrapping, like Java `long`) integer math; anything else uses f64.
fn numeric_op(
    lv: &JsltValue,
    rv: &JsltValue,
    span: Span,
    int_op: fn(i64, i64) -> i64,
    float_op: fn(f64, f64) -> f64,
) -> Eval<JsltValue> {
    if lv.is_null() || rv.is_null() {
        return Ok(JsltValue::null());
    }
    if let (Some(a), Some(b)) = (lv.as_i64(), rv.as_i64()) {
        return Ok(JsltValue::number_i64(int_op(a, b)));
    }
    let expect_num =
        || RuntimeError::TypeError { msg: "numeric operation expects number".into(), span };
    let a = lv.as_f64_checked().ok_or_else(expect_num)?;
    let b = rv.as_f64_checked().ok_or_else(expect_num)?;
    let res = float_op(a, b);
    if !res.is_finite() {
        return Err(Box::new(RuntimeError::NonFiniteNumber { span }));
    }
    Ok(JsltValue::number_f64(res))
}

#[cfg(test)]
mod tests {
    use super::*;
    use binder::{
        BoundExpr as B, BoundFunction, BoundObjectEntry as BOE, CaptureSpec, FunctionId,
        ObjectKey as OK, ResolvedVar as RV,
    };
    use serde_json::json;

    fn sp() -> ast::Span {
        // Minimal span for tests
        ast::Span { start: 0, end: 0, line: 1, column: 1 }
    }

    // Helper to quickly build a BoundProgram with lets/body only.
    fn prog_with(lets: Vec<(&str, B)>, body: B, functions: Vec<BoundFunction>) -> BoundProgram {
        BoundProgram {
            functions,
            lets: lets.into_iter().map(|(n, e)| (n.to_string(), e)).collect(),
            body,
            builtin_count: 0,
            imported_modules: HashMap::default(),
            externals: Vec::new(),
        }
    }

    #[test]
    fn scoped_let_values_are_released_when_the_scope_ends() {
        let block = B::LetBlock(
            vec![(0, B::String("temporary".into(), sp()))],
            Box::new(B::Var(RV::Local(0), sp())),
            sp(),
        );
        let p = prog_with(vec![], B::Null(sp()), vec![]);
        let mut ev = Evaluator::new(&p, EvalConfig::default());
        ev.push_frame(Frame { locals: Vec::new(), this_val: JsltValue::null(), active_fun: None });
        assert_eq!(ev.eval_expr(&block).unwrap(), JsltValue::string("temporary"));
        assert_eq!(ev.current_frame().locals, vec![JsltValue::null()]);
    }

    #[test]
    fn identity_dot_returns_input() {
        let p = prog_with(vec![], B::This(sp()), vec![]);
        let input = json!({"a": 1});
        let out = apply(&p, &input, None).unwrap();
        assert_eq!(out, input);
    }

    #[test]
    fn member_access_and_null_propagation() {
        // .a on an object
        let body = B::Member(Box::new(B::This(sp())), OK::Ident("a".into(), sp()), sp());
        let p = prog_with(vec![], body, vec![]);
        let input = json!({"a": 2, "b": 3});
        let out = apply(&p, &input, None).unwrap();
        assert_eq!(out, json!(2));

        // .a on non-object → null
        let input2 = json!(true);
        let out2 = apply(&p, &input2, None).unwrap();
        assert_eq!(out2, json!(null));

        // missing member → null
        let input3 = json!({"x": 1});
        let out3 = apply(&p, &input3, None).unwrap();
        assert_eq!(out3, json!(null));
    }

    #[test]
    fn index_and_slice_semantics() {
        // String indexing and slicing
        let body_idx = B::Index(Box::new(B::This(sp())), Box::new(B::NumberInt(1, sp())), sp());
        let p_idx = prog_with(vec![], body_idx, vec![]);
        let out_idx = apply(&p_idx, &json!("héllo"), None).unwrap();
        assert_eq!(out_idx, json!("é"));

        let body_slice = B::Slice {
            target: Box::new(B::This(sp())),
            start: Some(Box::new(B::NumberInt(1, sp()))),
            end: Some(Box::new(B::NumberInt(4, sp()))),
            span: sp(),
        };
        let p_slice = prog_with(vec![], body_slice, vec![]);
        let out_slice = apply(&p_slice, &json!("hello"), None).unwrap();
        assert_eq!(out_slice, json!("ell"));

        // Array indexing negative and OOB → null
        let body_idx_neg =
            B::Index(Box::new(B::This(sp())), Box::new(B::NumberInt(-1, sp())), sp());
        let p_idx_neg = prog_with(vec![], body_idx_neg, vec![]);
        let out_idx_neg = apply(&p_idx_neg, &json!([1, 2, 3]), None).unwrap();
        assert_eq!(out_idx_neg, json!(3));

        let body_idx_oob =
            B::Index(Box::new(B::This(sp())), Box::new(B::NumberInt(99, sp())), sp());
        let p_idx_oob = prog_with(vec![], body_idx_oob, vec![]);
        let out_idx_oob = apply(&p_idx_oob, &json!([1, 2, 3]), None).unwrap();
        assert_eq!(out_idx_oob, json!(null));
    }

    #[test]
    fn arithmetic_and_type_errors() {
        // 1 + 2
        let body_add =
            B::Add(Box::new(B::NumberInt(1, sp())), Box::new(B::NumberInt(2, sp())), sp());
        let p_add = prog_with(vec![], body_add, vec![]);
        let out_add = apply(&p_add, &json!(null), None).unwrap();
        assert_eq!(out_add, json!(3));

        // "a" + "b" -> "ab"
        let body_cat = B::Add(
            Box::new(B::String("a".into(), sp())),
            Box::new(B::String("b".into(), sp())),
            sp(),
        );
        let p_cat = prog_with(vec![], body_cat, vec![]);
        let out_cat = apply(&p_cat, &json!(null), None).unwrap();
        assert_eq!(out_cat, json!("ab"));

        // "a" + 1 -> "a1"
        let body_mix =
            B::Add(Box::new(B::String("a".into(), sp())), Box::new(B::NumberInt(1, sp())), sp());
        let p_mix = prog_with(vec![], body_mix, vec![]);
        let out_mix = apply(&p_mix, &json!(null), None).unwrap();
        assert_eq!(out_mix, json!("a1"));

        // 1 + "b" -> "1b"
        let body_mix2 =
            B::Add(Box::new(B::NumberInt(1, sp())), Box::new(B::String("b".into(), sp())), sp());
        let p_mix2 = prog_with(vec![], body_mix2, vec![]);
        let out_mix2 = apply(&p_mix2, &json!(null), None).unwrap();
        assert_eq!(out_mix2, json!("1b"));
    }

    #[test]
    fn comparisons_and_equality() {
        // Deep object equality order-insensitive
        // But to compare a vs b, use lets to bind both and compare vars
        // let l0 = a; let l1 = b; l0 == l1
        // Build body: Eq( Var(Local(0)), Var(Local(1)) )
        // First run with input = a, then overwrite second let with b via a second program
        // However evaluator binds lets from expressions; here both lets read '.' so both become input.
        // Instead, run two separate programs:
        // Program p_ab: lets ["l0"=. , "l1"=.], but we won't use this trick.
        // Simpler: directly compare with bound literals:
        // The above is awkward. Let's instead test equality through evaluator's deep_eq by constructing JsltValue via ObjectLiteral:
        let body_obj_left = B::ObjectLiteral(
            vec![
                BOE::Pair {
                    key: B::String("x".into(), sp()),
                    value: B::NumberInt(1, sp()),
                    dynamic: false,
                },
                BOE::Pair {
                    key: B::String("y".into(), sp()),
                    value: B::ArrayLiteral(vec![B::Bool(true, sp()), B::Null(sp())], sp()),
                    dynamic: false,
                },
            ],
            sp(),
        );
        let body_obj_right = B::ObjectLiteral(
            vec![
                BOE::Pair {
                    key: B::String("y".into(), sp()),
                    value: B::ArrayLiteral(vec![B::Bool(true, sp()), B::Null(sp())], sp()),
                    dynamic: false,
                },
                BOE::Pair {
                    key: B::String("x".into(), sp()),
                    value: B::NumberInt(1, sp()),
                    dynamic: false,
                },
            ],
            sp(),
        );
        let body_eq_objs = B::Eq(Box::new(body_obj_left), Box::new(body_obj_right), sp());
        let p_eq = prog_with(vec![], body_eq_objs, vec![]);
        let out = apply(&p_eq, &json!(null), None).unwrap();
        assert_eq!(out, json!(true));

        // Mixed-type comparison should error
        let p_cmp_err = prog_with(
            vec![],
            B::Lt(Box::new(B::String("a".into(), sp())), Box::new(B::NumberFloat(1.0, sp())), sp()),
            vec![],
        );
        let err = apply(&p_cmp_err, &json!(null), None).unwrap_err();
        match err {
            RuntimeError::TypeError { .. } => {}
            _ => panic!("expected TypeError, got {err:?}"),
        }
    }

    #[test]
    fn logical_short_circuiting() {
        // true or (1/0) must short-circuit and not fail
        let body_div_zero =
            B::Div(Box::new(B::NumberFloat(1.0, sp())), Box::new(B::NumberFloat(0.0, sp())), sp());
        let body_or = B::Or(Box::new(B::Bool(true, sp())), Box::new(body_div_zero), sp());
        let p_or = prog_with(vec![], body_or, vec![]);
        let out_or = apply(&p_or, &json!(null), None).unwrap();
        assert_eq!(out_or, json!(true));

        // false and (1/0) must short-circuit and not fail
        let body_and = B::And(
            Box::new(B::Bool(false, sp())),
            Box::new(B::Div(
                Box::new(B::NumberFloat(1.0, sp())),
                Box::new(B::NumberFloat(0.0, sp())),
                sp(),
            )),
            sp(),
        );
        let p_and = prog_with(vec![], body_and, vec![]);
        let out_and = apply(&p_and, &json!(null), None).unwrap();
        assert_eq!(out_and, json!(false));
    }

    #[test]
    fn truthiness_rules() {
        // if (.) 1 else 2 with different inputs
        let body = B::If {
            cond: Box::new(B::This(sp())),
            then_br: Box::new(B::NumberInt(1, sp())),
            else_br: Box::new(B::NumberInt(2, sp())),
            span: sp(),
        };
        let p = prog_with(vec![], body, vec![]);

        assert_eq!(apply(&p, &json!(null), None).unwrap(), json!(2)); // null -> falsey
        assert_eq!(apply(&p, &json!(false), None).unwrap(), json!(2)); // false -> falsey
        assert_eq!(apply(&p, &json!(true), None).unwrap(), json!(1)); // true -> truthy
        assert_eq!(apply(&p, &json!(0), None).unwrap(), json!(2)); // 0 -> falsey
        assert_eq!(apply(&p, &json!(2), None).unwrap(), json!(1)); // non-zero -> truthy
        assert_eq!(apply(&p, &json!(""), None).unwrap(), json!(2)); // empty string falsey
        assert_eq!(apply(&p, &json!("x"), None).unwrap(), json!(1)); // non-empty string truthy
        assert_eq!(apply(&p, &json!([]), None).unwrap(), json!(2)); // empty array falsey
        assert_eq!(apply(&p, &json!([0]), None).unwrap(), json!(1)); // non-empty array truthy
        assert_eq!(apply(&p, &json!({}), None).unwrap(), json!(2)); // empty object falsey
        assert_eq!(apply(&p, &json!({"a":1}), None).unwrap(), json!(1)); // non-empty object truthy
    }

    #[test]
    fn function_call_with_capture() {
        // let x = 2; def addx(y) x + y; addx(3) => 5
        // Top-level let slot 0 is 'x'
        let lets = vec![("x", B::NumberInt(2, sp()))];

        // Function body: Add(Var Captured(depth=1, slot=0), Var Local(0))  // x + y
        let fid = FunctionId(0);
        let fun = BoundFunction {
            id: fid,
            name: "addx".to_string(),
            params: vec!["y".into()],
            lets: vec![],
            captures: vec![CaptureSpec { depth: 1, slot: 0 }],
            body: B::Add(
                Box::new(B::Var(RV::Captured { depth: 1, slot: 0 }, sp())),
                Box::new(B::Var(RV::Local(0), sp())),
                sp(),
            ),
            _synthetic: None,
        };

        // Call addx(3)
        let body = B::Call { id: fid, args: vec![B::NumberInt(3, sp())], span: sp() };
        let p = prog_with(lets, body, vec![fun]);

        let out = apply(&p, &json!(null), None).unwrap();
        assert_eq!(out, json!(5));
    }

    #[test]
    fn evaluation_budget_and_recursion_limit() {
        // Budget: set to very low value to trigger BudgetExceeded
        let p = prog_with(
            vec![],
            // Build a nested expression to exceed steps quickly: (((((((1+1)+1)+1)+1)+1)+1)
            B::Add(
                Box::new(B::Add(
                    Box::new(B::Add(
                        Box::new(B::NumberInt(1, sp())),
                        Box::new(B::NumberInt(1, sp())),
                        sp(),
                    )),
                    Box::new(B::Add(
                        Box::new(B::NumberInt(1, sp())),
                        Box::new(B::NumberInt(1, sp())),
                        sp(),
                    )),
                    sp(),
                )),
                Box::new(B::Add(
                    Box::new(B::Add(
                        Box::new(B::NumberInt(1, sp())),
                        Box::new(B::NumberInt(1, sp())),
                        sp(),
                    )),
                    Box::new(B::Add(
                        Box::new(B::NumberInt(1, sp())),
                        Box::new(B::NumberInt(2, sp())),
                        sp(),
                    )),
                    sp(),
                )),
                sp(),
            ),
            vec![],
        );
        let cfg = EvalConfig {
            max_steps: Some(3),
            max_call_depth: Some(100),
            budget_check_at: Some(1),
            ..Default::default()
        };
        let err = apply(&p, &json!(null), Some(cfg)).unwrap_err();
        match err {
            RuntimeError::BudgetExceeded(_) => {}
            _ => panic!("expected BudgetExceeded, got {err:?}"),
        }

        // Recursion: function that calls itself unconditionally
        let fid = FunctionId(1);
        let self_call = B::Call { id: fid, args: vec![], span: sp() };
        let fun = BoundFunction {
            id: fid,
            name: "recur".into(),
            params: vec![],
            lets: vec![],
            captures: vec![],
            body: self_call,
            _synthetic: None,
        };
        let body = B::Call { id: fid, args: vec![], span: sp() };
        let p2 = prog_with(vec![], body, vec![fun]);

        let cfg2 = EvalConfig {
            max_steps: Some(10_000),
            max_call_depth: Some(8),
            budget_check_at: Some(1),
            ..Default::default()
        };
        let err2 = apply(&p2, &json!(null), Some(cfg2)).unwrap_err();
        match err2 {
            RuntimeError::RecursionExceeded(_) => {}
            _ => panic!("expected RecursionExceeded, got {err2:?}"),
        }
    }
}
