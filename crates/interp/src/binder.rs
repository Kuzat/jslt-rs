use ast::Span;
use std::collections::{BTreeSet, HashMap};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FunctionId(pub usize);

// Where a variable comes from at runetime
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ResolvedVar {
    // In the current frame: slot index
    Local(usize),
    //Captured from an outer frame at 'depth' (1 = direct parent, 2 = grandparent, etc)
    Captured { depth: usize, slot: usize },
    // Special case for the '.'
    This,
}

/// Import path of Java JSLT's built-in experimental module.
pub const EXPERIMENTAL_MODULE_URI: &str = "http://jslt.schibsted.com/2018/experimental";

// Bound program mirrors the source program but replaces unresolved names with handles.
#[derive(Debug, Clone)]
pub struct BoundProgram {
    pub functions: Vec<BoundFunction>,
    pub lets: Vec<(String, BoundExpr)>,
    pub body: BoundExpr,
    pub builtin_count: usize,
    // Track imported modules for this program: key -> (bound program, callable)
    pub imported_modules: HashMap<String, (BoundProgram, bool)>,
    /// Variables with no declaration in scope. Like Java JSLT, they are supplied at apply time.
    pub externals: Vec<ExternalVar>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExternalVar {
    pub name: String,
    pub span: Span,
    /// Declared names that are close to `name`.
    pub suggestions: Vec<String>,
}

// Synthetic function kinds for imports
#[derive(Debug, Clone)]
pub(crate) enum SyntheticFun {
    // Namespace-local function inside imported module
    ImportedLocal {
        module_key: String,
        target_id: FunctionId,
    },
    // Callable module - call runs imported module's body with arg as '.'
    ImportedCallable {
        module_key: String,
        // The module's body is a function with a single argument '.'
    },
}

// Bound function holds closure metadata and the bound body
#[derive(Debug, Clone)]
pub struct BoundFunction {
    pub id: FunctionId,
    pub name: String,
    pub params: Vec<String>,
    // function-local lets: evaluated at call time after args are in place
    pub lets: Vec<(String, BoundExpr)>,
    // Captures in deterministic order the evaluator can materialize (e.g., Vec<ResolvedVarPlan>)
    // We store a stable list of (from_depth, slot) pairs in the order of first encounter.
    // e.g., for "let y = 10; def f(x) $x + $y; f(1)" we will have captures [(1,0)] for 'y' and [(0,0)] for 'x'"
    // the order is important for the evaluator to build the closure environment correctly.
    // so in the above exmaple, the closure will have 'y' in slot 0 and 'x' in slot 1.
    pub captures: Vec<CaptureSpec>,
    pub body: BoundExpr,
    // Synthetic callable? For imported functions we don't use body directly.
    // Keep Option to avoid changing existing code paths
    pub(crate) _synthetic: Option<SyntheticFun>,
}

// A capture is always from some outer scope; depth >= 1
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Ord, PartialOrd)]
pub struct CaptureSpec {
    pub depth: usize,
    pub slot: usize,
}

#[derive(Debug, Clone)]
pub enum BoundExpr {
    Null(Span),
    Bool(bool, Span),
    NumberFloat(f64, Span),
    NumberInt(i64, Span),
    String(std::sync::Arc<str>, Span),

    // Let block within expressions: (slot, bound-expr) pairs in order
    LetBlock(Vec<(usize, BoundExpr)>, Box<BoundExpr>, Span),

    // Context '.'
    This(Span),

    // Variables '$name'
    Var(ResolvedVar, Span),

    // Undeclared '$name', read from the variables passed at apply time
    External(String, Span),

    // Experimental module `group-by(array, key, value)`; key and value run per element
    GroupBy {
        array: Box<BoundExpr>,
        key: Box<BoundExpr>,
        value: Box<BoundExpr>,
        span: Span,
    },

    // Function calls 'f(a, b)'
    Call {
        id: FunctionId,
        args: Vec<BoundExpr>,
        span: Span,
    },

    // Unary
    Not(Box<BoundExpr>, Span),
    Neg(Box<BoundExpr>, Span),

    // Binary ops
    Add(Box<BoundExpr>, Box<BoundExpr>, Span),
    Sub(Box<BoundExpr>, Box<BoundExpr>, Span),
    Mul(Box<BoundExpr>, Box<BoundExpr>, Span),
    Div(Box<BoundExpr>, Box<BoundExpr>, Span),
    Mod(Box<BoundExpr>, Box<BoundExpr>, Span),
    Eq(Box<BoundExpr>, Box<BoundExpr>, Span),
    Ne(Box<BoundExpr>, Box<BoundExpr>, Span),
    Lt(Box<BoundExpr>, Box<BoundExpr>, Span),
    Le(Box<BoundExpr>, Box<BoundExpr>, Span),
    Gt(Box<BoundExpr>, Box<BoundExpr>, Span),
    Ge(Box<BoundExpr>, Box<BoundExpr>, Span),
    And(Box<BoundExpr>, Box<BoundExpr>, Span),
    Or(Box<BoundExpr>, Box<BoundExpr>, Span),
    // `l | r`: evaluate r with '.' bound to the value of l
    Pipe(Box<BoundExpr>, Box<BoundExpr>, Span),

    // Conditional
    If {
        cond: Box<BoundExpr>,
        then_br: Box<BoundExpr>,
        else_br: Box<BoundExpr>,
        span: Span,
    },

    // postfix: member, index/slice,  comprehensions
    ArrayLiteral(Vec<BoundExpr>, Span),
    ObjectLiteral(Vec<BoundObjectEntry>, Span),

    // Array comprehensions
    ArrayFor {
        seq: Box<BoundExpr>,
        // Per-element lets, evaluated before the filter and element
        lets: Vec<(usize, BoundExpr)>,
        elem: Box<BoundExpr>,
        filter: Option<Box<BoundExpr>>,
        span: Span,
    },

    ObjectFor {
        seq: Box<BoundExpr>,
        // Per-element lets, evaluated before the filter, key and value
        lets: Vec<(usize, BoundExpr)>,
        key: Box<BoundExpr>,
        value: Box<BoundExpr>,
        filter: Option<Box<BoundExpr>>,
        span: Span,
    },

    // member access: .k or ."quoted"
    Member(Box<BoundExpr>, ObjectKey, Span),

    // Indexing [i] and slicing [start:end] - we keep both; evaluator will implement semantics
    Index(Box<BoundExpr>, Box<BoundExpr>, Span),
    Slice {
        target: Box<BoundExpr>,
        start: Option<Box<BoundExpr>>,
        end: Option<Box<BoundExpr>>,
        span: Span,
    },
}

/// A set of object keys. Small sets, the usual case, are searched linearly, which is faster
/// than hashing the key; larger sets use a hash set.
#[derive(Debug, Clone, Default)]
pub struct KeySet {
    keys: Vec<(KeyPrefix, String)>,
    hashed: Option<std::collections::HashSet<String, foldhash::fast::RandomState>>,
}

/// The length and first 8 bytes of a key. Keys of at most 8 bytes are equal when their
/// prefixes are, so most comparisons need no byte-by-byte check.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct KeyPrefix(usize, u64);

impl KeyPrefix {
    fn of(key: &str) -> Self {
        let bytes = key.as_bytes();
        let mut head = [0u8; 8];
        let n = bytes.len().min(8);
        head[..n].copy_from_slice(&bytes[..n]);
        KeyPrefix(bytes.len(), u64::from_ne_bytes(head))
    }
}

impl KeySet {
    const LINEAR_MAX: usize = 8;

    pub fn contains(&self, key: &str) -> bool {
        match &self.hashed {
            Some(set) => set.contains(key),
            None => {
                let prefix = KeyPrefix::of(key);
                self.keys.iter().any(|(p, k)| *p == prefix && (key.len() <= 8 || k == key))
            }
        }
    }

    pub fn insert(&mut self, key: String) {
        if self.contains(&key) {
            return;
        }
        if let Some(set) = &mut self.hashed {
            set.insert(key);
            return;
        }
        self.keys.push((KeyPrefix::of(&key), key));
        if self.keys.len() > Self::LINEAR_MAX {
            self.hashed =
                Some(std::mem::take(&mut self.keys).into_iter().map(|(_, k)| k).collect());
        }
    }
}

impl Extend<String> for KeySet {
    fn extend<I: IntoIterator<Item = String>>(&mut self, iter: I) {
        iter.into_iter().for_each(|k| self.insert(k));
    }
}

impl FromIterator<String> for KeySet {
    fn from_iter<I: IntoIterator<Item = String>>(iter: I) -> Self {
        let mut set = KeySet::default();
        set.extend(iter);
        set
    }
}

#[derive(Debug, Clone)]
pub enum BoundObjectEntry {
    /// `key : value`; `dynamic` is set for computed keys.
    Pair { key: BoundExpr, value: BoundExpr, dynamic: bool },
    /// `* : value`, matching the fields of `.` followed by the keys in `path`. `skip_keys`
    /// holds the excluded keys and the literal's static keys, which the matcher does not copy.
    Wildcard { value: BoundExpr, skip_keys: KeySet, path: Vec<String> },
}

/// Where an object matcher takes its fields from, following Java's rules.
#[derive(Debug, Clone)]
enum MatchContext {
    /// Static keys from the nearest `.` the context restarts at.
    Path(Vec<String>),
    /// Matchers are not allowed here.
    Fail(&'static str),
}

impl BoundExpr {
    pub fn span(&self) -> Span {
        use BoundExpr::*;
        match self {
            Null(s) => *s,
            Bool(_, s) => *s,
            NumberFloat(_, s) => *s,
            NumberInt(_, s) => *s,
            String(_, s) => *s,
            LetBlock(_, _, s) => *s,
            This(s) => *s,
            Var(_, s) => *s,
            External(_, s) => *s,
            GroupBy { span, .. } => *span,
            Call { span, .. } => *span,
            Not(_, s) => *s,
            Neg(_, s) => *s,
            Add(_, _, s)
            | Sub(_, _, s)
            | Mul(_, _, s)
            | Div(_, _, s)
            | Mod(_, _, s)
            | Eq(_, _, s)
            | Ne(_, _, s)
            | Lt(_, _, s)
            | Le(_, _, s)
            | Gt(_, _, s)
            | Ge(_, _, s)
            | And(_, _, s)
            | Or(_, _, s)
            | Pipe(_, _, s) => *s,
            If { span, .. } => *span,
            ArrayLiteral(_, s) => *s,
            ObjectLiteral(_, s) => *s,
            ArrayFor { span, .. } => *span,
            ObjectFor { span, .. } => *span,
            Member(_, _, s) => *s,
            Index(_, _, s) => *s,
            Slice { span, .. } => *span,
        }
    }
}

#[derive(Debug, Clone)]
pub enum ObjectKey {
    Ident(String, Span),
    String(String, Span),
}

#[derive(Debug, thiserror::Error)]
pub enum BindError {
    #[error("unknown variable: `{name}` at {span:?}, did you mean: {suggestions:?}")]
    UnknownVariable { name: String, span: Span, suggestions: Vec<String> },
    #[error("unknown function: `{name}` at {span:?}, did you mean: {suggestions:?}")]
    UnknownFunction { name: String, span: Span, suggestions: Vec<String> },
    #[error("attempted to call a non-function expression at {span:?}")]
    NonFunctionCallee { span: Span },
    #[error("variable `{name}` is already declared in this scope at {span:?}")]
    DuplicateVariable { name: String, span: Span },
    #[error("Object matcher used inside {location} at {span:?}")]
    MatcherNotAllowed { location: &'static str, span: Span },
    #[error("Object matcher not allowed in objects which have dynamic keys at {span:?}")]
    MatcherWithDynamicKeys { span: Span },
    #[error("Invalid object declaration, duplicate key '{key}' at {span:?}")]
    DuplicateKey { key: String, span: Span },
    #[error("Function '{name}' needs {expected} parameters, got {got} at {span:?}")]
    ArityMismatch { name: String, expected: usize, got: usize, span: Span },
}

impl BindError {
    pub fn span(&self) -> Span {
        use BindError::*;
        match self {
            UnknownVariable { span, .. } => *span,
            UnknownFunction { span, .. } => *span,
            NonFunctionCallee { span } => *span,
            DuplicateVariable { span, .. } => *span,
            MatcherNotAllowed { span, .. } => *span,
            MatcherWithDynamicKeys { span } => *span,
            DuplicateKey { span, .. } => *span,
            ArityMismatch { span, .. } => *span,
        }
    }
}

#[derive(Debug, thiserror::Error)]
pub struct BindErrors {
    pub errors: Vec<BindError>,
}

impl std::fmt::Display for BindErrors {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for error in &self.errors {
            writeln!(f, "{}", error)?;
        }
        Ok(())
    }
}

fn suggest<'a>(name: &str, pool: impl IntoIterator<Item = &'a str>) -> Vec<String> {
    let mut scored: Vec<(usize, String)> =
        pool.into_iter().map(|cand| (edit_distance(name, cand), cand.to_string())).collect();
    scored.sort_by_key(|(d, s)| (*d, s.clone()));
    scored.into_iter().take(3).filter(|(d, _)| *d <= 3).map(|(_, s)| s).collect()
}

// small Levenshtein (no deps).
fn edit_distance(a: &str, b: &str) -> usize {
    let a: Vec<char> = a.chars().collect();
    let b: Vec<char> = b.chars().collect();
    let (m, n) = (a.len(), b.len());
    if m == 0 {
        return n;
    }
    if n == 0 {
        return m;
    }
    let mut dp = vec![0usize; n + 1];
    for (j, entry) in dp.iter_mut().enumerate().take(n + 1) {
        *entry = j;
    }
    for i in 1..=m {
        let mut prev = dp[0];
        dp[0] = i;
        for j in 1..=n {
            let temp = dp[j];
            let cost = if a[i - 1] == b[j - 1] { 0 } else { 1 };
            dp[j] = (dp[j] + 1).min(dp[j - 1] + 1).min(prev + cost);
            prev = temp;
        }
    }
    dp[n]
}

fn let_names(lets: &[ast::Let]) -> impl Iterator<Item = (&str, Span)> {
    lets.iter().flat_map(|l| &l.bindings).map(|b| (b.name.name.as_str(), b.name.span))
}

#[derive(Debug, Default)]
struct VarFrame {
    // Slot is the index in 'order'. A shadowing declaration gets a new slot, so an inner scope
    // never overwrites the outer variable.
    order: Vec<String>,
}

impl VarFrame {
    fn new() -> Self {
        Self { order: Vec::new() }
    }
    fn define(&mut self, name: &str) -> usize {
        self.order.push(name.to_string());
        self.order.len() - 1
    }
    fn lookup(&self, name: &str) -> Option<usize> {
        self.order.iter().rposition(|n| n == name)
    }
    fn len(&self) -> usize {
        self.order.len()
    }
    fn truncate(&mut self, len: usize) {
        self.order.truncate(len);
    }
}

#[derive(Debug)]
struct LoadedModule {
    // Bound program of the imported module
    bound: BoundProgram,
    // Whether it had a final expression
    callable: bool,
}

/// Two namespaces per spec: variables (let/params) and functions (def)
#[derive(Debug)]
struct Env<'a> {
    // variable frames: innermost at the back
    var_stack: Vec<VarFrame>,

    // Function namespace: grows as we see 'def' at top level or inner scopes
    fun_ns: HashMap<String, FunctionId>,

    // For deterministic suggestions
    fun_names_sorted: BTreeSet<String>,

    // For capture detection: during resolution of a function body, we collect outer captures used
    // key = a unique id currently being bound
    current_fun: Option<FunctionId>,
    // For each function being bound, a set of (depth, slot) captures discovered
    fun_captures: HashMap<FunctionId, BTreeSet<CaptureSpec>>,

    // Map for qualified imported function names: "alias:name" -> FunctionId"
    imported_fun_ns: HashMap<String, FunctionId>,

    // Span resolver needs original program info
    // Pass them through visit methods. Kept here as a marker for design; not used directly.
    _phantom: std::marker::PhantomData<&'a ()>,
}

impl<'a> Env<'a> {
    fn new() -> Self {
        Self {
            var_stack: vec![VarFrame::new()],
            fun_ns: HashMap::new(),
            fun_names_sorted: BTreeSet::new(),
            current_fun: None,
            fun_captures: HashMap::new(),
            imported_fun_ns: HashMap::new(),
            _phantom: std::marker::PhantomData,
        }
    }

    fn push_vars(&mut self) {
        self.var_stack.push(VarFrame::new());
    }
    fn pop_vars(&mut self) {
        self.var_stack.pop();
    }

    fn define_var(&mut self, name: &str) -> usize {
        let frame = self.var_stack.last_mut().expect("at least one frame");
        frame.define(name)
    }

    fn lookup_var(&mut self, name: &str) -> Option<ResolvedVar> {
        // Search from innermost to outermost
        for (depth, frame) in self.var_stack.iter().rev().enumerate() {
            if let Some(slot) = frame.lookup(name) {
                return if depth == 0 {
                    Some(ResolvedVar::Local(slot))
                } else {
                    // Record capture for current function if any
                    if let Some(fid) = self.current_fun {
                        self.fun_captures
                            .entry(fid)
                            .or_default()
                            .insert(CaptureSpec { depth, slot });
                    }
                    Some(ResolvedVar::Captured { depth, slot })
                };
            }
        }
        None
    }

    fn define_fun(&mut self, name: &str, id: FunctionId) {
        self.fun_ns.insert(name.to_string(), id);
        self.fun_names_sorted.insert(name.to_string());
    }

    fn lookup_fun(&self, name: &str) -> Option<FunctionId> {
        self.fun_ns.get(name).copied()
    }

    fn begin_fun(&mut self, id: FunctionId) {
        assert!(self.current_fun.is_none());
        self.current_fun = Some(id);
        self.fun_captures.entry(id).or_default();
    }

    fn end_fun(&mut self, id: FunctionId) -> Vec<CaptureSpec> {
        assert_eq!(self.current_fun, Some(id));
        self.current_fun = None;
        let mut caps: Vec<CaptureSpec> =
            self.fun_captures.remove(&id).unwrap_or_default().into_iter().collect();
        // Deterministic order: by (depth asc, slot asc)
        caps.sort_by_key(|c| (c.depth, c.slot));
        caps
    }

    fn var_suggestions(&self, miss: &str) -> Vec<String> {
        // Gather all visible variables names for suggestions
        let mut pool = BTreeSet::new();
        for f in &self.var_stack {
            for n in &f.order {
                pool.insert(n.clone());
            }
        }
        suggest(miss, pool.iter().map(|s| s.as_str()))
    }

    fn fun_suggestions(&self, miss: &str) -> Vec<String> {
        suggest(miss, self.fun_names_sorted.iter().map(|s| s.as_str()))
    }

    fn define_imported_fun(&mut self, qual: &str, id: FunctionId) {
        self.imported_fun_ns.insert(qual.to_string(), id);
        self.fun_names_sorted.insert(qual.to_string());
    }

    fn lookup_fun_any(&self, name: &str) -> Option<FunctionId> {
        if let Some(fid) = self.lookup_fun(name) {
            Some(fid)
        } else {
            self.imported_fun_ns.get(name).copied()
        }
    }
}

pub struct Binder {
    env: Env<'static>,
    functions: Vec<BoundFunction>,
    next_fun_id: usize,
    builtin_count: usize,

    // Imported modules table
    modules: HashMap<String, LoadedModule>,

    errors: Vec<BindError>,
    externals: Vec<ExternalVar>,
    // Aliases of the experimental module
    experimental_aliases: Vec<String>,

    match_ctx: MatchContext,
}

impl Default for Binder {
    fn default() -> Self {
        Self::new()
    }
}

impl Binder {
    pub fn new() -> Self {
        let mut env = Env::new();

        // Seed built-in functions from stdlib registry
        let registry = stdlib::Registry::shared();
        for name in registry.names() {
            if let Some(id) = registry.get_id(name) {
                env.define_fun(name, FunctionId(id));
            }
        }

        Self {
            env,
            functions: Vec::new(),
            next_fun_id: registry.len(), // reserve space for builtins
            builtin_count: registry.len(),
            modules: HashMap::new(),
            errors: Vec::new(),
            externals: Vec::new(),
            experimental_aliases: Vec::new(),
            match_ctx: MatchContext::Path(Vec::new()),
        }
    }

    fn alloc_fun_id(&mut self) -> FunctionId {
        let id = FunctionId(self.next_fun_id);
        self.next_fun_id += 1;
        id
    }

    // Load/resolve module path into BoundProgram once; detect cycles via external driver (ModuleLoader)
    // Here we expect the driver to call into bind_program for submodules as needed;  for simplicity
    // we provide a public "register_imported_module" used by the driver/compiler
    pub fn register_imported_module(&mut self, key: &str, bound: BoundProgram, callable: bool) {
        self.modules.insert(key.to_string(), LoadedModule { bound, callable });
    }

    // Wire import alias:
    // - namespace (not callable): provide alias:name -> target function ids (resuing the imported module function ids offset)
    // - callable: create a new synthetic function id bound to ImportedCallable
    /// Wires `alias` to the built-in experimental module ([`EXPERIMENTAL_MODULE_URI`]).
    pub fn wire_experimental_alias(&mut self, alias: &str) {
        self.experimental_aliases.push(alias.to_string());
    }

    pub fn wire_import_alias(&mut self, alias: &str, module_key: &str) {
        let lm = match self.modules.get(module_key) {
            Some(m) => m,
            None => return,
        };

        if lm.callable {
            // callable module -> create a synthetic function alias
            let fid = self.alloc_fun_id();
            let bf = BoundFunction {
                id: fid,
                name: alias.to_string(),
                params: vec!["dot".to_string()], // arity 1 by convention
                lets: vec![],
                captures: vec![],
                // body unused for synthetic
                body: BoundExpr::Null(Span { start: 0, end: 0, line: 1, column: 1 }),
                _synthetic: Some(SyntheticFun::ImportedCallable {
                    module_key: module_key.to_string(),
                }),
            };
            self.functions.push(bf);
            self.env.define_imported_fun(alias, fid);
        } else {
            // namespace -> re-export each function under "alias:name"
            // we reassign fresh ids and map them as synthetic proxies that call imported function ids
            // Collect necessary information before mutating self
            let functions_to_add: Vec<_> = lm
                .bound
                .functions
                .iter()
                .map(|f| {
                    let qual = format!("{}:{}", alias, f.name);
                    (qual, f.params.clone(), f.id, f.name.clone())
                })
                .collect();

            // Now we can modify self without borrowing lm
            for (qual, params, target_id, _name) in functions_to_add {
                let fid = self.alloc_fun_id();
                let proxy = BoundFunction {
                    id: fid,
                    name: qual.clone(),
                    params,
                    lets: vec![],
                    captures: vec![],
                    body: BoundExpr::Null(Span::zero()),
                    _synthetic: Some(SyntheticFun::ImportedLocal {
                        module_key: module_key.to_string(),
                        target_id,
                    }),
                };
                self.functions.push(proxy);
                self.env.define_imported_fun(&qual, fid);
            }
        }
    }

    // Entry point
    pub fn bind_program(&mut self, p: &ast::Program) -> Result<BoundProgram, BindErrors> {
        // 1) Pre-declare all top-level functions so they are visible after their decl point only.
        //    we choose "visible after declaration": We fill as we go through defs in order.
        //    If you want "all defs visible everywhere" semantics, first pass could collect names.
        for d in &p.defs {
            let id = self.alloc_fun_id();
            self.env.define_fun(&d.name.name, id);
            // We do NOT bind bodies yet; we do it in a second pass to allow forward usage only if desired
            // The spec doesn't require hoisting; we'll bind in order so earlier defs are visible to later code.
        }

        // Pre-declare all top-level lets so they are visible after their decl point only.
        self.check_duplicate_lets(&p.lets);
        for l in &p.lets {
            for b in &l.bindings {
                let _slot = self.env.define_var(&b.name.name);
            }
        }

        // 2) Bind defs in order, producing closure captures and bound bodies
        for d in &p.defs {
            let fid = self.env.lookup_fun(&d.name.name).expect("just inserted");

            // New var scope for function params; track captures into outer frames
            self.env.begin_fun(fid);
            self.env.push_vars();
            // define parameters first
            for param in &d.params {
                self.env.define_var(&param.name);
            }
            // predeclare let names in order so their slots follow params
            let param_names = d.params.iter().map(|p| (p.name.as_str(), p.span));
            self.check_duplicate_names(param_names.chain(let_names(&d.lets)));
            for l in &d.lets {
                for b in &l.bindings {
                    self.env.define_var(&b.name.name);
                }
            }
            let outer_ctx =
                std::mem::replace(&mut self.match_ctx, MatchContext::Fail("function declaration"));
            // bind let values in order
            let mut def_lets = Vec::new();
            for l in &d.lets {
                for b in &l.bindings {
                    let val = self.bind_expr_recovery(&b.value);
                    def_lets.push((b.name.name.clone(), val));
                }
            }
            // bind body
            let body = self.bind_expr_recovery(&d.body);
            self.match_ctx = outer_ctx;
            let captures = self.env.end_fun(fid);
            self.env.pop_vars();

            self.functions.push(BoundFunction {
                id: fid,
                name: d.name.name.clone(),
                params: d.params.iter().map(|p| p.name.clone()).collect(),
                lets: def_lets,
                captures,
                body,
                _synthetic: None,
            });
        }

        // 3) Bind top-level lets values now that their names/slots exists
        let mut lets = Vec::new();
        for l in &p.lets {
            for b in &l.bindings {
                let bound_value = self.bind_expr_recovery(&b.value);
                lets.push((b.name.name.clone(), bound_value));
            }
        }

        // 4) bind program body (optional)
        let body = if let Some(body) = &p.body {
            self.bind_expr_recovery(body)
        } else {
            BoundExpr::Null(Span::zero())
        };

        // Check if we accumulated any errors
        if !self.errors.is_empty() {
            return Err(BindErrors { errors: std::mem::take(&mut self.errors) });
        }

        Ok(BoundProgram {
            functions: self.functions.clone(),
            lets,
            body,
            builtin_count: self.builtin_count,
            imported_modules: self
                .modules
                .iter()
                .map(|(k, lm)| (k.clone(), (lm.bound.clone(), lm.callable)))
                .collect(),
            externals: std::mem::take(&mut self.externals),
        })
    }

    /// Binds `alias:fn(...)` when `alias` is the experimental module.
    fn bind_experimental_call(
        &mut self,
        name: &str,
        args: &[ast::Expr],
        span: Span,
    ) -> Option<Result<BoundExpr, BindError>> {
        let (alias, fname) = name.split_once(':')?;
        if !self.experimental_aliases.iter().any(|a| a == alias) {
            return None;
        }
        if fname != "group-by" {
            return Some(Err(BindError::UnknownFunction {
                name: name.to_string(),
                span,
                suggestions: vec![format!("{alias}:group-by")],
            }));
        }
        if args.len() != 3 {
            return Some(Err(BindError::ArityMismatch {
                name: name.to_string(),
                expected: 3,
                got: args.len(),
                span,
            }));
        }
        let mut bound = args.iter().map(|a| Box::new(self.bind_expr_recovery(a)));
        let (array, key, value) = (bound.next()?, bound.next()?, bound.next()?);
        Some(Ok(BoundExpr::GroupBy { array, key, value, span }))
    }

    /// Like Java JSLT, a name may only be declared once in a let list. Inner scopes may shadow it.
    fn check_duplicate_lets(&mut self, lets: &[ast::Let]) {
        self.check_duplicate_names(let_names(lets));
    }

    fn check_duplicate_names<'a>(&mut self, names: impl Iterator<Item = (&'a str, Span)>) {
        let mut seen = std::collections::HashSet::new();
        for (name, span) in names {
            if !seen.insert(name) {
                self.errors.push(BindError::DuplicateVariable { name: name.to_string(), span });
            }
        }
    }

    fn var_frame_len(&self) -> usize {
        self.env.var_stack.last().map(|f| f.len()).unwrap_or(0)
    }

    /// Removes variables defined after `len`, ending the scope they were declared in.
    fn truncate_var_frame(&mut self, len: usize) {
        if let Some(frame) = self.env.var_stack.last_mut() {
            frame.truncate(len);
        }
    }

    /// Declares the variables of `lets` in the current frame and binds their values. The caller
    /// ends the scope with `truncate_var_frame`.
    fn bind_scoped_lets(&mut self, lets: &[ast::Let]) -> Vec<(usize, BoundExpr)> {
        self.check_duplicate_lets(lets);
        let slots: Vec<usize> = lets
            .iter()
            .flat_map(|l| &l.bindings)
            .map(|b| self.env.define_var(&b.name.name))
            .collect();
        lets.iter()
            .flat_map(|l| &l.bindings)
            .zip(slots)
            .map(|(b, slot)| (slot, self.bind_expr_recovery(&b.value)))
            .collect()
    }

    fn bind_expr_recovery(&mut self, e: &ast::Expr) -> BoundExpr {
        match self.bind_expr(e) {
            Ok(expr) => expr,
            Err(err) => {
                let span = e.span();
                self.errors.push(err);
                // Return a placeholder null expression at the error location
                BoundExpr::Null(span)
            }
        }
    }

    fn with_match_ctx<T>(&mut self, ctx: MatchContext, f: impl FnOnce(&mut Self) -> T) -> T {
        let saved = std::mem::replace(&mut self.match_ctx, ctx);
        let out = f(self);
        self.match_ctx = saved;
        out
    }

    fn bind_expr(&mut self, e: &ast::Expr) -> Result<BoundExpr, BindError> {
        use ast::Expr;
        // Operators, calls, lets, conditionals and objects pass the matcher context on; arrays
        // forbid matchers, and anything else restarts the context at its own `.`.
        let ctx = match e {
            Expr::If { .. }
            | Expr::Binary { .. }
            | Expr::Call { .. }
            | Expr::LetBlock { .. }
            | Expr::Group { .. }
            | Expr::ObjectLiteral { .. } => return self.bind_expr_inner(e),
            Expr::ArrayLiteral { .. } => MatchContext::Fail("array"),
            _ => MatchContext::Path(Vec::new()),
        };
        self.with_match_ctx(ctx, |b| b.bind_expr_inner(e))
    }

    fn bind_expr_inner(&mut self, e: &ast::Expr) -> Result<BoundExpr, BindError> {
        use ast::Expr;
        match e {
            Expr::Null(s) => Ok(BoundExpr::Null(*s)),
            Expr::Bool { value, span } => Ok(BoundExpr::Bool(*value, *span)),
            Expr::Number { lexeme, kind, span } => {
                match kind {
                    ast::NumericKind::Float => {
                        match lexeme.parse::<f64>() {
                            Ok(v) => Ok(BoundExpr::NumberFloat(v, *span)),
                            Err(_e) => {
                                // Parser/lexer should have validated; still, report a spanful binder error if it slips through
                                Err(BindError::UnknownVariable {
                                    name: format!("invalid-number: {}", lexeme),
                                    span: *span,
                                    suggestions: vec![],
                                })
                            }
                        }
                    }
                    ast::NumericKind::Int => {
                        match lexeme.parse::<i64>() {
                            Ok(v) => Ok(BoundExpr::NumberInt(v, *span)),
                            Err(_e) => {
                                // Parser/lexer should have validated; still, report a spanful binder error if it slips through
                                Err(BindError::UnknownVariable {
                                    name: format!("invalid-number: {}", lexeme),
                                    span: *span,
                                    suggestions: vec![],
                                })
                            }
                        }
                    }
                }
            }
            Expr::String { value, span } => Ok(BoundExpr::String(value.as_str().into(), *span)),
            Expr::LetBlock { lets, body, span } => {
                let base_len = self.var_frame_len();
                let blets = self.bind_scoped_lets(lets);
                let bbody = Box::new(self.bind_expr_recovery(body));
                self.truncate_var_frame(base_len);
                Ok(BoundExpr::LetBlock(blets, bbody, *span))
            }
            Expr::This(span) => Ok(BoundExpr::This(*span)),

            Expr::Variable { name } => {
                if let Some(v) = self.env.lookup_var(&name.name) {
                    Ok(BoundExpr::Var(v, name.span))
                } else {
                    self.externals.push(ExternalVar {
                        name: name.name.clone(),
                        span: name.span,
                        suggestions: self.env.var_suggestions(&name.name),
                    });
                    Ok(BoundExpr::External(name.name.clone(), name.span))
                }
            }

            Expr::If { cond, then_br, else_br, span } => Ok(BoundExpr::If {
                cond: Box::new(self.with_match_ctx(MatchContext::Path(Vec::new()), |b| {
                    b.bind_expr_recovery(cond)
                })),
                then_br: Box::new(self.bind_expr_recovery(then_br)),
                else_br: Box::new(match else_br {
                    Some(else_br) => self.bind_expr_recovery(else_br),
                    None => BoundExpr::Null(*span),
                }),
                span: *span,
            }),

            Expr::Unary { op, expr, span } => {
                use ast::UnaryOp;
                let inner = Box::new(self.bind_expr_recovery(expr));
                Ok(match op {
                    UnaryOp::Not => BoundExpr::Not(inner, *span),
                    UnaryOp::Neg => BoundExpr::Neg(inner, *span),
                })
            }

            Expr::Binary { op, left, right, span } => {
                use ast::BinaryOp::*;
                let l = Box::new(self.bind_expr_recovery(left));
                let r = Box::new(if matches!(op, Pipe) {
                    self.with_match_ctx(MatchContext::Path(Vec::new()), |b| {
                        b.bind_expr_recovery(right)
                    })
                } else {
                    self.bind_expr_recovery(right)
                });
                Ok(match op {
                    Mul => BoundExpr::Mul(l, r, *span),
                    Div => BoundExpr::Div(l, r, *span),
                    Rem => BoundExpr::Mod(l, r, *span),
                    Add => BoundExpr::Add(l, r, *span),
                    Sub => BoundExpr::Sub(l, r, *span),
                    Lt => BoundExpr::Lt(l, r, *span),
                    Le => BoundExpr::Le(l, r, *span),
                    Gt => BoundExpr::Gt(l, r, *span),
                    Ge => BoundExpr::Ge(l, r, *span),
                    Eq => BoundExpr::Eq(l, r, *span),
                    Ne => BoundExpr::Ne(l, r, *span),
                    And => BoundExpr::And(l, r, *span),
                    Or => BoundExpr::Or(l, r, *span),
                    Pipe => BoundExpr::Pipe(l, r, *span),
                })
            }

            Expr::Member { target, key, span } => {
                let t = Box::new(self.bind_expr_recovery(target));
                let bk = match key {
                    ast::MemberKey::Ident(id) => ObjectKey::Ident(id.name.clone(), id.span),
                    ast::MemberKey::Str { value, span } => ObjectKey::String(value.clone(), *span),
                };
                Ok(BoundExpr::Member(t, bk, *span))
            }

            Expr::Index { target, index, span } => Ok(BoundExpr::Index(
                Box::new(self.bind_expr_recovery(target)),
                Box::new(self.bind_expr_recovery(index)),
                *span,
            )),

            Expr::Slice { target, start, end, span } => Ok(BoundExpr::Slice {
                target: Box::new(self.bind_expr_recovery(target)),
                start: start.as_ref().map(|s| Box::new(self.bind_expr_recovery(s))),
                end: end.as_ref().map(|e| Box::new(self.bind_expr_recovery(e))),
                span: *span,
            }),

            Expr::Call { callee, args, span } => {
                // Only bare identifiers are functions; they parse as FunctionRef
                if let Expr::FunctionRef { name, span } = callee.as_ref() {
                    if let Some(bound) = self.bind_experimental_call(name, args, *span) {
                        return bound;
                    }
                    if let Some(fid) = self.env.lookup_fun_any(name) {
                        let mut bargs = Vec::with_capacity(args.len());
                        for a in args {
                            bargs.push(self.bind_expr_recovery(a));
                        }
                        Ok(BoundExpr::Call { id: fid, args: bargs, span: *span })
                    } else {
                        Err(BindError::UnknownFunction {
                            name: name.clone(),
                            span: *span,
                            suggestions: self.env.fun_suggestions(name),
                        })
                    }
                } else {
                    // Jslt does not have first-class functions; reject non-bare-id callees at bind time
                    Err(BindError::NonFunctionCallee { span: *span })
                }
            }

            Expr::ArrayLiteral { elements, span } => {
                let mut out = Vec::with_capacity(elements.len());
                for e in elements {
                    out.push(self.bind_expr_recovery(e));
                }
                Ok(BoundExpr::ArrayLiteral(out, *span))
            }

            Expr::ArrayFor { seq, lets, body, filter, span } => {
                let bseq = self.bind_expr_recovery(seq);
                let base_len = self.var_frame_len();
                let blets = self.bind_scoped_lets(lets);
                let bbody = self.bind_expr_recovery(body);
                let bfilter = filter.as_ref().map(|f| Box::new(self.bind_expr_recovery(f)));
                self.truncate_var_frame(base_len);
                Ok(BoundExpr::ArrayFor {
                    seq: Box::new(bseq),
                    lets: blets,
                    elem: Box::new(bbody),
                    filter: bfilter,
                    span: *span,
                })
            }

            Expr::ObjectLiteral { entries, span, .. } => {
                let has_dynamic_keys = entries.iter().any(|e| {
                    matches!(e, ast::ObjectEntry::Pair { key: ast::ObjectKey::Expr(_), .. })
                });
                let mut static_keys = std::collections::HashSet::new();
                let mut out_entries: Vec<BoundObjectEntry> = Vec::with_capacity(entries.len());
                for ent in entries {
                    match ent {
                        ast::ObjectEntry::Pair { key, value, .. } => {
                            let static_key = match key {
                                ast::ObjectKey::Ident(id) => Some((id.name.clone(), id.span)),
                                ast::ObjectKey::Str { value, span } => Some((value.clone(), *span)),
                                ast::ObjectKey::Expr(_) => None,
                            };
                            if let Some((k, span)) = &static_key {
                                if !static_keys.insert(k.clone()) && !has_dynamic_keys {
                                    self.errors.push(BindError::DuplicateKey {
                                        key: k.clone(),
                                        span: *span,
                                    });
                                }
                            }
                            let kexpr = match (&static_key, key) {
                                (Some((k, span)), _) => BoundExpr::String(k.as_str().into(), *span),
                                (None, ast::ObjectKey::Expr(e)) => self
                                    .with_match_ctx(MatchContext::Path(Vec::new()), |b| {
                                        b.bind_expr_recovery(e)
                                    }),
                                (None, _) => unreachable!("only computed keys are dynamic"),
                            };
                            let value_ctx = match (&self.match_ctx, &static_key) {
                                (MatchContext::Path(path), Some((k, _))) => {
                                    let mut path = path.clone();
                                    path.push(k.clone());
                                    MatchContext::Path(path)
                                }
                                (MatchContext::Path(_), None) => {
                                    MatchContext::Fail("dynamic object")
                                }
                                (fail, _) => fail.clone(),
                            };
                            let vexpr =
                                self.with_match_ctx(value_ctx, |b| b.bind_expr_recovery(value));
                            out_entries.push(BoundObjectEntry::Pair {
                                key: kexpr,
                                value: vexpr,
                                dynamic: static_key.is_none(),
                            });
                        }
                        ast::ObjectEntry::Spread { value, exclude_keys, span, .. } => {
                            if has_dynamic_keys {
                                self.errors.push(BindError::MatcherWithDynamicKeys { span: *span });
                            }
                            let path = match &self.match_ctx {
                                MatchContext::Path(path) => path.clone(),
                                MatchContext::Fail(location) => {
                                    self.errors.push(BindError::MatcherNotAllowed {
                                        location,
                                        span: *span,
                                    });
                                    Vec::new()
                                }
                            };
                            let value = self.with_match_ctx(MatchContext::Path(Vec::new()), |b| {
                                b.bind_expr_recovery(value)
                            });
                            out_entries.push(BoundObjectEntry::Wildcard {
                                value,
                                skip_keys: exclude_keys.iter().cloned().collect(),
                                path,
                            });
                        }
                    }
                }
                for entry in &mut out_entries {
                    if let BoundObjectEntry::Wildcard { skip_keys, .. } = entry {
                        skip_keys.extend(static_keys.iter().cloned());
                    }
                }
                // Explicit pairs come first, so matcher-copied keys follow them in the output.
                out_entries.sort_by_key(|e| matches!(e, BoundObjectEntry::Wildcard { .. }));
                Ok(BoundExpr::ObjectLiteral(out_entries, *span))
            }

            Expr::ObjectFor { seq, lets, key, value, filter, span } => {
                let bseq = self.bind_expr_recovery(seq);
                let base_len = self.var_frame_len();
                let blets = self.bind_scoped_lets(lets);
                let bkey = self.bind_expr_recovery(key);
                let bvalue = self.bind_expr_recovery(value);
                let bfilter = filter.as_ref().map(|f| Box::new(self.bind_expr_recovery(f)));
                self.truncate_var_frame(base_len);
                Ok(BoundExpr::ObjectFor {
                    seq: Box::new(bseq),
                    lets: blets,
                    key: Box::new(bkey),
                    value: Box::new(bvalue),
                    filter: bfilter,
                    span: *span,
                })
            }

            Expr::Group { expr, .. } => Ok(self.bind_expr_recovery(expr)),

            Expr::FunctionRef { name, span } => {
                // Standalone reference appears (rare); resolve into a call-site only normally.
                // If it shows up as a value, reject here: not first-class. Report as unknown function
                Err(BindError::UnknownFunction {
                    name: name.clone(),
                    span: *span,
                    suggestions: self.env.fun_suggestions(name),
                })
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::KeySet;

    #[test]
    fn key_set_finds_keys_below_and_above_the_linear_limit() {
        for n in [0, 3, KeySet::LINEAR_MAX, KeySet::LINEAR_MAX + 1, 50] {
            let mut set: KeySet = (0..n).map(|i| format!("k{i}")).collect();
            set.insert("k0".to_string());
            assert!((0..n).all(|i| set.contains(&format!("k{i}"))), "{n}");
            assert!(!set.contains("missing"));
            assert!(!set.contains("k") && !set.contains("k0\0") && !set.contains(""));
        }
    }
}
