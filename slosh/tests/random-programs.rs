//! Random programs, for what no one thinks to write a test for.
//!
//! - The same program must do the same when every allocation collects (SLOSH_GC_STRESS, which also
//!   panics at the use of a freed object or a stale register).
//! - Programs of defers, errors and continuations, through builtins that call Lisp, must do what
//!   the model below does.  The model is short enough to read: it is the contract.
//!
//! A short run by default, the same programs each time.  For a long one with other programs:
//!
//!     SLOSH_FUZZ_SECONDS=600 SLOSH_FUZZ_SEED=1000000 cargo test -p slosh --test random-programs
//!
//! A failure prints the program and its seed.

use std::collections::HashMap;
use std::fmt::{self, Write as _};
use std::path::Path;
use std::process::{Command, Stdio};
use std::sync::Mutex;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, Instant};

/// Programs of each kind in a normal run.
const PROGRAMS: u64 = 12;
/// A program that takes longer is skipped, some of the random ones explode.
const TIMEOUT: Duration = Duration::from_secs(20);

const SHRINK_TIME: Duration = Duration::from_secs(60);

/// SplitMix64.
struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^ (z >> 31)
    }

    fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }

    fn percent(&mut self, p: usize) -> bool {
        self.below(100) < p
    }

    fn pick<'a, T>(&mut self, from: &'a [T]) -> &'a T {
        &from[self.below(from.len())]
    }
}

struct Output {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

/// Run a program, None if it takes too long.
fn run(home: &Path, name: &str, program: &str, stress: bool) -> Option<Output> {
    let file = |ext: &str| home.join(format!("{name}-{stress}.{ext}"));
    let (script, out, err) = (file("slosh"), file("out"), file("err"));
    std::fs::write(&script, program).expect("write the program");
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_slosh"));
    cmd.arg(&script)
        .current_dir(home)
        .env("HOME", home)
        .env_remove("SLOSH_GC_STRESS")
        .stdin(Stdio::null())
        .stdout(std::fs::File::create(&out).expect("stdout"))
        .stderr(std::fs::File::create(&err).expect("stderr"));
    if stress {
        cmd.env("SLOSH_GC_STRESS", "1");
    }
    let mut child = cmd.spawn().expect("run slosh");
    let start = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().expect("wait for slosh") {
            break Some(status);
        }
        if start.elapsed() > TIMEOUT {
            child.kill().expect("stop slosh");
            child.wait().expect("wait for slosh");
            break None;
        }
        std::thread::sleep(Duration::from_millis(5));
    };
    let read = |path| String::from_utf8_lossy(&std::fs::read(path).expect("output")).into_owned();
    let output = status.map(|status| Output {
        code: status.code(),
        stdout: read(&out),
        stderr: read(&err),
    });
    for path in [script, out, err] {
        let _ = std::fs::remove_file(path);
    }
    output
}

/// Check programs on a few threads; check gives Ok(false) for one that was skipped.
fn check_programs(check: impl Fn(&Path, u64) -> Result<bool, String> + Sync) {
    let var = |name| {
        std::env::var(name)
            .ok()
            .map(|v| v.parse::<u64>().expect("a number"))
    };
    let seconds = var("SLOSH_FUZZ_SECONDS").map(Duration::from_secs);
    let first = var("SLOSH_FUZZ_SEED").unwrap_or(1);
    let home = tempfile::tempdir().expect("temp dir");
    let config = home.path().join(".config").join("slosh");
    std::fs::create_dir_all(&config).expect("config dir");
    std::fs::write(config.join("init.slosh"), "").expect("init.slosh");
    let threads = std::thread::available_parallelism().map_or(2, |n| n.get().div_ceil(2));
    let start = Instant::now();
    let next = AtomicU64::new(first);
    let checked = AtomicU64::new(0);
    let failure = Mutex::new(None);
    std::thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| {
                loop {
                    let seed = next.fetch_add(1, Ordering::Relaxed);
                    let done = match seconds {
                        Some(seconds) => start.elapsed() > seconds,
                        None => seed >= first + PROGRAMS,
                    };
                    if done || failure.lock().unwrap().is_some() {
                        break;
                    }
                    match check(home.path(), seed) {
                        Ok(true) => _ = checked.fetch_add(1, Ordering::Relaxed),
                        Ok(false) => {}
                        Err(msg) => {
                            *failure.lock().unwrap() = Some(format!("seed {seed}: {msg}"));
                        }
                    }
                }
            });
        }
    });
    if let Some(msg) = failure.into_inner().unwrap() {
        panic!("{msg}");
    }
    let (checked, tried) = (checked.into_inner(), next.into_inner() - first);
    println!("{checked} programs");
    assert!(checked * 2 > tried.min(PROGRAMS), "most were skipped");
}

/// Handles are printed for some values, a collection changes them.
fn without_handles(text: &str) -> String {
    let mut parts = text.split("idx: ");
    let mut res = parts.next().unwrap_or_default().to_string();
    for part in parts {
        res.push_str("idx: ");
        res.push_str(part.trim_start_matches(|c: char| c.is_ascii_digit()));
    }
    res
}

#[test]
fn programs_do_the_same_when_every_allocation_collects() {
    check_programs(|home, seed| {
        let program = values::program(seed);
        let name = format!("values-{seed}");
        let Some(normal) = run(home, &name, &program, false) else {
            return Ok(false);
        };
        let Some(stress) = run(home, &name, &program, true) else {
            return Ok(false);
        };
        let same = normal.code == stress.code
            && without_handles(&normal.stdout) == without_handles(&stress.stdout)
            && without_handles(&normal.stderr) == without_handles(&stress.stderr);
        // 1 is an error that nothing caught.
        if same && matches!(normal.code, Some(0 | 1)) && !normal.stderr.contains("panicked") {
            return Ok(true);
        }
        Err(format!(
            "{program}\n--- normal: {:?}\n{}{}\n--- stress: {:?}\n{}{}",
            normal.code, normal.stdout, normal.stderr, stress.code, stress.stdout, stress.stderr
        ))
    });
}

/// How slosh differs from the model, or None.
fn differs(home: &Path, name: &str, program: &control::Program, stress: bool) -> Option<String> {
    let (text, expected) = (program.to_string(), program.expected());
    // No model of how long it takes: it can not be told from one that never ends.
    let output = run(home, name, &text, stress)?;
    let lines: Vec<&str> = output
        .stdout
        .lines()
        .filter(|l| l.starts_with("form "))
        .collect();
    if output.code == Some(0) && lines == expected {
        return None;
    }
    let (lines, expected) = (lines.join("\n"), expected.join("\n"));
    Some(format!(
        "expected:\n{expected}\ngot:\n{lines}\n{:?} {}",
        output.code, output.stderr
    ))
}

#[test]
fn defers_errors_and_continuations_do_what_the_model_does() {
    check_programs(|home, seed| {
        let name = format!("control-{seed}");
        let mut program = control::program(seed);
        for stress in [false, true] {
            let Some(mut diff) = differs(home, &name, &program, stress) else {
                continue;
            };
            // Make it as small as possible.
            let start = Instant::now();
            while let Some((smaller, smaller_diff)) = program
                .smaller()
                .into_iter()
                .take_while(|_| start.elapsed() < SHRINK_TIME)
                .find_map(|p| differs(home, &name, &p, stress).map(|diff| (p, diff)))
            {
                (program, diff) = (smaller, smaller_diff);
            }
            return Err(format!("stress {stress}\n{program}\n{diff}"));
        }
        Ok(true)
    });
}

/// Programs that make and change all kinds of values, there is no model of what they do.
mod values {
    use super::*;

    struct Gen {
        rng: Rng,
        names: usize,
        /// Name, required arguments, has a rest argument.
        fns: Vec<(String, usize, bool)>,
    }

    pub fn program(seed: u64) -> String {
        let mut g = Gen {
            rng: Rng(seed),
            names: 0,
            fns: Vec::new(),
        };
        let mut out = String::from(
            "(def g0 (str \"g\" 0))\n(def g1 (list 1 (str \"x\" 2)))\n(def log (vec))\n",
        );
        for i in 0..2 + g.rng.below(4) {
            let mut vars: Vec<String> = (0..g.rng.below(4)).map(|_| g.name()).collect();
            let required = vars.len();
            let mut params = vars.join(" ");
            if g.rng.percent(25) {
                vars.push(g.name());
                params += &format!(" % {}", vars[vars.len() - 1]);
            }
            let rest = g.rng.percent(35);
            if rest {
                vars.push(g.name());
                params += &format!(" & {}", vars[vars.len() - 1]);
            }
            let body = g.exp(4, &vars, &[]);
            writeln!(out, "(defn f{i} ({params}) {body})").unwrap();
            g.fns.push((format!("f{i}"), required, rest));
        }
        for i in 0..5 {
            let exp = g.exp(4, &[], &[]);
            writeln!(out, "(prn \"r{i} \" (get-error {exp}))").unwrap();
        }
        out + "(prn \"g \" g0 g1 (len log) log)\n"
    }

    fn and(names: &[String], more: &[&String]) -> Vec<String> {
        names.iter().chain(more.iter().copied()).cloned().collect()
    }

    impl Gen {
        fn name(&mut self) -> String {
            self.names += 1;
            format!("v{}", self.names)
        }

        fn leaf(&mut self, vars: &[String]) -> String {
            if !vars.is_empty() && self.rng.percent(50) {
                return self.rng.pick(vars).clone();
            }
            match self.rng.below(8) {
                0 => self.rng.below(100).to_string(),
                1 => format!("\"s{}\"", self.rng.below(10)),
                2 => format!("(str \"t\" {})", self.rng.below(10)),
                3 => "nil".into(),
                4 => "'(1 (2 \"q\") 3)".into(),
                5 => "(vec 1 2)".into(),
                n => format!("g{}", n - 6),
            }
        }

        /// ks are the names of the continuations in scope.
        fn exp(&mut self, depth: usize, vars: &[String], ks: &[String]) -> String {
            if depth == 0 || self.rng.percent(8) {
                return self.leaf(vars);
            }
            let d = depth - 1;
            macro_rules! e {
                () => {
                    self.exp(d, vars, ks)
                };
                ($($v:expr),+) => {
                    self.exp(d, &and(vars, &[$($v),+]), ks)
                };
            }
            match self.rng.below(24) {
                n @ 0..=4 => {
                    let f = ["list", "list", "list", "vec", "str"][n];
                    let args: Vec<String> = (0..1 + self.rng.below(4)).map(|_| e!()).collect();
                    format!("({f} {})", args.join(" "))
                }
                5 => format!("(cons {} {})", e!(), e!()),
                6 => {
                    let (a, b) = (self.name(), self.name());
                    let (x, y) = (e!(), e!());
                    format!("(let ({a} {x} {b} {y}) {} {})", e!(&a, &b), e!(&a, &b))
                }
                7 if !vars.is_empty() => {
                    let v = self.rng.pick(vars).clone();
                    format!("(do (set! {v} {}) {})", e!(), e!())
                }
                8 => format!("(do (set! g{} {}) {})", self.rng.below(2), e!(), e!()),
                9 => {
                    let a = self.name();
                    format!("((fn ({a}) {}) {})", e!(&a), e!())
                }
                10 => {
                    let a = self.name();
                    format!("(str-map \"ab\" (fn ({a}) (str {a} {})))", e!(&a))
                }
                11 => {
                    let (a, b) = (self.name(), self.name());
                    let body = e!(&a, &b);
                    let args = format!("{} {} {}", e!(), e!(), e!());
                    format!("(apply (fn ({a} & {b}) {body}) (list {args}))")
                }
                12 => format!("(get-error {})", e!()),
                13 => format!("(err :k{} {})", self.rng.below(4), e!()),
                14 => format!("(do (defer (vec-push! log {})) {} {})", e!(), e!(), e!()),
                15 => {
                    let k = self.name();
                    let ks = and(ks, &[&k]);
                    let (x, y) = (self.exp(d, vars, &ks), self.exp(d, vars, &ks));
                    format!("(call/cc (fn ({k}) (do {x} {y})))")
                }
                16 | 17 if !ks.is_empty() => {
                    let k = self.rng.pick(ks).clone();
                    format!("({k} {})", e!())
                }
                18..=20 if !self.fns.is_empty() => {
                    let (f, required, rest) = self.rng.pick(&self.fns).clone();
                    let extra = if rest { self.rng.below(4) } else { 0 };
                    let args: Vec<String> = (0..required + extra).map(|_| e!()).collect();
                    format!("({f} {})", args.join(" "))
                }
                21 => {
                    let (x, y) = (e!(), e!());
                    format!("(eval (list 'list (list 'quote {x}) (list 'quote {y})))")
                }
                22 => {
                    let a = self.name();
                    let (x, y) = (e!(), e!(&a));
                    format!("(let ({a} {x}) (let (h (fn () {a})) (do (set! {a} {y}) (h))))")
                }
                23 => {
                    let (a, b) = (self.name(), self.name());
                    let x = e!(&b);
                    format!(
                        "(let ({a} 0 {b} nil) (do (while (< {a} 3) (do (set! {b} (cons {x} {b})) \
                         (set! {a} (+ {a} 1)))) {b}))"
                    )
                }
                _ => format!("(if {} {} {})", e!(), e!(), e!()),
            }
        }
    }
}

/// Programs of defers, errors and escapes, and the model that says what they do.
mod control {
    use super::*;

    #[derive(Clone, Debug)]
    enum Exp {
        Int(usize),
        Var(usize),
        /// Log a value and return it.
        Note(Box<Exp>),
        List(Vec<Exp>),
        Do(Vec<Exp>),
        /// Defers in the body run at the end of the let.
        Let(usize, Box<Exp>, Vec<Exp>),
        /// A let without variables.
        LetNone(Vec<Exp>),
        /// Call a vector to get the element.
        Element(Vec<Exp>, usize),
        /// Set a variable to the first, return the second.
        Set(usize, Box<Exp>, Box<Exp>),
        /// Only directly in the body of a function or a let.
        Defer(Box<Exp>),
        Err(usize),
        GetError(Vec<Exp>),
        CallCc(usize, Vec<Exp>),
        /// Call a continuation.
        Leave(usize, Box<Exp>),
        /// ((fn (v) body..) arg)
        Call(usize, Box<Exp>, Vec<Exp>),
        /// The same through a builtin.
        Apply(usize, Box<Exp>, Vec<Exp>),
        Eval(Vec<Exp>),
        /// eval of a quoted form: compiled then, and it sees no variables.
        EvalForm(Vec<Exp>),
        /// A builtin that calls the function twice, then the last one.
        StrMap(Vec<Exp>, Box<Exp>),
        /// Twice, then the last one.
        While(usize, Box<Exp>, Box<Exp>),
        /// One of the functions.
        Named(usize, Box<Exp>),
        /// An error of the VM, not from err.
        BadCall,
    }
    use Exp::*;

    impl Exp {
        /// The expressions and the bodies directly in this one.
        fn parts(&mut self) -> (Vec<&mut Exp>, Option<&mut Vec<Exp>>) {
            match self {
                Int(_) | Var(_) | Err(_) | BadCall => (vec![], None),
                Note(e) | Defer(e) | Leave(_, e) | Named(_, e) => (vec![e], None),
                Set(_, e, then) | While(_, e, then) => (vec![e, then], None),
                Let(_, e, body) | Call(_, e, body) | Apply(_, e, body) | StrMap(body, e) => {
                    (vec![e], Some(body))
                }
                List(body)
                | Do(body)
                | GetError(body)
                | CallCc(_, body)
                | Eval(body)
                | EvalForm(body)
                | LetNone(body)
                | Element(body, _) => (vec![], Some(body)),
            }
        }

        /// Whether all the names are in scope, and the defers where the model can handle them.
        fn is_valid(&self, names: &Names) -> bool {
            let ok = |e: &Exp| !matches!(e, Defer(_)) && e.is_valid(names);
            let body = |es: &[Exp], names: &Names| {
                !matches!(es.last(), None | Some(Defer(_))) && es.iter().all(|e| e.is_valid(names))
            };
            match self {
                Int(_) | Err(_) | BadCall => true,
                Var(v) => names.vars.contains(v),
                Note(e) | Defer(e) | Named(_, e) => ok(e),
                Leave(k, e) => names.ks.contains(k) && ok(e),
                Set(v, e, then) => names.vars.contains(v) && ok(e) && ok(then),
                While(_, e, then) => ok(e) && ok(then),
                Let(v, e, es) | Call(v, e, es) | Apply(v, e, es) => {
                    ok(e) && body(es, &names.var(*v))
                }
                StrMap(es, e) => ok(e) && body(es, names),
                List(es) | Do(es) => !es.is_empty() && es.iter().all(ok),
                Element(es, n) => *n < es.len() && es.iter().all(ok),
                GetError(es) | Eval(es) | LetNone(es) => body(es, names),
                EvalForm(es) => body(es, &Names::default()),
                CallCc(k, es) => {
                    let mut names = names.clone();
                    names.ks.push(*k);
                    body(es, &names)
                }
            }
        }

        /// All that is one step smaller, some of it not valid.
        fn smaller(&self) -> Vec<Exp> {
            let mut res = Vec::new();
            if !matches!(self, Int(_)) {
                res.push(Int(0));
            }
            let mut copy = self.clone();
            let (exps, body) = copy.parts();
            res.extend(exps.iter().map(|e| (**e).clone()));
            res.extend(body.iter().flat_map(|es| es.iter()).cloned());
            let (exps, bodies) = (exps.len(), body.map_or(0, |es| es.len()));
            for i in 0..exps {
                for smaller in copy.parts().0[i].smaller() {
                    let mut new = self.clone();
                    *new.parts().0[i] = smaller;
                    res.push(new);
                }
            }
            for i in 0..bodies {
                let mut new = self.clone();
                new.parts().1.expect("a body").remove(i);
                res.push(new);
            }
            for i in 0..bodies {
                for smaller in copy.parts().1.expect("a body")[i].smaller() {
                    let mut new = self.clone();
                    new.parts().1.expect("a body")[i] = smaller;
                    res.push(new);
                }
            }
            res
        }
    }

    struct Body<'a>(&'a [Exp]);

    impl fmt::Display for Body<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            for exp in self.0 {
                write!(f, " {exp}")?;
            }
            Ok(())
        }
    }

    impl fmt::Display for Exp {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Int(n) => write!(f, "{n}"),
                Var(v) => write!(f, "v{v}"),
                Note(e) => write!(f, "(note {e})"),
                List(es) => write!(f, "(list{})", Body(es)),
                Do(es) => write!(f, "(do{})", Body(es)),
                Let(v, e, body) => write!(f, "(let (v{v} {e}){})", Body(body)),
                LetNone(body) => write!(f, "(let (){})", Body(body)),
                Element(es, n) => write!(f, "((vec{}) {n})", Body(es)),
                Set(v, e, then) => write!(f, "(do (set! v{v} {e}) {then})"),
                Defer(e) => write!(f, "(defer {e})"),
                Err(key) => write!(f, "(err :k{key} \"text\")"),
                GetError(body) => write!(f, "(key (get-error{}))", Body(body)),
                CallCc(k, body) => write!(f, "(call/cc (fn (k{k}){}))", Body(body)),
                Leave(k, e) => write!(f, "(k{k} {e})"),
                Call(v, e, body) => write!(f, "((fn (v{v}){}) {e})", Body(body)),
                Apply(v, e, body) => {
                    write!(f, "(apply (fn (v{v}){}) (list {e}))", Body(body))
                }
                Eval(body) => write!(f, "(eval (list (fn (){})))", Body(body)),
                EvalForm(body) => write!(f, "(eval '(do{}))", Body(body)),
                StrMap(body, then) => write!(
                    f,
                    "(do (str-map \"ab\" (fn (c){} \"x\")) {then})",
                    Body(body)
                ),
                While(v, e, then) => write!(
                    f,
                    "(let (v{v} 0) (while (< v{v} 2) (do {e} (set! v{v} (+ v{v} 1)))) {then})"
                ),
                Named(n, e) => write!(f, "(f{n} {e})"),
                BadCall => write!(f, "(car 1)"),
            }
        }
    }

    #[derive(Clone)]
    enum Val {
        Int(usize),
        Key(String),
        List(Vec<Val>),
    }

    impl fmt::Display for Val {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Val::Int(n) => write!(f, "{n}"),
                Val::Key(key) => write!(f, ":{key}"),
                Val::List(vals) => write!(f, "({})", join(vals)),
            }
        }
    }

    fn join(vals: &[Val]) -> String {
        let vals: Vec<String> = vals.iter().map(|v| v.to_string()).collect();
        vals.join(" ")
    }

    /// Why code did not return.
    enum Exit {
        Error(String),
        Continuation(usize, Val),
    }

    type Res = Result<Val, Exit>;

    struct Model<'a> {
        fns: &'a [(usize, Vec<Exp>)],
        /// All names are different and nothing is recursive, so one map does.
        vars: HashMap<usize, Val>,
        log: Vec<Val>,
    }

    impl Model<'_> {
        /// Run a function: however it ends its defers run, the last one first.  One that does not
        /// return decides where it goes on instead.
        fn call(&mut self, body: &[Exp]) -> Res {
            let mut defers = Vec::new();
            let mut res = self.body(body, &mut defers);
            while let Some(defer) = defers.pop() {
                if let Result::Err(exit) = self.call(&[defer]) {
                    res = Result::Err(exit);
                }
            }
            res
        }

        fn body(&mut self, body: &[Exp], defers: &mut Vec<Exp>) -> Res {
            let mut res = Val::Int(0);
            for exp in body {
                res = self.exp(exp, defers)?;
            }
            Ok(res)
        }

        /// The defers of a let run at its end.
        fn let_body(&mut self, body: &[Exp], defers: &mut Vec<Exp>) -> Res {
            let outer = defers.len();
            let res = self.body(body, defers)?;
            while defers.len() > outer {
                let defer = defers.pop().expect("more than outer");
                self.call(&[defer])?;
            }
            Ok(res)
        }

        /// defers are those of the function exp is in.
        fn exp(&mut self, exp: &Exp, defers: &mut Vec<Exp>) -> Res {
            match exp {
                Int(n) => Ok(Val::Int(*n)),
                Var(v) => Ok(self.vars[v].clone()),
                Note(e) => {
                    let val = self.exp(e, defers)?;
                    self.log.push(val.clone());
                    Ok(val)
                }
                List(es) => {
                    let vals: Result<Vec<Val>, Exit> =
                        es.iter().map(|e| self.exp(e, defers)).collect();
                    Ok(Val::List(vals?))
                }
                Do(es) => self.body(es, defers),
                Element(es, n) => {
                    let vals: Result<Vec<Val>, Exit> =
                        es.iter().map(|e| self.exp(e, defers)).collect();
                    Ok(vals?.swap_remove(*n))
                }
                Let(v, e, body) => {
                    let val = self.exp(e, defers)?;
                    self.vars.insert(*v, val);
                    self.let_body(body, defers)
                }
                LetNone(body) => self.let_body(body, defers),
                Set(v, e, then) => {
                    let val = self.exp(e, defers)?;
                    self.vars.insert(*v, val);
                    self.exp(then, defers)
                }
                Defer(e) => {
                    defers.push((**e).clone());
                    Ok(Val::Int(0))
                }
                Err(key) => Result::Err(Exit::Error(format!("k{key}"))),
                BadCall => Result::Err(Exit::Error("rt".into())),
                GetError(body) => match self.call(body) {
                    Result::Err(Exit::Error(key)) => Ok(Val::Key(key)),
                    res => res,
                },
                CallCc(k, body) => match self.call(body) {
                    Result::Err(Exit::Continuation(to, val)) if to == *k => Ok(val),
                    res => res,
                },
                Leave(k, e) => {
                    let val = self.exp(e, defers)?;
                    Result::Err(Exit::Continuation(*k, val))
                }
                Call(v, e, body) | Apply(v, e, body) => {
                    let val = self.exp(e, defers)?;
                    self.vars.insert(*v, val);
                    self.call(body)
                }
                Eval(body) | EvalForm(body) => self.call(body),
                StrMap(body, then) => {
                    self.call(body)?;
                    self.call(body)?;
                    self.exp(then, defers)
                }
                While(v, e, then) => {
                    for i in 0..2 {
                        self.vars.insert(*v, Val::Int(i));
                        self.exp(e, defers)?;
                    }
                    self.vars.insert(*v, Val::Int(2));
                    self.exp(then, defers)
                }
                Named(n, e) => {
                    let val = self.exp(e, defers)?;
                    let (v, body) = &self.fns[*n];
                    self.vars.insert(*v, val);
                    self.call(body)
                }
            }
        }
    }

    struct Gen {
        rng: Rng,
        names: usize,
        fns: usize,
    }

    /// The names in scope.
    #[derive(Clone, Default)]
    struct Names {
        vars: Vec<usize>,
        ks: Vec<usize>,
    }

    impl Names {
        fn var(&self, v: usize) -> Self {
            let mut names = self.clone();
            names.vars.push(v);
            names
        }
    }

    impl Gen {
        fn name(&mut self) -> usize {
            self.names += 1;
            self.names
        }

        /// The body of a function or a let.
        fn body(&mut self, depth: usize, names: &Names) -> Vec<Exp> {
            let mut body = Vec::new();
            for _ in 0..self.rng.below(4) {
                let exp = Box::new(self.exp(depth, names));
                body.push(if self.rng.percent(70) {
                    Defer(exp)
                } else {
                    *exp
                });
            }
            body.push(self.exp(depth, names));
            body
        }

        fn exp(&mut self, depth: usize, names: &Names) -> Exp {
            if depth == 0 || self.rng.percent(5) {
                return match self.rng.below(8) {
                    0 => Err(self.rng.below(4)),
                    1 => BadCall,
                    2 | 3 if !names.ks.is_empty() => Leave(
                        *self.rng.pick(&names.ks),
                        Box::new(Int(self.rng.below(100))),
                    ),
                    4 | 5 if !names.vars.is_empty() => {
                        Note(Box::new(Var(*self.rng.pick(&names.vars))))
                    }
                    _ => Note(Box::new(Int(self.rng.below(100)))),
                };
            }
            let d = depth - 1;
            macro_rules! e {
                () => {
                    Box::new(self.exp(d, names))
                };
            }
            match self.rng.below(24) {
                0 => Note(e!()),
                1 | 2 => List((0..1 + self.rng.below(3)).map(|_| *e!()).collect()),
                3 => Do(vec![*e!(), *e!()]),
                4..=6 => {
                    let v = self.name();
                    Let(v, e!(), self.body(d, &names.var(v)))
                }
                7 if !names.vars.is_empty() => Set(*self.rng.pick(&names.vars), e!(), e!()),
                8 | 9 => GetError(self.body(d, names)),
                10 | 11 => {
                    let k = self.name();
                    let mut names = names.clone();
                    names.ks.push(k);
                    CallCc(k, self.body(d, &names))
                }
                12 if !names.ks.is_empty() => Leave(*self.rng.pick(&names.ks), e!()),
                13 => {
                    let v = self.name();
                    Call(v, e!(), self.body(d, &names.var(v)))
                }
                14 => {
                    let v = self.name();
                    Apply(v, e!(), self.body(d, &names.var(v)))
                }
                15 => Eval(self.body(d, names)),
                16 => EvalForm(self.body(d, &Names::default())),
                17 | 18 => StrMap(self.body(d, names), e!()),
                19 => {
                    let v = self.name();
                    While(v, e!(), e!())
                }
                20 => LetNone(self.body(d, names)),
                21 => {
                    let es: Vec<Exp> = (0..1 + self.rng.below(3)).map(|_| *e!()).collect();
                    let n = self.rng.below(es.len());
                    Element(es, n)
                }
                _ if self.fns > 0 => Named(self.rng.below(self.fns), e!()),
                _ => *e!(),
            }
        }
    }

    #[derive(Clone)]
    pub struct Program {
        /// The variable and the body of each function, it uses only those before it.
        fns: Vec<(usize, Vec<Exp>)>,
        forms: Vec<Exp>,
    }

    pub fn program(seed: u64) -> Program {
        let mut g = Gen {
            rng: Rng(seed),
            names: 0,
            fns: 0,
        };
        let mut fns = Vec::new();
        for _ in 0..4 {
            let v = g.name();
            fns.push((v, g.body(3, &Names::default().var(v))));
            g.fns += 1;
        }
        let forms = (0..40)
            .map(|_| GetError(g.body(4, &Names::default())))
            .collect();
        Program { fns, forms }
    }

    impl fmt::Display for Program {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            f.write_str(
                "(def log (vec))\n\
                 (defn note (x) (vec-push! log x) x)\n\
                 (defn key (x) (if (err? x) (car x) x))\n\
                 (defn show (i x) (prn \"form \" i \" \" x \" \" log) (set! log (vec)))\n",
            )?;
            for (i, (v, body)) in self.fns.iter().enumerate() {
                writeln!(f, "(defn f{i} (v{v}){})", Body(body))?;
            }
            for (i, form) in self.forms.iter().enumerate() {
                writeln!(f, "(show {i} {form})")?;
            }
            Ok(())
        }
    }

    impl Program {
        /// The lines it must print.
        pub fn expected(&self) -> Vec<String> {
            let forms = self.forms.iter().enumerate();
            let lines = forms.map(|(i, form)| {
                let mut model = Model {
                    fns: &self.fns,
                    vars: HashMap::new(),
                    log: Vec::new(),
                };
                let Ok(val) = model.exp(form, &mut Vec::new()) else {
                    unreachable!("get-error returns")
                };
                format!("form {i} {val} [{}]", join(&model.log))
            });
            lines.collect()
        }

        /// All programs that are one step smaller, the smallest first.
        pub fn smaller(&self) -> Vec<Program> {
            if self.forms.len() > 1 {
                let one = |form: &Exp| Program {
                    fns: self.fns.clone(),
                    forms: vec![form.clone()],
                };
                return self.forms.iter().map(one).collect();
            }
            let mut res = Vec::new();
            for form in self.forms[0].smaller() {
                if matches!(form, GetError(_)) && form.is_valid(&Names::default()) {
                    let mut new = self.clone();
                    new.forms[0] = form;
                    res.push(new);
                }
            }
            for (i, (v, body)) in self.fns.iter().enumerate() {
                // As a call, that has the variable.
                for smaller in Call(*v, Box::new(Int(0)), body.clone()).smaller() {
                    if smaller.is_valid(&Names::default())
                        && let Call(v, _, body) = smaller
                    {
                        let mut new = self.clone();
                        new.fns[i] = (v, body);
                        res.push(new);
                    }
                }
            }
            res.sort_by_cached_key(|p| p.to_string().len());
            res
        }
    }
}
