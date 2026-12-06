// -*- mode: quint; -*-
// Layer (a), the core evaluator: a CEK machine for the subset of Clojure that
// SCI analyses into its core nodes (sci/impl/analyzer.cljc, evaluator.cljc):
// constants, locals, if, do, let, fn, call, loop/recur, throw and try with
// catch and finally, and primitive calls, with println as the one effect.
// A program is a table of nodes; snabb.model.export builds it from a Clojure
// form, and model/quint/generated.qnt checks that this machine computes bb's
// answer for each generated program.
module eval {
  const Fuel: int     // steps before the machine gives up (a bounded loop)
  const LongMax: int  // Long/MAX_VALUE; TLC's ints stop at 2^31, so its instances use less

  type Val = VInt(int) | VBool(bool) | VNil | VStr(str) | VKw(str) | VClo(int) | VExc(str)

  // One analysed node. op names the kind; the other fields are its parts.
  type Node = { op: str, n: int, s: str, a: int, b: int, c: int, kids: List[int], names: List[str] }
  type Prog = int -> Node

  type Frame =
    | KIf({ th: int, el: int, env: int })
    | KDo({ node: int, i: int, env: int })
    | KLet({ node: int, i: int, env: int, outer: int }) // binding i is being evaluated in env; outer is the env before the first
    | KArgs({ node: int, done: List[Val], env: int }) // call: the fn, then each argument
    | KPrim({ node: int, done: List[Val], env: int })
    | KRecurArgs({ node: int, done: List[Val], env: int })
    | KTarget({ names: List[str], body: int, env: int }) // where recur lands: a loop or fn body
    | KThrow
    | KTry({ node: int, env: int })
    | KHandler({ node: int, env: int })  // env: the try's, where finally runs
    | KFinRet(Val)   // finally runs, then this value returns
    | KFinRaise(Val) // finally runs, then this exception goes on

  type Ctl = Eval({ node: int, env: int }) | Ret(Val) | Raise(Val)

  type M = {
    ctl: Ctl, stack: List[Frame],
    envs: int -> (str -> Val), nextEnv: int,
    clos: int -> { fnNode: int, env: int }, nextClo: int,
    out: List[List[Val]], steps: int, badRecur: bool,  // out: the arguments of each println
  }

  var prog: Prog
  var m: M

  pure val LongMin = -LongMax - 1

  pure def nd(op: str): Node = { op: op, n: 0, s: "", a: -1, b: -1, c: -1, kids: [], names: [] }

  pure def top(st: List[Frame]): Frame = st[st.length() - 1]
  pure def pop(st: List[Frame]): List[Frame] = st.slice(0, st.length() - 1)
  pure def push(st: List[Frame], f: Frame): List[Frame] = st.append(f)

  pure def truthy(v: Val): bool = match v { | VNil => false | VBool(b) => b | _ => true }

  pure def exc(msg: str): Val = VExc(msg)

  pure def asInt(v: Val): int = match v { | VInt(i) => i | _ => 0 }
  pure def isInt(v: Val): bool = match v { | VInt(_) => true | _ => false }

  pure def checked(i: int): Ctl =
    if (i > LongMax or i < LongMin) Raise(exc("integer overflow")) else Ret(VInt(i))

  // Primitive calls. Arithmetic on a non-number throws, as Clojure's casts do.
  pure def prim(op: str, args: List[Val]): Ctl =
    if (op == "+" or op == "-" or op == "*" or op == "<" or op == "inc") {
      if (not(args.foldl(true, (ok, v) => ok and isInt(v)))) Raise(exc("cannot be cast to java.lang.Number"))
      else if (op == "+") checked(args.foldl(0, (s, v) => s + asInt(v)))
      else if (op == "*") checked(args.foldl(1, (s, v) => s * asInt(v)))
      else if (op == "inc") checked(asInt(args[0]) + 1)
      else if (op == "-") checked(if (args.length() == 1) 0 - asInt(args[0])
                                  else args.slice(1, args.length()).foldl(asInt(args[0]), (s, v) => s - asInt(v)))
      else Ret(VBool(args.indices().forall(i => i == 0 or asInt(args[i - 1]) < asInt(args[i]))))
    }
    else if (op == "=") Ret(VBool(args.indices().forall(i => i == 0 or args[i - 1] == args[i])))
    else if (op == "not") Ret(VBool(not(truthy(args[0]))))
    else if (op == "ex-info") Ret(match args[0] { | VStr(s) => VExc(s) | _ => VExc("bad ex-info") })
    else if (op == "ex-message") Ret(match args[0] { | VExc(s) => VStr(s) | _ => VNil })
    else Raise(exc("unknown primitive"))

  pure def extend(mm: M, env: int, name: str, v: Val): M =
    { ...mm, envs: mm.envs.put(mm.nextEnv, mm.envs.get(env).put(name, v)), nextEnv: mm.nextEnv + 1 }

  pure def bindAll(mm: M, env: int, names: List[str], vals: List[Val]): M =
    names.indices().fold({ ...mm, envs: mm.envs.put(mm.nextEnv, mm.envs.get(env)), nextEnv: mm.nextEnv + 1 },
      (acc, i) => { ...acc, envs: acc.envs.put(mm.nextEnv, acc.envs.get(mm.nextEnv).put(names[i], vals[i])) })

  // Index of the innermost recur target, or -1.
  pure def targetIndex(st: List[Frame]): int =
    st.indices().fold(-1, (best, i) => match st[i] { | KTarget(_) => i | _ => best })

  pure def crossesTry(st: List[Frame], from: int): bool =
    st.indices().exists(i => i > from and (match st[i] { | KTry(_) => true | KHandler(_) => true | _ => false }))

  // Evaluate node `id` in env `env`: the first step of each kind of node.
  pure def enter(p: Prog, mm: M, id: int, env: int): M =
    val n = p.get(id)
    if (n.op == "int") { ...mm, ctl: Ret(VInt(n.n)) }
    else if (n.op == "str") { ...mm, ctl: Ret(VStr(n.s)) }
    else if (n.op == "kw") { ...mm, ctl: Ret(VKw(n.s)) }
    else if (n.op == "nil") { ...mm, ctl: Ret(VNil) }
    else if (n.op == "bool") { ...mm, ctl: Ret(VBool(n.n == 1)) }
    else if (n.op == "local") {
      ...mm, ctl: if (mm.envs.get(env).keys().contains(n.s)) Ret(mm.envs.get(env).get(n.s))
                  else Raise(exc("Unable to resolve symbol"))
    }
    else if (n.op == "if") { ...mm, ctl: Eval({ node: n.a, env: env }), stack: mm.stack.push(KIf({ th: n.b, el: n.c, env: env })) }
    else if (n.op == "do") {
      if (n.kids.length() == 0) { ...mm, ctl: Ret(VNil) }
      else { ...mm, ctl: Eval({ node: n.kids[0], env: env }), stack: mm.stack.push(KDo({ node: id, i: 1, env: env })) }
    }
    else if (n.op == "let" or n.op == "loop") {
      if (n.kids.length() == 0) {
        if (n.op == "loop")
          { ...mm, ctl: Eval({ node: n.a, env: env }), stack: mm.stack.push(KTarget({ names: [], body: n.a, env: env })) }
        else { ...mm, ctl: Eval({ node: n.a, env: env }) }
      }
      else { ...mm, ctl: Eval({ node: n.kids[0], env: env }), stack: mm.stack.push(KLet({ node: id, i: 0, env: env, outer: env })) }
    }
    else if (n.op == "fn") {
      { ...mm, ctl: Ret(VClo(mm.nextClo)), clos: mm.clos.put(mm.nextClo, { fnNode: id, env: env }), nextClo: mm.nextClo + 1 }
    }
    else if (n.op == "call") { ...mm, ctl: Eval({ node: n.a, env: env }), stack: mm.stack.push(KArgs({ node: id, done: [], env: env })) }
    else if (n.op == "prim" or n.op == "println" or n.op == "recur") {
      val k = if (n.op == "recur") KRecurArgs({ node: id, done: [], env: env }) else KPrim({ node: id, done: [], env: env })
      if (n.kids.length() == 0) { ...mm, ctl: Ret(VNil), stack: mm.stack.push(k) }  // resumed by the frame with no value pending
      else { ...mm, ctl: Eval({ node: n.kids[0], env: env }), stack: mm.stack.push(k) }
    }
    else if (n.op == "throw") { ...mm, ctl: Eval({ node: n.a, env: env }), stack: mm.stack.push(KThrow) }
    else if (n.op == "try") { ...mm, ctl: Eval({ node: n.a, env: env }), stack: mm.stack.push(KTry({ node: id, env: env })) }
    else { ...mm, ctl: Raise(exc("unknown node")) }

  // Apply function value f to args.
  pure def applyFn(p: Prog, mm: M, f: Val, args: List[Val]): M = match f {
    | VClo(ci) =>
      val c = mm.clos.get(ci)
      val fnode = p.get(c.fnNode)
      if (fnode.names.length() != args.length()) { ...mm, ctl: Raise(exc("Wrong number of args")) }
      else {
        // A named fn sees itself under its name, as (fn fact [n] ...) does.
        val m2 = if (fnode.s == "") bindAll(mm, c.env, fnode.names, args)
                 else bindAll(mm, c.env, [fnode.s].concat(fnode.names), [f].concat(args))
        val e = mm.nextEnv
        { ...m2, ctl: Eval({ node: fnode.a, env: e }),
                 stack: m2.stack.push(KTarget({ names: fnode.names, body: fnode.a, env: c.env })) }
      }
    | _ => { ...mm, ctl: Raise(exc("cannot be cast to clojure.lang.IFn")) }
  }

  // A value v returns to the top frame.
  pure def give(p: Prog, mm: M, v: Val): M =
    val st = mm.stack
    val rest = st.pop()
    match st.top() {
      | KIf(k) => { ...mm, stack: rest, ctl: if (truthy(v)) Eval({ node: k.th, env: k.env })
                                            else if (k.el < 0) Ret(VNil) else Eval({ node: k.el, env: k.env }) }
      | KDo(k) =>
        val kids = p.get(k.node).kids
        if (k.i >= kids.length()) { ...mm, stack: rest, ctl: Ret(v) }
        else { ...mm, stack: rest.push(KDo({ ...k, i: k.i + 1 })), ctl: Eval({ node: kids[k.i], env: k.env }) }
      | KLet(k) =>
        val n = p.get(k.node)
        val m2 = extend(mm, k.env, n.names[k.i], v)
        val e = mm.nextEnv
        if (k.i + 1 < n.kids.length())
          { ...m2, stack: rest.push(KLet({ ...k, i: k.i + 1, env: e })), ctl: Eval({ node: n.kids[k.i + 1], env: e }) }
        else if (n.op == "loop")
          // The loop's target keeps the env outside the loop; recur rebinds all names there.
          { ...m2, stack: rest.push(KTarget({ names: n.names, body: n.a, env: k.outer })), ctl: Eval({ node: n.a, env: e }) }
        else { ...m2, stack: rest, ctl: Eval({ node: n.a, env: e }) }
      | KArgs(k) =>
        val n = p.get(k.node)
        val done = k.done.append(v)
        if (done.length() <= n.kids.length())
          { ...mm, stack: rest.push(KArgs({ ...k, done: done })), ctl: Eval({ node: n.kids[done.length() - 1], env: k.env }) }
        else applyFn(p, { ...mm, stack: rest }, done[0], done.slice(1, done.length()))
      | KPrim(k) =>
        val n = p.get(k.node)
        val done = if (n.kids.length() == 0) [] else k.done.append(v)
        if (done.length() < n.kids.length())
          { ...mm, stack: rest.push(KPrim({ ...k, done: done })), ctl: Eval({ node: n.kids[done.length()], env: k.env }) }
        else if (n.op == "println")
          { ...mm, stack: rest, ctl: Ret(VNil), out: mm.out.append(done) }
        else { ...mm, stack: rest, ctl: prim(n.s, done) }
      | KRecurArgs(k) =>
        val n = p.get(k.node)
        val done = if (n.kids.length() == 0) [] else k.done.append(v)
        if (done.length() < n.kids.length())
          { ...mm, stack: rest.push(KRecurArgs({ ...k, done: done })), ctl: Eval({ node: n.kids[done.length()], env: k.env }) }
        else {
          val ti = targetIndex(rest)
          if (ti < 0) { ...mm, stack: rest, ctl: Raise(exc("recur outside loop")), badRecur: true }
          else match rest[ti] {
            | KTarget(t) =>
              if (t.names.length() != done.length()) { ...mm, stack: rest, ctl: Raise(exc("Mismatched argument count to recur")) }
              else {
                val m2 = bindAll(mm, t.env, t.names, done)
                { ...m2, stack: rest.slice(0, ti + 1), ctl: Eval({ node: t.body, env: mm.nextEnv }),
                         badRecur: mm.badRecur or crossesTry(rest, ti) }
              }
            | _ => mm
          }
        }
      | KTarget(_) => { ...mm, stack: rest, ctl: Ret(v) }
      | KThrow => { ...mm, stack: rest, ctl: match v { | VExc(_) => Raise(v) | _ => Raise(exc("cannot be cast to java.lang.Throwable")) } }
      | KTry(k) =>
        val n = p.get(k.node)
        if (n.c >= 0) { ...mm, stack: rest.push(KFinRet(v)), ctl: Eval({ node: n.c, env: k.env }) } else { ...mm, stack: rest, ctl: Ret(v) }
      | KHandler(k) =>
        val n = p.get(k.node)
        if (n.c >= 0) { ...mm, stack: rest.push(KFinRet(v)), ctl: Eval({ node: n.c, env: k.env }) } else { ...mm, stack: rest, ctl: Ret(v) }
      | KFinRet(r) => { ...mm, stack: rest, ctl: Ret(r) }
      | KFinRaise(e) => { ...mm, stack: rest, ctl: Raise(e) }
    }

  // An exception e meets the top frame.
  pure def raise(p: Prog, mm: M, e: Val): M =
    val st = mm.stack
    val rest = st.pop()
    match st.top() {
      | KTry(k) =>
        val n = p.get(k.node)
        if (n.b >= 0) {
          val m2 = extend(mm, k.env, n.s, e)
          { ...m2, stack: rest.push(KHandler({ node: k.node, env: k.env })), ctl: Eval({ node: n.b, env: mm.nextEnv }) }
        }
        else if (n.c >= 0) { ...mm, stack: rest.push(KFinRaise(e)), ctl: Eval({ node: n.c, env: k.env }) }
        else { ...mm, stack: rest, ctl: Raise(e) }
      | KHandler(k) =>
        val n = p.get(k.node)
        if (n.c >= 0) { ...mm, stack: rest.push(KFinRaise(e)), ctl: Eval({ node: n.c, env: k.env }) }
        else { ...mm, stack: rest, ctl: Raise(e) }
      | _ => { ...mm, stack: rest, ctl: Raise(e) }  // KFinRet, KFinRaise: the new exception replaces
    }

  pure def finished(mm: M): bool =
    mm.stack.length() == 0 and (match mm.ctl { | Eval(_) => false | _ => true })

  pure def step1(p: Prog, mm: M): M =
    if (finished(mm) or mm.steps >= Fuel) mm
    else {
      val m2 = match mm.ctl {
        | Eval(c) => enter(p, mm, c.node, c.env)
        | Ret(v) => give(p, mm, v)
        | Raise(e) => raise(p, mm, e)
      }
      { ...m2, steps: mm.steps + 1 }
    }

  pure def start(root: int): M = {
    ctl: Eval({ node: root, env: 0 }), stack: [], envs: Map(0 -> Map()), nextEnv: 1,
    clos: Map(), nextClo: 0, out: [], steps: 0, badRecur: false,
  }

  // Run to the end or out of fuel, as a pure function (fold has a fixed bound).
  pure def runTo(p: Prog, mm: M, n: int): M = 1.to(n).fold(mm, (acc, _) => step1(p, acc))

  pure def result(mm: M): Ctl = mm.ctl
  pure def isClo(c: Ctl): bool = match c { | Ret(v) => (match v { | VClo(_) => true | _ => false }) | _ => false }

  action load(p: Prog, root: int): bool = all { prog' = p, m' = start(root) }
  action step = all { prog' = prog, m' = step1(prog, m) }
  action steps(n: int): bool = all { prog' = prog, m' = runTo(prog, m, n) }

  // Rules

  // Every frame and the control name envs that exist: closures capture
  // environments, never a later binding of the same name.
  val envsExist = m.nextEnv == m.envs.keys().size()
  // An environment never changes once made: lexical scope.
  temporal envsImmutable = always(orKeep(
    m.envs.keys().forall(e => next(m.envs).get(e) == m.envs.get(e)), (prog, m)))
  // recur never unwinds through try: SCI's analyser refuses it, so a program
  // that does it is outside the subset.
  val noRecurAcrossTry = not(m.badRecur)
  // Output only grows: println cannot be undone by an exception.
  temporal outGrows = always(orKeep(
    m.out.length() <= next(m.out).length() and m.out.indices().forall(i => next(m.out)[i] == m.out[i]), (prog, m)))
}
