// -*- mode: quint; -*-
// The pumps of lib_proc.zig: how snabb, on one thread, feeds a child's
// stdin and collects its stdout and stderr (babashka.process :in, :out
// :string, :err :string) without the pool threads Java uses. A child runs
// a fixed program of reads and writes on pipes of Cap bytes each, blocking
// when its next step cannot go. The parent either pumps (every call that
// waits services whichever pipe is ready) or, as a future that runs at once
// would, does Java's copies one after another: all of :in, then :out to its
// end, then :err. Pumping never gets stuck and collects everything; the
// copies in order deadlock once a child fills the pipe the parent is not
// reading.
module pumps {
  const Cap: int
  // The child's program: R reads a byte of stdin, O and E write one.
  const Prog: List[str]
  // Pumped: lib_proc's pumps; else Java's copies in order on one thread.
  const Pumped: bool

  pure val inTotal = Prog.foldl(0, (n, op) => if (op == "R") n + 1 else n)
  pure val outTotal = Prog.foldl(0, (n, op) => if (op == "O") n + 1 else n)
  pure val errTotal = Prog.foldl(0, (n, op) => if (op == "E") n + 1 else n)

  var pc: int          // the child's next step; Prog.length() once it has exited
  var inLeft: int      // bytes of :in the parent has yet to write
  var inPipe: int
  var inClosed: bool
  var outPipe: int
  var errPipe: int
  var outGot: int
  var errGot: int
  // The copies in order: 0 feeding :in, 1 reading :out, 2 reading :err,
  // 3 waiting for the exit. Pumping stays at 0 until the exit is reaped.
  var phase: int
  var reaped: bool

  val childExited = pc == Prog.length()
  // A read at end of input: stdin closed and drained, the child goes on.
  val childCanStep = not(childExited) and (
    if (Prog[pc] == "R") inPipe > 0 or inClosed
    else if (Prog[pc] == "O") outPipe < Cap
    else errPipe < Cap)

  action init = all {
    pc' = 0, inLeft' = inTotal, inPipe' = 0, inClosed' = false, outPipe' = 0, errPipe' = 0,
    outGot' = 0, errGot' = 0, phase' = 0, reaped' = false,
  }

  action childStep = all {
    childCanStep,
    pc' = pc + 1,
    inPipe' = if (Prog[pc] == "R" and inPipe > 0) inPipe - 1 else inPipe,
    outPipe' = if (Prog[pc] == "O") outPipe + 1 else outPipe,
    errPipe' = if (Prog[pc] == "E") errPipe + 1 else errPipe,
    inLeft' = inLeft, inClosed' = inClosed, outGot' = outGot, errGot' = errGot, phase' = phase, reaped' = reaped,
  }

  // The parent's moves. Each keeps the child's variables.
  action feed = all {
    inLeft > 0, inPipe < Cap, not(childExited),
    inLeft' = inLeft - 1, inPipe' = inPipe + 1,
    pc' = pc, inClosed' = inClosed, outPipe' = outPipe, errPipe' = errPipe, outGot' = outGot, errGot' = errGot, phase' = phase, reaped' = reaped,
  }
  // A feed to a child that has exited ends: Java's copy fails, the pump closes.
  action closeIn = all {
    not(inClosed), inLeft == 0 or childExited,
    inClosed' = true, inLeft' = 0,
    pc' = pc, inPipe' = inPipe, outPipe' = outPipe, errPipe' = errPipe, outGot' = outGot, errGot' = errGot, phase' = phase, reaped' = reaped,
  }
  action readOut = all {
    outPipe > 0,
    outPipe' = outPipe - 1, outGot' = outGot + 1,
    pc' = pc, inLeft' = inLeft, inPipe' = inPipe, inClosed' = inClosed, errPipe' = errPipe, errGot' = errGot, phase' = phase, reaped' = reaped,
  }
  action readErr = all {
    errPipe > 0,
    errPipe' = errPipe - 1, errGot' = errGot + 1,
    pc' = pc, inLeft' = inLeft, inPipe' = inPipe, inClosed' = inClosed, outPipe' = outPipe, outGot' = outGot, phase' = phase, reaped' = reaped,
  }
  action advance = all {
    phase' = phase + 1,
    pc' = pc, inLeft' = inLeft, inPipe' = inPipe, inClosed' = inClosed, outPipe' = outPipe, errPipe' = errPipe, outGot' = outGot, errGot' = errGot, reaped' = reaped,
  }
  action reap = all {
    childExited, not(reaped),
    reaped' = true,
    pc' = pc, inLeft' = inLeft, inPipe' = inPipe, inClosed' = inClosed, outPipe' = outPipe, errPipe' = errPipe, outGot' = outGot, errGot' = errGot, phase' = phase,
  }

  // Pumping: any ready pipe, and the exit, as drive() polls them all.
  val pumpCanMove = (inLeft > 0 and inPipe < Cap and not(childExited)) or (not(inClosed) and (inLeft == 0 or childExited))
    or outPipe > 0 or errPipe > 0 or (childExited and not(reaped))
  action pump = any { feed, closeIn, readOut, readErr, reap }

  // In order: each copy blocks until it is done. A copy to the end of a
  // stream ends when the child has exited and the pipe is empty.
  val inOrderCanMove =
    if (phase == 0) (inLeft > 0 and inPipe < Cap and not(childExited)) or (not(inClosed) and (inLeft == 0 or childExited)) or inClosed
    else if (phase == 1) outPipe > 0 or (childExited and outPipe == 0)
    else if (phase == 2) errPipe > 0 or (childExited and errPipe == 0)
    else childExited and not(reaped)
  action inOrder = any {
    all { phase == 0, any { feed, closeIn, all { inClosed, advance } } },
    all { phase == 1, any { readOut, all { childExited, outPipe == 0, advance } } },
    all { phase == 2, any { readErr, all { childExited, errPipe == 0, advance } } },
    all { phase == 3, reap },
  }

  // Reaped and every pump finished: deref waits for the exit, then takes
  // what the captures hold, draining what came after it (pump-take*).
  val done = reaped and (if (Pumped) inClosed and outPipe == 0 and errPipe == 0 else phase == 3)
  val parentCanMove = if (Pumped) pumpCanMove else inOrderCanMove
  action idle = all { done, pc' = pc, inLeft' = inLeft, inPipe' = inPipe, inClosed' = inClosed, outPipe' = outPipe,
    errPipe' = errPipe, outGot' = outGot, errGot' = errGot, phase' = phase, reaped' = reaped }

  action step = any { childStep, if (Pumped) pump else inOrder, idle }

  // Rules

  // Something can always move until the exit is reaped: no deadlock.
  val neverStuck = done or childCanStep or parentCanMove
  // Once reaped, the parent has every byte the child wrote, and the child
  // read all of :in it asked for.
  val collectsAll = done implies (outGot == outTotal and errGot == errTotal and outPipe == 0 and errPipe == 0)
  val pipesBounded = inPipe <= Cap and outPipe <= Cap and errPipe <= Cap
}

// A child that writes its stderr past the pipe before stdout (sh -c
// 'seq 50000 >&2; seq 200000'), reading its input first: the case
// effects-proc-big-output exercises.
module errFirst {
  import pumps(Cap = 1, Prog = ["R", "R", "E", "E", "E", "O", "O"], Pumped = true).*

  // Every move makes progress, so any 40 of them end with the exit reaped.
  run finishesTest = init.then(40.reps(_ => step)).expect(done and collectsAll)
}

// cat: each byte read is written back, so it stops reading while its
// stdout is full (effects-proc-big-both).
module catLike {
  import pumps(Cap = 1, Prog = ["R", "O", "R", "O", "R", "O", "R", "O", "E"], Pumped = true).*

  run finishesTest = init.then(40.reps(_ => step)).expect(done and collectsAll)
}

// The copies in order, on errFirst's program: stuck with a full stderr
// while the parent waits on stdout.
module inOrderErrFirst {
  import pumps(Cap = 1, Prog = ["R", "R", "E", "E", "E", "O", "O"], Pumped = false).*

  run deadlocksTest =
    init.then(feed).then(childStep).then(feed).then(childStep).then(closeIn).then(advance)
      .then(childStep).expect(not(childCanStep) and not(inOrderCanMove) and not(done))
}

module inOrderCat {
  import pumps(Cap = 1, Prog = ["R", "O", "R", "O", "R", "O", "R", "O", "E"], Pumped = false).*

  // Feeding all of :in first: the last byte waits on a full stdin while
  // cat waits on a full stdout.
  run deadlocksTest =
    init.then(feed).then(childStep).then(childStep).then(feed).then(childStep).then(feed)
      .expect(not(childCanStep) and not(inOrderCanMove) and not(done))
}
