// -*- mode: quint; -*-
// The fibers of lib_fiber.zig: green threads on snabb's one OS thread.
// Fiber 0 is the script's main fiber; it spawns the others (futures are
// daemons, Threads are not), sleeps, then sets a flag and unparks whoever
// waits on it, as a promise's deliver does. Each other fiber may sleep,
// then waits for the flag: it checks it and parks on it when unset, as a
// deref of an undelivered promise does. A fiber runs until it parks or
// ends; then the scheduler runs a ready one, or, with none ready, the poll
// loop wakes a sleeper. At the script's end main parks until every
// non-daemon fiber has ended, and only then exits.
//
// A fiber also yields at the end of a time slice, but only in the
// script's own code (eval.tick), never between the runtime's check and its
// park, so the two stay one step and an unpark cannot fall between them.
// The contrast, Atomic = false, lets any fiber be switched out anywhere,
// as an OS thread can be: then a wakeup is lost and the exit waits forever.
module fibers {
  // Fibers besides main: 1 to N.
  const N: int
  const Daemon: int -> bool
  const Sleepy: int -> bool
  const Atomic: bool

  pure val All = 0.to(N)
  pure val Workers = 1.to(N)

  // "new" (not spawned), "ready", "running", "parked" or "done".
  var status: int -> str
  // What a parked fiber waits on: "flag", "nd" (the non-daemon count) or "sleep".
  var waitOn: int -> str
  var pc: int -> int
  var flag: bool
  var nondaemon: int
  // The running fiber, -1 between a block and the next pick.
  var cur: int
  var exited: bool

  val readyOnes = All.filter(i => status.get(i) == "ready")
  val sleepers = All.filter(i => status.get(i) == "parked" and waitOn.get(i) == "sleep")
  val stuck = cur == -1 and not(exited) and readyOnes == Set() and sleepers == Set()

  action init = all {
    status' = All.mapBy(i => if (i == 0) "running" else "new"),
    waitOn' = All.mapBy(_ => "none"),
    pc' = All.mapBy(_ => 0),
    flag' = false, nondaemon' = 0, cur' = 0, exited' = false,
  }

  // The running fiber parks on w; the scheduler picks next.
  action park(i: int, w: str, p: int): bool = all {
    status' = status.set(i, "parked"), waitOn' = waitOn.set(i, w), pc' = pc.set(i, p),
    cur' = -1, flag' = flag, nondaemon' = nondaemon, exited' = exited,
  }

  // Ready every fiber parked on w.
  def wake(st: int -> str, w: str): int -> str =
    All.mapBy(j => if (st.get(j) == "parked" and waitOn.get(j) == w) "ready" else st.get(j))

  action mainStep = all {
    cur == 0, pc.get(0) <= 3,
    if (pc.get(0) == 0) all {
      // Spawn: futures and Threads start ready.
      status' = All.mapBy(i => if (i == 0) "running" else "ready"),
      nondaemon' = Workers.filter(i => not(Daemon.get(i))).size(),
      pc' = pc.set(0, 1), waitOn' = waitOn, flag' = flag, cur' = cur, exited' = exited,
    } else if (pc.get(0) == 1) park(0, "sleep", 2)
    else if (pc.get(0) == 2) all {
      // deliver: set, then unpark the waiters.
      flag' = true, status' = wake(status, "flag"), pc' = pc.set(0, 3),
      waitOn' = waitOn, nondaemon' = nondaemon, cur' = cur, exited' = exited,
    } else {
      // The script's end: wait for the non-daemon fibers, then exit.
      if (nondaemon == 0) all {
        exited' = true, pc' = pc.set(0, 4), status' = status.set(0, "done"), cur' = -1,
        waitOn' = waitOn, flag' = flag, nondaemon' = nondaemon,
      } else park(0, "nd", 3)
    }
  }

  action workerStep(i: int): bool = all {
    cur == i, not(exited), pc.get(i) <= 3,
    if (pc.get(i) == 0) {
      if (Sleepy.get(i)) park(i, "sleep", 1)
      else all { pc' = pc.set(i, 1), status' = status, waitOn' = waitOn, flag' = flag, nondaemon' = nondaemon, cur' = cur, exited' = exited }
    } else if (pc.get(i) == 1) {
      if (flag) all { pc' = pc.set(i, 3), status' = status, waitOn' = waitOn, flag' = flag, nondaemon' = nondaemon, cur' = cur, exited' = exited }
      else if (Atomic) park(i, "flag", 1)
      else all { pc' = pc.set(i, 2), status' = status, waitOn' = waitOn, flag' = flag, nondaemon' = nondaemon, cur' = cur, exited' = exited }
    } else if (pc.get(i) == 2) park(i, "flag", 1)
    else {
      // The fiber ends; the last non-daemon one wakes the exit.
      val nd = if (Daemon.get(i)) nondaemon else nondaemon - 1
      val st = status.set(i, "done")
      all {
        status' = if (nd == 0) wake(st, "nd") else st,
        nondaemon' = nd, pc' = pc.set(i, 4), cur' = -1,
        waitOn' = waitOn, flag' = flag, exited' = exited,
      }
    }
  }

  action scheduleOf(i: int): bool = all {
    cur == -1, not(exited), status.get(i) == "ready",
    status' = status.set(i, "running"), cur' = i,
    waitOn' = waitOn, pc' = pc, flag' = flag, nondaemon' = nondaemon, exited' = exited,
  }
  action schedule = { nondet i = oneOf(All) scheduleOf(i) }

  // A sleeper's deadline passes: the scheduler wakes it at the next switch,
  // and the poll loop waits for it when no fiber is ready.
  action pollOf(i: int): bool = all {
    cur == -1, not(exited), status.get(i) == "parked", waitOn.get(i) == "sleep",
    status' = status.set(i, "ready"),
    waitOn' = waitOn, pc' = pc, flag' = flag, nondaemon' = nondaemon, cur' = cur, exited' = exited,
  }
  action poll = { nondet i = oneOf(All) pollOf(i) }
  action anyWorker = { nondet i = oneOf(Workers) workerStep(i) }

  // Where a slice may end: main before the script's end, a worker before
  // its wait or at its end. Anywhere at all in the contrast.
  def sliceable(i: int): bool =
    if (i == 0) pc.get(0) <= 2 else pc.get(i) == 0 or pc.get(i) == 3

  // A slice's end, or an OS thread's preemption in the contrast.
  action preempt = all {
    cur >= 0, not(exited), not(Atomic) or sliceable(cur),
    status' = status.set(cur, "ready"), cur' = -1,
    waitOn' = waitOn, pc' = pc, flag' = flag, nondaemon' = nondaemon, exited' = exited,
  }

  action idle = all {
    exited or stuck,
    status' = status, waitOn' = waitOn, pc' = pc, flag' = flag, nondaemon' = nondaemon, cur' = cur, exited' = exited,
  }

  action step = any { mainStep, anyWorker, schedule, poll, preempt, idle }

  // Rules

  // Some fiber can always run, or a sleeper wake, until the exit.
  val neverStuck = not(stuck)
  // At most one fiber runs, and cur names it.
  val oneRunning = All.forall(i => (status.get(i) == "running") == (cur == i))
  // The exit waits for every non-daemon fiber, and for no daemon one.
  val exitWaitsForThreads = exited implies Workers.forall(i => Daemon.get(i) or status.get(i) == "done")
  val countsNonDaemon = (pc.get(0) >= 1) implies
    nondaemon == Workers.filter(i => not(Daemon.get(i)) and status.get(i) != "done").size()
  // A fiber parked on the flag only while it is unset or a wake is pending.
  val noLostWakeup = All.forall(i => (status.get(i) == "parked" and waitOn.get(i) == "flag") implies not(flag))
}

// Two futures and a Thread, one future and the Thread sleeping first.
module threads {
  import fibers(N = 3, Daemon = Map(1 -> true, 2 -> true, 3 -> false),
                Sleepy = Map(1 -> true, 2 -> false, 3 -> true), Atomic = true).*

  // The flag delivered to the parked future, the Thread ending last wakes
  // the exit, and the script exits with the first future still asleep: the
  // exit does not wait for futures, as bb's does not.
  run daemonLeftTest =
    init.then(mainStep).then(mainStep)
      .then(scheduleOf(1)).then(workerStep(1))
      .then(scheduleOf(2)).then(workerStep(2)).then(workerStep(2))
      .then(scheduleOf(3)).then(workerStep(3))
      .then(pollOf(0)).then(scheduleOf(0)).then(mainStep).then(mainStep)
      .then(scheduleOf(2)).then(workerStep(2)).then(workerStep(2))
      .then(pollOf(3)).then(scheduleOf(3)).then(workerStep(3)).then(workerStep(3))
      .then(scheduleOf(0)).then(mainStep)
      .expect(exited and status.get(1) == "parked" and exitWaitsForThreads)
}

// The contrast: preemptible threads, a Thread waiting on the flag.
module preemptive {
  import fibers(N = 1, Daemon = Map(1 -> false), Sleepy = Map(1 -> false), Atomic = false).*

  // The Thread checks the flag and is switched out before it parks; main
  // delivers to no one and waits for it at the end; the Thread parks for
  // good, and the exit waits forever.
  run lostWakeupTest =
    init.then(mainStep).then(mainStep)
      .then(scheduleOf(1)).then(workerStep(1)).then(workerStep(1)).then(preempt)
      .then(pollOf(0)).then(scheduleOf(0)).then(mainStep).then(mainStep)
      .then(scheduleOf(1)).then(workerStep(1))
      .expect(stuck and not(noLostWakeup))
}
