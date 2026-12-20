// -*- mode: quint; -*-
// Layer (a): the lazy sequence realisation protocol, for (map f src) read by
// one consumer with first, rest, next and some. A LazySeq runs its thunk once
// and caches the result. A thunk that throws is not cached: it runs again on
// the next access. For map's step, compiled Clojure in bb, that rerun finds
// its source cleared (locals clearing), so the seq ends where the throw was,
// and for a chunked seq the whole chunk is gone (corpus core-lazy-throw-chunk);
// a lazy-seq body runs again and can throw again (Retry; bb 1.13.230,
// core-lazy-throw-ends). A chunked source (range, vector)
// realises C cells at a time (ChunkedCons, 32 in Clojure); an unchunked one
// (lazy-seq, iterate) one cell per access. rest does not realise the next
// cell; next does, since it calls seq on it. Another Clojure runtime read one cell
// too many in some, which hung a program reading a socket: someStopsAtMatch
// is that rule.
module lazy {
  const N: int           // cells in the source
  const C: int           // chunk size; 1 is unchunked
  const Throws: Set[int] // cells whose f throws
  const Match: int       // the cell some's predicate accepts
  const Calls: int       // calls of f per run: retries of a throwing cell are bounded
  const Retry: bool      // a throwing cell runs again (a lazy-seq body), else the seq ends there

  var realized: Set[int] // cells whose value is cached
  var calls: List[int]   // every call of f, in order
  var pos: int           // the consumer's current seq; N is the end (nil)
  var someDone: bool
  var threw: bool        // the last access threw
  var endAt: int         // where the seq ends: N, or the chunk a thunk threw in

  pure def chunkOf(i: int): Set[int] =
    val s = (i / C) * C
    s.to(if (s + C - 1 < N - 1) s + C - 1 else N - 1)
  pure def count(l: List[int], x: int): int = l.foldl(0, (n, y) => if (y == x) n + 1 else n)
  pure def sorted(l: List[int]): bool = l.indices().forall(i => i == 0 or l[i - 1] <= l[i])

  // Realise cell i: nothing at the end or when cached; else run f over
  // i's chunk in order. A throwing cell stops the chunk; unless Retry, the
  // seq then ends where the chunk began.
  pure def force(r: Set[int], cs: List[int], e: int, i: int): { r: Set[int], cs: List[int], threw: bool, e: int } =
    if (i >= N or i >= e or r.contains(i)) { r: r, cs: cs, threw: false, e: e }
    else
      val todo = chunkOf(i).filter(j => not(r.contains(j)))
      val lo = todo.fold(N, (m, j) => if (j < m) j else m)
      val hi = todo.fold(-1, (m, j) => if (j > m) j else m)
      val bad = todo.filter(j => Throws.contains(j)).fold(N, (m, j) => if (j < m) j else m)
      val upto = if (bad < N) bad else hi
      { r: if (bad < N) r else r.union(todo), cs: cs.concat(range(lo, upto + 1)), threw: bad < N,
        e: if (bad < N and not(Retry)) (bad / C) * C else e }

  action init = all { realized' = Set(), calls' = [], pos' = 0, someDone' = false, threw' = false, endAt' = N }

  action access(i: int, newPos: int): bool = all {
    val f = force(realized, calls, endAt, i)
    all { realized' = f.r, calls' = f.cs, threw' = f.threw, endAt' = f.e, pos' = if (f.threw) pos else newPos, someDone' = someDone },
  }
  // (first s): realise the current cell.
  action first = all { pos < N, access(pos, pos) }
  // (rest s): realise the current cell to know it is a cons; the rest stays a thunk.
  action rest = all { pos < N, access(pos, pos + 1) }
  // nxt is (next s) = (seq (rest s)): realise the current cell and the next one.
  action nxt = all {
    pos < N,
    val a = force(realized, calls, endAt, pos)
    val b = if (a.threw) a else force(a.r, a.cs, a.e, pos + 1)
    all { realized' = b.r, calls' = b.cs, threw' = b.threw, endAt' = b.e, pos' = if (b.threw) pos else pos + 1, someDone' = someDone },
  }
  // One step of (some #(= % Match) s): (when (seq s) (or (pred (first s)) (recur (next s)))).
  action someStep = all {
    not(someDone), pos < N,
    if (pos == Match) {
      val f = force(realized, calls, endAt, pos)
      all { realized' = f.r, calls' = f.cs, threw' = f.threw, endAt' = f.e, pos' = pos, someDone' = not(f.threw) }
    }
    else nxt,
  }

  // The program has ended: some returned, or the seq ran out.
  action ended = all { someDone or pos >= N or calls.length() >= Calls, realized' = realized, calls' = calls, pos' = pos, someDone' = someDone, threw' = threw, endAt' = endAt }

  action step = if (someDone or calls.length() >= Calls) ended else any { first, rest, nxt, someStep, ended }
  val vars = (realized, calls, pos, someDone, threw, endAt)

  // Rules

  // f runs at most once per cell: realisation is cached. Only a throwing
  // lazy-seq body runs again.
  val memoOnce = 0.to(N - 1).forall(i => count(calls, i) <= 1 or (Retry and Throws.contains(i)))
  // A lazy-seq body that threw leaves the seq's end where it was.
  val retryKeepsEnd = Retry implies endAt == N
  // Nothing past the end of the seq is cached.
  val nothingPastEnd = realized.forall(i => i < endAt)
  // f runs in source order.
  val inOrder = sorted(calls)
  // A chunked source realises whole chunks.
  val wholeChunks = realized.forall(i => chunkOf(i).subseteq(realized))
  // An unchunked source realises nothing past the consumer's cell.
  val onDemand = C == 1 implies realized.forall(i => i <= pos)
  // some realises up to its match and no further, when unchunked.
  val someStopsAtMatch = (someDone and C == 1) implies realized == 0.to(Match)
}

// An unchunked source, like (map f (iterate inc 0)), with one throwing cell.
module unchunked {
  import lazy(N = 5, C = 1, Throws = Set(3), Match = 1, Calls = 8, Retry = false).*

  // (rest s) realises one cell, (next s) two: core-lazy-rest-vs-next in the corpus.
  run restVsNextTest = init.then(rest).expect(realized == Set(0))
  run nextTest = init.then(nxt).expect(realized == Set(0, 1))
  // some stops at its match: core-lazy-some-stops.
  run someTest = init.then(someStep).then(someStep).expect(someDone and realized == Set(0, 1))
  // A throwing cell ends map's seq; reading on runs f no more.
  run throwEndsTest =
    init.then(nxt).then(nxt).then(nxt).then(nxt).then(first)
        .expect(count(calls, 3) == 1 and endAt == 3 and realized == Set(0, 1, 2))
}

// Hand-written lazy-seq bodies, ((fn g [i] (lazy-seq ... (cons i (g (inc i))))) 0),
// one of which throws.
module body {
  import lazy(N = 5, C = 1, Throws = Set(3), Match = 1, Calls = 8, Retry = true).*

  // The throwing body runs again on each access and throws again; the
  // cells before it stay cached: core-lazy-throw-ends.
  run throwRetriesTest =
    init.then(nxt).then(nxt).then(nxt).then(nxt)
        .expect(calls == [0, 1, 2, 3, 3] and threw and endAt == 5 and realized == Set(0, 1, 2))
}

// A chunked source, like (map f (range 6)), chunks of three.
module chunked {
  import lazy(N = 6, C = 3, Throws = Set(4), Match = 1, Calls = 8, Retry = false).*

  // (first s) on a chunked map runs f on the whole chunk: core-lazy-chunked-map.
  run firstChunkTest = init.then(first).expect(calls == [0, 1, 2])
  // some on a chunked seq realises the whole chunk around its match.
  run someChunkTest = init.then(someStep).then(someStep).expect(someDone and realized == Set(0, 1, 2))
  // A throw in the second chunk ends the seq at that chunk's start: core-lazy-throw-chunk.
  run throwChunkTest = init.then(nxt).then(nxt).then(nxt).then(first)
                           .expect(calls == [0, 1, 2, 3, 4] and endAt == 3 and realized == Set(0, 1, 2))
}
