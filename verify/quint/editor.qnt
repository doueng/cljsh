// -*- mode: quint; -*-
// cljsh's line editor (src/cljsh/edit.clj): a buffer, a cursor, a kill ring
// with yank and yank-pop, Up and Down prefix search in history and between
// the lines of a multi-line buffer. Each action is one key from
// src/cljsh/keymap.edn; typeChar is a key JLine inserts itself, after which
// cljsh.edit/sync forgets any yank or search under way.
//
// The buffer is a list of one-character strings, NL standing for a newline:
// Quint has no substring. a and b are word characters; a space and a slash
// separate words, and Ctrl+W (killWordBack) stops at either, as fish's
// backward-kill-path-component does.
//
// test/cljsh/editor_mbt_test.clj replays quint run --mbt traces of the
// editor module below on cljsh.edit and compares buffer, cursor and ring.
module editorModel {
  const MaxLen: int        // the longest buffer the model types
  const RingSize: int      // kill ring entries kept (cljsh keeps 10)
  const History: List[List[str]]
  const Chars: Set[str]   // what typeChar types, from a b space / NL

  type Kill = KillNone | KillBack | KillFwd
  type Yank = { on: bool, start: int, end: int, idx: int }
  type Search = { on: bool, prefix: List[str], idx: int, shown: List[str] }

  var buf: List[str]
  var cur: int
  var ring: List[List[str]]
  var yank: Yank
  var lastKill: Kill
  var lastYank: bool       // the last action was yank or yankPop
  var search: Search

  pure val noYank = { on: false, start: 0, end: 0, idx: 0 }
  pure val noSearch = { on: false, prefix: [], idx: 0, shown: [] }

  pure def isWord(c: str): bool = c == "a" or c == "b"
  pure def isPathSep(c: str): bool = c == " " or c == "/" or c == "NL"
  pure def isSpace(c: str): bool = c == " " or c == "NL"
  pure def notWord(c: str): bool = not(isWord(c))
  pure def notPathSep(c: str): bool = not(isPathSep(c))

  pure def ins(l: List[str], i: int, x: List[str]): List[str] = l.slice(0, i).concat(x).concat(l.slice(i, l.length()))
  pure def cut(l: List[str], a: int, b: int): List[str] = l.slice(0, a).concat(l.slice(b, l.length()))
  pure def startsWith(l: List[str], p: List[str]): bool = p.length() <= l.length() and l.slice(0, p.length()) == p

  // The least j <= i with every character in [j, i) satisfying p.
  pure def skipBack(l: List[str], i: int, p: (str) => bool): int =
    0.to(i).filter(j => j.to(i - 1).forall(k => k >= i or p(l[k]))).fold(i, (m, j) => if (j < m) j else m)
  // The greatest j >= i with every character in [i, j) satisfying p.
  pure def skipFwd(l: List[str], i: int, p: (str) => bool): int =
    i.to(l.length()).filter(j => i.to(j - 1).forall(k => k >= j or p(l[k]))).fold(i, (m, j) => if (j > m) j else m)

  pure def lineStart(l: List[str], i: int): int =
    0.to(i).filter(j => j == 0 or l[j - 1] == "NL").fold(0, (m, j) => if (j > m) j else m)
  pure def lineEnd(l: List[str], i: int): int =
    i.to(l.length()).filter(j => j == l.length() or l[j] == "NL").fold(l.length(), (m, j) => if (j < m) j else m)

  pure def wordBack(l: List[str], i: int): int = skipBack(l, skipBack(l, i, notWord), isWord)
  pure def wordFwd(l: List[str], i: int): int = skipFwd(l, skipFwd(l, i, notWord), isWord)
  pure def pathBack(l: List[str], i: int): int = skipBack(l, skipBack(l, i, isPathSep), notPathSep)

  // Add a kill to the ring; kills in a row join, by their direction.
  pure def pushKill(r: List[List[str]], text: List[str], dir: Kill, last: Kill): List[List[str]] =
    if (text.length() == 0) r
    else if (last != KillNone and r.length() > 0)
      r.replaceAt(0, if (dir == KillBack) text.concat(r[0]) else r[0].concat(text))
    else {
      val r2 = [text].concat(r)
      r2.slice(0, if (r2.length() > RingSize) RingSize else r2.length())
    }

  action unchanged = all { buf' = buf, cur' = cur, ring' = ring }

  // Every action but yank and Up/Down ends those; kills remember their direction.
  action after(k: Kill, y: bool, s: Search): bool = all {
    lastKill' = k, lastYank' = y, search' = s,
  }

  action init = all {
    buf' = [], cur' = 0, ring' = [], yank' = noYank, lastKill' = KillNone, lastYank' = false, search' = noSearch,
  }

  action typeChar(c: str): bool = all {
    buf.length() < MaxLen,
    buf' = ins(buf, cur, [c]), cur' = cur + 1, ring' = ring, yank' = noYank,
    after(KillNone, false, noSearch),
  }

  action move(dest: int): bool = all {
    buf' = buf, cur' = dest, ring' = ring, yank' = noYank, after(KillNone, false, noSearch),
  }

  action beginningOfLine = move(lineStart(buf, cur))
  action endOfLine = move(lineEnd(buf, cur))
  action backwardChar = move(if (cur > 0) cur - 1 else 0)
  action forwardChar = move(if (cur < buf.length()) cur + 1 else cur)
  action backwardWord = move(wordBack(buf, cur))
  action forwardWord = move(wordFwd(buf, cur))

  action killRange(a: int, b: int, dir: Kill): bool = all {
    buf' = if (a < b) cut(buf, a, b) else buf,
    cur' = if (a < b) a else cur,
    ring' = if (a < b) pushKill(ring, buf.slice(a, b), dir, lastKill) else ring,
    yank' = noYank,
    // A kill that kills nothing is no kill: the next one starts a new entry.
    after(if (a < b) dir else KillNone, false, noSearch),
  }

  action backwardKillWord = killRange(pathBack(buf, cur), cur, KillBack)
  action killWord = killRange(cur, wordFwd(buf, cur), KillFwd)
  action backwardKillLine = {
    val ls = lineStart(buf, cur)
    killRange(if (ls == cur and cur > 0) cur - 1 else ls, cur, KillBack)
  }
  action killLine = {
    val le = lineEnd(buf, cur)
    killRange(cur, if (le == cur and cur < buf.length()) cur + 1 else le, KillFwd)
  }

  action yankAction = all {
    ring.length() > 0,
    buf.length() + ring[0].length() <= MaxLen,
    buf' = ins(buf, cur, ring[0]), cur' = cur + ring[0].length(), ring' = ring,
    yank' = { on: true, start: cur, end: cur + ring[0].length(), idx: 0 },
    after(KillNone, true, noSearch),
  }

  action yankPop = all {
    lastYank, yank.on,
    val i = (yank.idx + 1) % ring.length()
    val nb = ins(cut(buf, yank.start, yank.end), yank.start, ring[i])
    all {
      nb.length() <= MaxLen,
      buf' = nb, cur' = yank.start + ring[i].length(), ring' = ring,
      yank' = { on: true, start: yank.start, end: yank.start + ring[i].length(), idx: i },
      after(KillNone, true, noSearch),
    }
  }

  action deleteChar = all {
    buf' = if (cur < buf.length()) cut(buf, cur, cur + 1) else buf, cur' = cur, ring' = ring, yank' = noYank,
    after(KillNone, false, noSearch),
  }
  action backwardDeleteChar = all {
    buf' = if (cur > 0) cut(buf, cur - 1, cur) else buf, cur' = if (cur > 0) cur - 1 else 0, ring' = ring, yank' = noYank,
    after(KillNone, false, noSearch),
  }
  action insertNewline = all {
    buf.length() < MaxLen,
    buf' = ins(buf, cur, ["NL"]), cur' = cur + 1, ring' = ring, yank' = noYank,
    after(KillNone, false, noSearch),
  }
  // Ctrl+C: the line is dropped (and JLine starts a new one).
  action cancel = all {
    buf' = [], cur' = 0, ring' = ring, yank' = noYank, after(KillNone, false, noSearch),
  }

  // Up and Down: inside a multi-line buffer, the same column a line up or
  // down; on its first or last line, the next history line that starts with
  // what was typed when the search began, skipping the one shown.
  pure def hits(prefix: List[str], skip: List[str]): Set[int] =
    0.to(History.length() - 1).filter(i => startsWith(History[i], prefix) and History[i] != skip)

  action historyStep(up: bool): bool = {
    val n = History.length()
    val s = if (search.on and buf == search.shown) search else { on: true, prefix: buf, idx: n, shown: buf }
    val older = hits(s.prefix, buf).filter(i => i < s.idx)
    val newer = hits(s.prefix, buf).filter(i => i > s.idx)
    if (up and older.size() > 0) {
      val i = older.fold(-1, (m, j) => if (j > m) j else m)
      all { buf' = History[i], cur' = History[i].length(), ring' = ring, yank' = noYank,
            after(KillNone, false, { ...s, idx: i, shown: History[i] }) }
    } else if (not(up) and newer.size() > 0) {
      val i = newer.fold(n, (m, j) => if (j < m) j else m)
      all { buf' = History[i], cur' = History[i].length(), ring' = ring, yank' = noYank,
            after(KillNone, false, { ...s, idx: i, shown: History[i] }) }
    } else if (not(up)) {
      all { buf' = s.prefix, cur' = s.prefix.length(), ring' = ring, yank' = noYank,
            after(KillNone, false, { ...s, idx: n, shown: s.prefix }) }
    } else {
      all { unchanged, yank' = noYank, after(KillNone, false, s) }
    }
  }

  action lineOrHistory(up: bool): bool = {
    val ls = lineStart(buf, cur)
    val col = cur - ls
    val le = lineEnd(buf, cur)
    if (not(search.on) and up and ls > 0) {
      val ps = lineStart(buf, ls - 1)
      move(ps + if (col < ls - 1 - ps) col else ls - 1 - ps)
    } else if (not(search.on) and not(up) and le < buf.length()) {
      val ne = lineEnd(buf, le + 1)
      move(le + 1 + if (col < ne - le - 1) col else ne - le - 1)
    } else historyStep(up)
  }

  // ! and $ as your fish's bind_bang and bind_dollar: where the token at
  // the cursor is a lone !, ! puts the previous line in its place (!!) and $
  // its last word (!$); anywhere else the key types itself.
  pure def notSpace(c: str): bool = not(isSpace(c))
  pure def lastWord(l: List[str]): List[str] = {
    val e = skipBack(l, l.length(), isSpace)
    l.slice(skipBack(l, e, notSpace), e)
  }

  action bangKey(key: str): bool = {
    val a = skipBack(buf, cur, notSpace)
    val b = skipFwd(buf, cur, notSpace)
    val lone = History.length() > 0 and buf.slice(a, b) == ["!"]
    val prev = if (key == "!") History[History.length() - 1] else lastWord(History[History.length() - 1])
    val nb = if (lone) ins(cut(buf, a, b), a, prev) else ins(buf, cur, [key])
    all {
      nb.length() <= MaxLen,
      buf' = nb, cur' = if (lone) a + prev.length() else cur + 1, ring' = ring, yank' = noYank,
      after(KillNone, false, noSearch),
    }
  }
  action bang = bangKey("!")
  action bangDollar = bangKey("$")

  action upAction = lineOrHistory(true)
  action downAction = lineOrHistory(false)

  action step = any {
    nondet c = oneOf(Chars)
    typeChar(c),
    beginningOfLine, endOfLine, backwardChar, forwardChar, backwardWord, forwardWord,
    backwardKillWord, killWord, backwardKillLine, killLine,
    yankAction, yankPop, deleteChar, backwardDeleteChar, insertNewline, cancel,
    upAction, downAction, bang, bangDollar,
  }

  // ---------------------------------------------------------------- invariants

  val cursorInBuffer = 0 <= cur and cur <= buf.length()
  val yankInBuffer = not(yank.on) or (0 <= yank.start and yank.start <= yank.end and yank.end <= buf.length())
  val yankShowsRing = not(yank.on) or (yank.idx < ring.length() and buf.slice(yank.start, yank.end) == ring[yank.idx])
  val ringBounded = ring.length() <= RingSize and ring.indices().forall(i => ring[i].length() > 0)
  val searchShowsHistory = not(search.on) or search.idx == History.length() or buf != search.shown
                           or History[search.idx] == search.shown
  val bufferBounded = buf.length() <= MaxLen
  val killsBounded = ring.indices().forall(i => ring[i].length() <= MaxLen)
  val searchBounded = search.prefix.length() <= MaxLen
  val typeOK = cursorInBuffer and yankInBuffer and ringBounded
}

// For TLC, every state, and a test: three characters (a word letter, a slash, which
// ends words for Alt+B and Ctrl+W alike, and a newline), a ring of one, two
// history lines that share a prefix. A ring of two or a fourth character
// passes millions of states; module editor's simulation covers those.
module editorAll {
  import editorModel(MaxLen = 3, RingSize = 1, Chars = Set("a", "/", "NL"),
                     History = [["a", "a"], ["a", "/"]]).*

  // A slash ends a word for Ctrl+W; the second Ctrl+W joins the first kill,
  // and Ctrl+Y brings the whole line back.
  run slashKillsTest =
    init.then(typeChar("a")).then(typeChar("/")).then(typeChar("a"))
      .then(backwardKillWord).expect(buf == ["a", "/"])
      .then(backwardKillWord).expect(buf == [] and ring == [["a", "/", "a"]])
      .then(yankAction).expect(buf == ["a", "/", "a"] and cur == 3)
}

// For tests, simulation and the replay: four characters, a ring of two, and
// two history lines that share a prefix.
module editor {
  import editorModel(MaxLen = 4, RingSize = 2, Chars = Set("a", "b", " ", "/", "NL"),
                     History = [["a", " ", "b"], ["a", "b"]]).*

  // Ctrl+W twice is one kill; Ctrl+Y brings both words back.
  run killsJoinTest =
    init.then(typeChar("a")).then(typeChar(" ")).then(typeChar("b"))
      .then(backwardKillWord).then(backwardKillWord)
      .expect(buf == [] and ring == [["a", " ", "b"]])
      .then(yankAction)
      .expect(buf == ["a", " ", "b"] and cur == 3)

  // ! then ! is the previous line; ! then $ its last word; elsewhere they type.
  run bangTest =
    init.then(bang).expect(buf == ["!"])
      .then(bang).expect(buf == ["a", "b"] and cur == 2)
      .then(cancel).then(bang).then(bangDollar).expect(buf == ["a", "b"])
      .then(bangDollar).expect(buf == ["a", "b", "$"])

  // Alt+Y after Ctrl+Y swaps in the kill before.
  run yankPopTest =
    init.then(typeChar("a")).then(backwardKillWord).then(typeChar("b")).then(backwardKillWord)
      .then(yankAction).expect(buf == ["b"])
      .then(yankPop).expect(buf == ["a"] and cur == 1)

  // Up recalls the newest line starting with a; again, the older one; Down
  // comes back, then to what was typed.
  run historyPrefixTest =
    init.then(typeChar("a"))
      .then(upAction).expect(buf == ["a", "b"])
      .then(upAction).expect(buf == ["a", " ", "b"])
      .then(downAction).expect(buf == ["a", "b"])
      .then(downAction).expect(buf == ["a"])

  // In a multi-line buffer Up moves a line before it searches.
  run multilineUpTest =
    init.then(typeChar("a")).then(insertNewline).then(typeChar("b"))
      .then(upAction).expect(cur == 1 and buf == ["a", "NL", "b"])
}
