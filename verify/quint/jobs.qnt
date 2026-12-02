// -*- mode: quint; -*-
// Job control (src/cljsh/exec.clj, the loop in src/cljsh/repl.clj). Each
// pipeline runs in a process group of its own. A foreground job gets the
// terminal (tcsetpgrp) while it runs; the shell takes it back when the job
// ends or stops. Ctrl+C and Ctrl+Z are the terminal's: the kernel sends
// SIGINT or SIGTSTP to the group that owns it, so they reach the shell only
// at its prompt, where it handles SIGINT (the line is dropped) and ignores
// SIGTSTP. cljsh has no SIGCHLD handler: it reaps with waitpid, blocking for
// the foreground job and WNOHANG for the others before each prompt
// (reap-jobs!), and reports each finished job then, once.
//
// A Clojure job (Threads) runs on a thread, not in a process group: it never
// owns the terminal, Ctrl+Z does nothing to it, and in the foreground
// Ctrl+C interrupts it (130). It ends on its own with 0.
//
// Jobs are 1..NJobs, each started once; the terminal owner is 0 for the
// shell's own group or a job. A job that ends on its own here is killed
// with SIGTERM (exit code 143), as the replay does it.
module jobsModel {
  const NJobs: int
  const Hangups: bool          // whether the pane may close (off for long replays)
  const Threads: Set[int]      // jobs that are Clojure on a thread: (form) &, or a Clojure line

  type JState = Unused | Running | Stopped | Done | Gone
  type Phase = Prompt | Fg(int)

  var job: int -> JState
  var code: int -> int          // exit code of a Done job
  var inTable: int -> bool      // in the shell's job table (background or stopped)
  var late: int -> bool         // ended after the last prompt was drawn
  var reports: int -> int       // times the shell reported the job finished
  var phase: Phase
  var drawn: bool               // the prompt is drawn: jobs were reaped since the last command
  var tty: int                  // the terminal's foreground group: 0 the shell, j job j
  var lastExit: int
  var shellAlive: bool
  var hungUp: bool             // the terminal hung up (the pane closed) or SIGTERM

  pure val Jobs = 1.to(NJobs)
  pure val Interrupted = 130
  pure val Ended = 143
  pure val Suspended = 148
  pure val HungUp = 129

  action init = all {
    job' = Jobs.mapBy(_j => Unused), code' = Jobs.mapBy(_j => 0), inTable' = Jobs.mapBy(_j => false),
    late' = Jobs.mapBy(_j => false), reports' = Jobs.mapBy(_j => 0),
    phase' = Prompt, drawn' = true, tty' = 0, lastExit' = 0, shellAlive' = true, hungUp' = false,
  }

  pure def isFg(p: Phase, j: int): bool = match p { | Fg(k) => k == j | Prompt => false }
  // The group that owns the terminal while job j is in the foreground.
  pure def ownerOf(j: int): int = if (Threads.contains(j)) 0 else j
  pure def endCode(j: int): int = if (Threads.contains(j)) 0 else Ended
  val fgJob = match phase { | Fg(k) => k | Prompt => 0 }
  val atPrompt = phase == Prompt and drawn

  // A job's process ends: its code, and whether a drawn prompt missed it.
  action ends(j: int, c: int): bool = all {
    job' = job.set(j, Done), code' = code.set(j, c), late' = late.set(j, inTable.get(j) and drawn),
  }

  // ------------------------------------------------------------------ the user

  action launchFg(j: int): bool = all {
    atPrompt, job.get(j) == Unused,
    job' = job.set(j, Running), phase' = Fg(j), tty' = ownerOf(j), drawn' = false,
    code' = code, inTable' = inTable, late' = late, reports' = reports, lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // cmd &: the job joins the table and the shell returns to its prompt.
  action launchBg(j: int): bool = all {
    atPrompt, job.get(j) == Unused,
    job' = job.set(j, Running), inTable' = inTable.set(j, true), drawn' = false,
    code' = code, late' = late, reports' = reports, phase' = phase, tty' = tty, lastExit' = 0, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // Ctrl+C: SIGINT to the terminal's group, here a job's.
  action ctrlC = all {
    tty != 0, job.get(tty) == Running, ends(tty, Interrupted),
    inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // Ctrl+Z: SIGTSTP to the terminal's group, here a job's.
  action ctrlZ = all {
    tty != 0, job.get(tty) == Running, job' = job.set(tty, Stopped),
    code' = code, late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // Ctrl+C or Ctrl+Z while the shell owns the terminal: the signal reaches the
  // shell's own group. The shell handles SIGINT (the line is dropped) and
  // ignores SIGTSTP, so it lives on and no job changes.
  action promptKey(sig: int): bool = all {
    tty == 0, Set(2, 20).contains(sig), Jobs.exists(j => job.get(j) != Gone),
    sig == 20 or not(Threads.contains(fgJob) and job.get(fgJob) == Running),
    job' = job, code' = code, late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn,
    tty' = tty, lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // Ctrl+C with a Clojure job in the foreground: the shell, which owns the
  // terminal, interrupts the job's thread (cljsh.exec/interrupt!).
  action ctrlCThread = all {
    tty == 0, Threads.contains(fgJob), job.get(fgJob) == Running, ends(fgJob, Interrupted),
    inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  action fgCmd(j: int): bool = all {
    atPrompt, inTable.get(j), job.get(j) != Gone,
    job' = if (job.get(j) == Stopped) job.set(j, Running) else job,
    phase' = Fg(j), tty' = ownerOf(j), drawn' = false,
    code' = code, inTable' = inTable, late' = late.set(j, false), reports' = reports, lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  action bgCmd(j: int): bool = all {
    atPrompt, inTable.get(j), job.get(j) == Stopped,
    job' = job.set(j, Running), drawn' = false,
    code' = code, inTable' = inTable, late' = late, reports' = reports, phase' = phase, tty' = tty, lastExit' = 0, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // ---------------------------------------------------------------- the jobs

  // A job ends on its own (SIGTERM from elsewhere, in the replay).
  action jobEnds(j: int): bool = all {
    job.get(j) == Running, ends(j, endCode(j)),
    inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // A background job is stopped from elsewhere (SIGSTOP).
  action stopBg(j: int): bool = all {
    job.get(j) == Running, not(isFg(phase, j)), not(Threads.contains(j)),
    job' = job.set(j, Stopped),
    code' = code, late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  // ---------------------------------------------------------------- the shell

  // The foreground wait returns: the shell takes the terminal back. A stopped
  // job joins the table (148); a finished one is reaped and its code is $?.
  action fgReturns = all {
    phase != Prompt, job.get(fgJob) != Running,
    val j = fgJob
    all {
      tty' = 0, phase' = Prompt,
      if (job.get(j) == Stopped) all {
        inTable' = inTable.set(j, true), job' = job, reports' = reports, lastExit' = Suspended,
      } else all {
        inTable' = inTable.set(j, false), job' = job.set(j, Gone), reports' = reports.set(j, reports.get(j) + 1),
        lastExit' = code.get(j),
      },
      code' = code, late' = late, drawn' = false, shellAlive' = shellAlive, hungUp' = hungUp,
    }
  }

  // Before each prompt: waitpid WNOHANG on every job in the table; the finished
  // ones are reported and leave it.
  action reap = all {
    phase == Prompt, not(drawn),
    val done = Jobs.filter(j => inTable.get(j) and job.get(j) == Done)
    all {
      job' = job.keys().mapBy(j => if (done.contains(j)) Gone else job.get(j)),
      inTable' = inTable.keys().mapBy(j => inTable.get(j) and not(done.contains(j))),
      reports' = reports.keys().mapBy(j => if (done.contains(j)) reports.get(j) + 1 else reports.get(j)),
      late' = Jobs.mapBy(_j => false),
      drawn' = true,
      code' = code, phase' = phase, tty' = tty, lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
    }
  }

  // The pane closes (SIGHUP) or the shell gets SIGTERM: the kernel sends
  // SIGHUP to the terminal's foreground group, and the shell's exit hook
  // sends SIGHUP and SIGCONT to every job in its table, then the shell ends.
  action hangup = all {
    Hangups, shellAlive,
    job' = Jobs.mapBy(j => if (Set(Running, Stopped).contains(job.get(j)) and (inTable.get(j) or isFg(phase, j))) Done else job.get(j)),
    code' = Jobs.mapBy(j => if (Set(Running, Stopped).contains(job.get(j)) and (inTable.get(j) or isFg(phase, j))) HungUp else code.get(j)),
    shellAlive' = false, hungUp' = true,
    late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty, lastExit' = lastExit,
  }

  // After the shell ended nothing happens.
  action ended = all {
    not(shellAlive),
    job' = job, code' = code, late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn,
    tty' = tty, lastExit' = lastExit, shellAlive' = shellAlive, hungUp' = hungUp,
  }

  action step = any {
    ended,
    hangup,
    all { shellAlive, live },
  }

  action live = any {
    nondet j = oneOf(Jobs)
    any { launchFg(j), launchBg(j), fgCmd(j), bgCmd(j), jobEnds(j), stopBg(j) },
    nondet sig = oneOf(Set(2, 20))
    promptKey(sig),
    ctrlC, ctrlZ, ctrlCThread, fgReturns, reap,
  }

  // ---------------------------------------------------------------- invariants

  // Exactly one group owns the terminal: the foreground job while one runs, else the shell.
  val oneOwner = (phase == Prompt implies tty == 0) and Jobs.forall(j => isFg(phase, j) implies tty == ownerOf(j))
  // A running foreground job always has the terminal, so its keys reach it.
  val fgOwnsTerminal = Jobs.forall(j => (isFg(phase, j) and job.get(j) == Running and not(Threads.contains(j))) implies tty == j)
  // A Clojure job never owns the terminal and is never stopped.
  val threadsNeverStop = Threads.forall(t => job.get(t) != Stopped and tty != t)
  // Ctrl+C and Ctrl+Z never end or stop the shell; only a hangup does.
  val shellSurvives = shellAlive or hungUp
  // A hangup leaves no job of the shell's running or stopped.
  val hangupEndsJobs = hungUp implies Jobs.forall(j => not(Set(Running, Stopped).contains(job.get(j))))
  // No zombie at a drawn prompt but one that ended after it was drawn.
  val noZombieAtPrompt = (drawn and shellAlive) implies Jobs.forall(j => (inTable.get(j) and job.get(j) == Done) implies late.get(j))
  // Every finished job is reaped and reported exactly once; until then it is
  // in the table or the foreground.
  val reportedOnce = Jobs.forall(j => reports.get(j) <= 1)
  val reapedIffReported = Jobs.forall(j => (job.get(j) == Gone) iff (reports.get(j) == 1))
  val doneIsKnown = Jobs.forall(j => job.get(j) == Done implies (inTable.get(j) or isFg(phase, j)))
  val exitCodes = Set(0, Interrupted, Ended, Suspended).contains(lastExit)
  val typeOK = oneOwner and shellSurvives and exitCodes
}

// For TLC, every state of three jobs, and the tests.
module jobsAll {
  import jobsModel(NJobs = 3, Hangups = true, Threads = Set(3)).*

  // sleep 30, Ctrl+Z, fg, Ctrl+C: stopped (148), then interrupted (130), reported once.
  run stopFgInterruptTest =
    init.then(launchFg(1)).then(ctrlZ).then(fgReturns)
      .expect(lastExit == Suspended and inTable.get(1) and tty == 0)
      .then(reap).then(fgCmd(1)).expect(tty == 1)
      .then(ctrlC).then(fgReturns)
      .expect(lastExit == Interrupted and job.get(1) == Gone and reports.get(1) == 1)

  // A background job that ends is reported at the next prompt, once.
  run bgReportedOnceTest =
    init.then(launchBg(1)).then(reap).then(jobEnds(1))
      .expect(noZombieAtPrompt and job.get(1) == Done)
      .then(launchFg(2)).then(jobEnds(2)).then(fgReturns).then(reap)
      .expect(job.get(1) == Gone and reports.get(1) == 1 and reports.get(2) == 1)

  // Ctrl+C at the prompt reaches only the shell, which lives on.
  // The pane closes with a stopped job, a background job and one in the
  // foreground: all three are hung up and the shell ends.
  run hangupTest =
    init.then(launchBg(1)).then(reap).then(launchFg(2)).then(ctrlZ).then(fgReturns).then(reap)
      .then(launchFg(3)).then(hangup)
      .expect(not(shellAlive) and hangupEndsJobs and Jobs.forall(j => code.get(j) == HungUp))

  // (form) &, fg, Ctrl+Z does nothing, Ctrl+C interrupts: 130, the shell kept the terminal.
  run cljJobTest =
    init.then(launchBg(3)).then(reap).then(fgCmd(3)).expect(tty == 0)
      .then(promptKey(20)).expect(job.get(3) == Running)
      .then(ctrlCThread).then(fgReturns)
      .expect(lastExit == Interrupted and job.get(3) == Gone and reports.get(3) == 1)

  run ctrlCAtPromptTest =
    init.then(launchBg(1)).then(reap).then(promptKey(2)).then(promptKey(20))
      .expect(shellAlive and job.get(1) == Running)
}

// For simulation and the replay on real processes: two process jobs and a
// Clojure one.
module jobs {
  import jobsModel(NJobs = 3, Hangups = false, Threads = Set(3)).*
}

// The replay of a hangup after a random start.
module jobsHangup {
  import jobsModel(NJobs = 3, Hangups = true, Threads = Set(3)).*
}
