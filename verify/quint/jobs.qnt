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
// Jobs are 1..NJobs, each started once; the terminal owner is 0 for the
// shell's own group or a job. A job that ends on its own here is killed
// with SIGTERM (exit code 143), as the replay does it.
module jobsModel {
  const NJobs: int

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

  pure val Jobs = 1.to(NJobs)
  pure val Interrupted = 130
  pure val Ended = 143
  pure val Suspended = 148

  action init = all {
    job' = Jobs.mapBy(_j => Unused), code' = Jobs.mapBy(_j => 0), inTable' = Jobs.mapBy(_j => false),
    late' = Jobs.mapBy(_j => false), reports' = Jobs.mapBy(_j => 0),
    phase' = Prompt, drawn' = true, tty' = 0, lastExit' = 0, shellAlive' = true,
  }

  pure def isFg(p: Phase, j: int): bool = match p { | Fg(k) => k == j | Prompt => false }
  val fgJob = match phase { | Fg(k) => k | Prompt => 0 }
  val atPrompt = phase == Prompt and drawn

  // A job's process ends: its code, and whether a drawn prompt missed it.
  action ends(j: int, c: int): bool = all {
    job' = job.set(j, Done), code' = code.set(j, c), late' = late.set(j, inTable.get(j) and drawn),
  }

  // ---------------------------------------------------------------- the person

  action launchFg(j: int): bool = all {
    atPrompt, job.get(j) == Unused,
    job' = job.set(j, Running), phase' = Fg(j), tty' = j, drawn' = false,
    code' = code, inTable' = inTable, late' = late, reports' = reports, lastExit' = lastExit, shellAlive' = shellAlive,
  }

  // cmd &: the job joins the table and the shell returns to its prompt.
  action launchBg(j: int): bool = all {
    atPrompt, job.get(j) == Unused,
    job' = job.set(j, Running), inTable' = inTable.set(j, true), drawn' = false,
    code' = code, late' = late, reports' = reports, phase' = phase, tty' = tty, lastExit' = 0, shellAlive' = shellAlive,
  }

  // Ctrl+C: SIGINT to the terminal's group, here a job's.
  action ctrlC = all {
    tty != 0, job.get(tty) == Running, ends(tty, Interrupted),
    inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive,
  }

  // Ctrl+Z: SIGTSTP to the terminal's group, here a job's.
  action ctrlZ = all {
    tty != 0, job.get(tty) == Running, job' = job.set(tty, Stopped),
    code' = code, late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive,
  }

  // Ctrl+C or Ctrl+Z while the shell owns the terminal: the signal reaches the
  // shell's own group. The shell handles SIGINT (the line is dropped) and
  // ignores SIGTSTP, so it lives on and no job changes.
  action promptKey(sig: int): bool = all {
    tty == 0, Set(2, 20).contains(sig), Jobs.exists(j => job.get(j) != Gone),
    job' = job, code' = code, late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn,
    tty' = tty, lastExit' = lastExit, shellAlive' = shellAlive,
  }

  action fgCmd(j: int): bool = all {
    atPrompt, inTable.get(j), job.get(j) != Gone,
    job' = if (job.get(j) == Stopped) job.set(j, Running) else job,
    phase' = Fg(j), tty' = j, drawn' = false,
    code' = code, inTable' = inTable, late' = late.set(j, false), reports' = reports, lastExit' = lastExit, shellAlive' = shellAlive,
  }

  action bgCmd(j: int): bool = all {
    atPrompt, inTable.get(j), job.get(j) == Stopped,
    job' = job.set(j, Running), drawn' = false,
    code' = code, inTable' = inTable, late' = late, reports' = reports, phase' = phase, tty' = tty, lastExit' = 0, shellAlive' = shellAlive,
  }

  // ---------------------------------------------------------------- the jobs

  // A job ends on its own (SIGTERM from elsewhere, in the replay).
  action jobEnds(j: int): bool = all {
    job.get(j) == Running, ends(j, Ended),
    inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive,
  }

  // A background job is stopped from elsewhere (SIGSTOP).
  action stopBg(j: int): bool = all {
    job.get(j) == Running, not(isFg(phase, j)),
    job' = job.set(j, Stopped),
    code' = code, late' = late, inTable' = inTable, reports' = reports, phase' = phase, drawn' = drawn, tty' = tty,
    lastExit' = lastExit, shellAlive' = shellAlive,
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
      code' = code, late' = late, drawn' = false, shellAlive' = shellAlive,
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
      code' = code, phase' = phase, tty' = tty, lastExit' = lastExit, shellAlive' = shellAlive,
    }
  }

  action step = any {
    nondet j = oneOf(Jobs)
    any { launchFg(j), launchBg(j), fgCmd(j), bgCmd(j), jobEnds(j), stopBg(j) },
    nondet sig = oneOf(Set(2, 20))
    promptKey(sig),
    ctrlC, ctrlZ, fgReturns, reap,
  }

  // ---------------------------------------------------------------- invariants

  // Exactly one group owns the terminal: the foreground job while one runs, else the shell.
  val oneOwner = (phase == Prompt implies tty == 0) and Jobs.forall(j => isFg(phase, j) implies tty == j)
  // A running foreground job always has the terminal, so its keys reach it.
  val fgOwnsTerminal = Jobs.forall(j => (isFg(phase, j) and job.get(j) == Running) implies tty == j)
  // Ctrl+C and Ctrl+Z never end or stop the shell.
  val shellSurvives = shellAlive
  // No zombie at a drawn prompt but one that ended after it was drawn.
  val noZombieAtPrompt = drawn implies Jobs.forall(j => (inTable.get(j) and job.get(j) == Done) implies late.get(j))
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
  import jobsModel(NJobs = 3).*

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
  run ctrlCAtPromptTest =
    init.then(launchBg(1)).then(reap).then(promptKey(2)).then(promptKey(20))
      .expect(shellAlive and job.get(1) == Running)
}

// For simulation and the replay on real processes: two jobs.
module jobs {
  import jobsModel(NJobs = 2).*
}
