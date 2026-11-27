// -*- mode: quint; -*-
// Two stages of a pipeline and the boundary between them
// (src/cljsh/exec.clj run-pipeline, src/cljsh/value.clj). The producer is a
// program, or a Clojure value that a writer thread turns into lines of bytes;
// the pipe between them holds Cap lines and blocks a full writer
// (backpressure). The consumer is a program such as head -n, which exits
// when it has its lines, or a Clojure stage reading lazy lines such as
// (take n), after which cljsh closes the pipe and sends SIGTERM to
// programs still running. A program that writes to a pipe nobody reads gets
// SIGPIPE (exit code 141); the writer thread gets an IOException and stops.
// Neither is a failure of the line: its exit code is the consumer's.
module pipelineModel {
  const Cap: int
  const Total: int          // lines the producer has; Infinite for yes or (range)
  const Need: int           // lines the consumer wants before it stops
  const ProgramProducer: bool
  const ProgramConsumer: bool

  type PState = Writing | Ended(int)   // exit code: 0, 141 SIGPIPE, 143 SIGTERM, -1 writer thread stopped
  type CState = Reading | Finished

  pure val Infinite = -1
  pure val SigPipe = 141
  pure val SigTerm = 143
  pure val ThreadStopped = -1

  var written: int
  var buffered: int
  var consumed: int
  var producer: PState
  var consumer: CState
  var readOpen: bool        // someone holds the read end
  var writeOpen: bool       // the producer holds the write end
  var cleaned: bool         // cljsh's cleanup after a Clojure consumer ran
  var failure: bool         // cljsh reported the line as failed

  pure def more(w: int): bool = Total == Infinite or w < Total

  action init = all {
    written' = 0, buffered' = 0, consumed' = 0, producer' = Writing, consumer' = Reading,
    readOpen' = true, writeOpen' = true, cleaned' = false, failure' = false,
  }

  // A line goes into the pipe; a full pipe blocks the writer.
  action write = all {
    producer == Writing, more(written), readOpen, buffered < Cap,
    written' = written + 1, buffered' = buffered + 1,
    consumed' = consumed, producer' = producer, consumer' = consumer, readOpen' = readOpen, writeOpen' = writeOpen,
    cleaned' = cleaned, failure' = failure,
  }

  // Writing with the read end closed: SIGPIPE for a program, an IOException
  // that ends the writer thread for a value.
  action writeClosed = all {
    producer == Writing, more(written), not(readOpen),
    producer' = Ended(if (ProgramProducer) SigPipe else ThreadStopped), writeOpen' = false,
    written' = written, buffered' = buffered, consumed' = consumed, consumer' = consumer, readOpen' = readOpen,
    cleaned' = cleaned, failure' = failure,
  }

  // The producer has written all it has: it closes its end and exits 0.
  action producerEnds = all {
    producer == Writing, not(more(written)),
    producer' = Ended(0), writeOpen' = false,
    written' = written, buffered' = buffered, consumed' = consumed, consumer' = consumer, readOpen' = readOpen,
    cleaned' = cleaned, failure' = failure,
  }

  // The consumer reads a line; with what it needs, it stops and its read end closes.
  action read = all {
    consumer == Reading, buffered > 0,
    val c = consumed + 1
    all {
      buffered' = buffered - 1, consumed' = c,
      consumer' = if (c >= Need) Finished else Reading,
      readOpen' = if (c >= Need and ProgramConsumer) false else readOpen,
      written' = written, producer' = producer, writeOpen' = writeOpen, cleaned' = cleaned, failure' = failure,
    }
  }

  // End of file: the pipe is empty and its write end closed.
  action eof = all {
    consumer == Reading, buffered == 0, not(writeOpen),
    consumer' = Finished, readOpen' = if (ProgramConsumer) false else readOpen,
    written' = written, buffered' = buffered, consumed' = consumed, producer' = producer, writeOpen' = writeOpen,
    cleaned' = cleaned, failure' = failure,
  }

  // After a Clojure consumer: close the stream, SIGTERM programs still
  // running, then fail the line only for a producer that failed on its own.
  action cleanup = all {
    not(ProgramConsumer), consumer == Finished, not(cleaned),
    readOpen' = false, cleaned' = true,
    producer' = if (producer == Writing and ProgramProducer) Ended(SigTerm) else producer,
    writeOpen' = if (producer == Writing and ProgramProducer) false else writeOpen,
    failure' = match producer { | Ended(c) => not(Set(0, SigPipe, SigTerm, ThreadStopped).contains(c)) | Writing => false },
    written' = written, buffered' = buffered, consumed' = consumed, consumer' = consumer,
  }

  action step = any { write, writeClosed, producerEnds, read, eof, cleanup }

  // ---------------------------------------------------------------- rules

  val bufferBounded = 0 <= buffered and buffered <= Cap
  val conserved = written == buffered + consumed
  val readsWhatWasWritten = consumed <= written and (consumer == Reading implies consumed < Need)
  // A finished consumer never leaves a writer blocked on an open pipe.
  val noBlockedWriter = (consumer == Finished and (ProgramConsumer or cleaned)) implies not(readOpen)
  // SIGPIPE and cljsh's own SIGTERM are never the line's failure.
  val earlyEndIsNoFailure = not(failure)
  val typeOK = bufferBounded and readsWhatWasWritten

  // Every pipeline ends: the producer exits and the consumer finishes.
  val finished = producer != Writing and consumer == Finished and (ProgramConsumer or cleaned)
  temporal ends = (weakFair(step, vars)) implies eventually(finished)
  val vars = (written, buffered, consumed, producer, consumer, readOpen, writeOpen, cleaned, failure)
}

// yes | head -n 2: an endless program into a program that stops.
module programs {
  import pipelineModel(Cap = 2, Total = -1, Need = 2, ProgramProducer = true, ProgramConsumer = true).*
  run sigpipeTest = init.then(write).then(write).then(read).then(read).then(writeClosed)
    .expect(producer == Ended(SigPipe) and not(failure))
}

// (range) | head -n 2: an endless value through the writer thread.
module valueIntoProgram {
  import pipelineModel(Cap = 2, Total = -1, Need = 2, ProgramProducer = false, ProgramConsumer = true).*
  run writerStopsTest = init.then(write).then(write).then(read).then(read).then(writeClosed)
    .expect(producer == Ended(ThreadStopped))
}

// yes | (take 2): an endless program into Clojure, stopped by cleanup.
module programIntoClojure {
  import pipelineModel(Cap = 2, Total = -1, Need = 2, ProgramProducer = true, ProgramConsumer = false).*
  run cleanupStopsTest = init.then(write).then(write).then(read).then(read).then(cleanup)
    .expect(producer == Ended(SigTerm) and not(readOpen) and not(failure))
}

// seq 3 | (take 5): a short program into Clojure that wants more.
module shortIntoClojure {
  import pipelineModel(Cap = 2, Total = 3, Need = 5, ProgramProducer = true, ProgramConsumer = false).*
  run eofTest = init.then(write).then(write).then(read).then(write).then(producerEnds).then(read).then(read).then(eof).then(cleanup)
    .expect(consumed == 3 and finished and not(failure))
}

// Which kind of stage a command word becomes (exec.clj resolve-command),
// which decides the joint above. A Clojure function that is not
// clojure.core's (cljsh's top, sum, uniq, column, or yours) wins over a
// program of the same name only when values flow in; ^name always forces
// the program. A keyword (ls | :name) gets a field or a column, nushell's get.
module resolution {
  type Name = { keyword: bool, forced: bool, builtin: bool, command: bool, program: bool, cljFn: bool, coreFn: bool }
  type Kind = Get | Shell | Command | Program | ClojureFn | Unknown

  pure def resolve(n: Name, valuesIn: bool): Kind =
    if (n.keyword) Get
    else if (n.forced) Program
    else if (n.builtin) Shell
    else if (n.command) Command
    else if (valuesIn and n.cljFn and not(n.coreFn)) ClojureFn
    else if (n.program) Program
    else if (n.cljFn) ClojureFn
    else Unknown

  pure val top = { keyword: false, forced: false, builtin: false, command: false, program: true, cljFn: true, coreFn: false }
  pure val cat = { keyword: false, forced: false, builtin: false, command: false, program: true, cljFn: true, coreFn: true }
  pure val reverse = { keyword: false, forced: false, builtin: false, command: false, program: false, cljFn: true, coreFn: true }

  // ps | top 5 :mem runs cljsh's top; top alone runs the program.
  run topTest = all {
    assert(resolve(top, true) == ClojureFn),
    assert(resolve(top, false) == Program),
    assert(resolve(top.with("forced", true), true) == Program),
  }
  // [{:a 1}] | cat sends JSON lines to cat; ls | reverse is clojure.core's.
  run coreTest = all {
    assert(resolve(cat, true) == Program),
    assert(resolve(reverse, true) == ClojureFn),
    assert(resolve(reverse, false) == ClojureFn),
  }
  // ls | :name is a column, whatever else :name could be.
  run keywordTest = assert(resolve({ ...top, keyword: true }, true) == Get)

  // Bytes in never pick a function over a program.
  run bytesKeepProgramsTest = all {
    assert(tuples(Set(true, false), Set(true, false)).forall(((f, c)) =>
      resolve({ keyword: false, forced: false, builtin: false, command: false, program: true, cljFn: f, coreFn: c }, false) == Program)),
  }
}
