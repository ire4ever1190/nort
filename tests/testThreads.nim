import nort
import std/[typedthreads, unittest]

let grammar = e('a')

proc parseRepeatedly() {.thread.} =
  {.cast(gcsafe).}:
    for _ in 0 ..< 100_000:
      if grammar.match("a") != some('a'):
        raise newException(ValueError, "unexpected parse result")

suite "Thread safety":
  test "Can match a global combinator concurrently":
    var threads: array[4, Thread[void]]
    for i in 0 ..< threads.len:
      createThread(threads[i], parseRepeatedly)
    joinThreads(threads)
