package hkmc2
package utils

import hkmc2.utils.*, shorthands.*


type TL = TraceLogger
def tl(using TL): TL = summon


abstract class TraceLogger(using val debugPrinter: DebugPrinter):
  def doTrace: Bool = true
  
  protected val noPostTrace: Any => Str = _ => ""
  
  protected var indent = 0
  /** Whether `trace` increases the indentation when tracing is disabled, so that the output of tracing
    * enabled in the middle of a trace is indented according to its depth. */
  protected def indentUntraced: Bool = true
  
  /** Logs `pre`, then runs `thunk` one indentation level deeper, then logs `post` of its result.
    * When tracing is disabled, this is inlined so that it neither allocates closures nor adds stack frames:
    * deeply nested traced computations must not overflow the stack sooner than untraced ones
    * (the JS build in particular runs on a small stack). */
  inline def trace[T](inline pre: => Str, inline post: T => Str = noPostTrace)(thunk: => T): T =
    if doTrace then traceImpl(pre, post)(thunk)
    else if indentUntraced then
      enter()
      try thunk finally exit()
    else thunk
  def traceImpl[T](pre: => Str, post: T => Str)(thunk: => T): T =
    log(pre)
    enter()
    val res = try thunk finally exit()
    if post isnt noPostTrace then log(post(res))
    res
  inline def traceNot[T](pre: => Str, post: T => Str = noPostTrace)(thunk: => T): T =
    thunk
  
  inline def enter() = indent += 1
  inline def exit() = indent -= 1
  
  protected[hkmc2] def emitDbg(str: Str): Unit = scala.Predef.println(str)
  
  inline def log(msg: => Any): Unit = log(msg, noIndent = false)

  def logs(msgs: => Any*): Unit =
    if doTrace then msgs.foreach(log(_))
  
  def log(msg: => Any, noIndent: Bool = false): Unit =
    if doTrace then emitDbg(if noIndent then msg.toString
      else "| " * indent + msg.toString.indentNewLines("| " * indent + ">  "))

  protected var scope: Opt[Str] = N

  def scoped[T](flag: Str)(thunk: => T): T =
    var oldScope = scope
    scope = S(flag)
    try thunk finally scope = oldScope


