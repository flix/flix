/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.tools.compilertop

import ca.uwaterloo.flix.api.PhaseTime
import ca.uwaterloo.flix.tools.compilertop.Aggregation.*
import ca.uwaterloo.flix.tools.compilertop.Formatting.lineCount
import ca.uwaterloo.flix.tools.compilertop.Model.*
import ca.uwaterloo.flix.tools.compilertop.Profiler.DefnStats
import ca.uwaterloo.flix.util.FileOps
import org.json4s.*
import org.json4s.JsonDSL.*
import org.json4s.native.JsonMethods

import java.nio.file.Path

/**
  * Writes the compiler profile as JSON files (see `--top --json`).
  *
  * The files hold what the TUI shows, under the names of its columns, but every row of every table,
  * with no filter applied. All times are in milliseconds and all sizes are in bytes.
  */
object JsonReport {

  /**
    * Writes the profile to `summary.json`, `phases.json`, `modules.json` and `defs.json` in `dir`.
    *
    * Overwrites the files if they exist.
    *
    * @param threads the number of threads the compiler ran with.
    */
  def write(dir: Path, profiler: Profiler, phaseTimers: Vector[PhaseTime], threads: Int): Unit = {
    // Read the clock and the heap first: building and writing the rows takes time and memory.
    val elapsedNanos = System.nanoTime() - profiler.startNanos
    val runtime = Runtime.getRuntime
    val heap = runtime.totalMemory() - runtime.freeMemory()
    val heapMax = runtime.maxMemory()

    val defs = profiler.snapshot().sortBy(s => (-s.totalNanos, s.sym.toString))
    val mods = aggregateByModule(defs, Sort.Time)
    val defsPerMod = defs.groupMapReduce(moduleName)(_ => 1)(_ + _)
    val pipeline = phaseTimers.map(_.phase).distinct
    val phases = aggregateByPhase(defs, phaseTimers, PhaseFilter.All, threads).sortBy(p => pipeline.indexOf(p.phase))
    val coverage = computeCoverage(defs, phaseTimers, PhaseFilter.All, threads)

    val summary =
      ("elapsed" -> millis(elapsedNanos)) ~
        ("threads" -> threads) ~
        ("heap" -> heap) ~
        ("heapMax" -> heapMax) ~
        ("observed" -> millis(coverage.accountedNanos)) ~
        ("blind" -> millis(coverage.unaccountedNanos)) ~
        ("phases" -> phases.length) ~
        ("mods" -> mods.length) ~
        ("defs" -> defs.length)

    FileOps.writeJSON(dir.resolve("summary.json"), summary)
    writeRows(dir.resolve("phases.json"), phases.map(phaseRow))
    writeRows(dir.resolve("modules.json"), mods.map(m => modRow(m, defsPerMod(m.module))))
    writeRows(dir.resolve("defs.json"), defs.map(defRow))
  }

  /**
    * Returns the row of the phase `p`.
    *
    * `par` is `null` for a phase without profiled defs, where the TUI shows a dash.
    */
  private def phaseRow(p: PhaseStats): JObject = {
    val par = if (p.threadSummedNanos <= 0L) JNull else JDouble(math.round(10.0 * p.threadSummedNanos / p.wallNanos.max(1L)) / 10.0)
    ("phase" -> p.phase) ~
      ("frontend" -> FrontendPhases.contains(p.phase)) ~
      ("time" -> millis(p.wallNanos)) ~
      ("blind" -> millis((p.wallNanos - p.attributedWallNanos).max(0L))) ~
      ("alloc" -> p.allocBytes) ~
      ("par" -> par)
  }

  /** Returns the row of the module `m`, which has `defs` defs. */
  private def modRow(m: ModuleStats, defs: Int): JObject =
    ("mod" -> m.module) ~
      ("defs" -> defs) ~
      ("lines" -> m.totalLines) ~
      ("phase" -> phaseOrNull(m.dominantPhase)) ~
      ("alloc" -> m.totalAllocBytes) ~
      ("time" -> millis(m.totalNanos)) ~
      ("cns" -> m.totalCns) ~
      ("tv" -> m.totalTvars) ~
      ("ev" -> m.totalEvars) ~
      ("mono" -> sumPhaseCounts(m.byPhaseCount, MonoCountPhases)) ~
      ("inl" -> m.totalInlined) ~
      ("cls" -> sumPhaseCounts(m.byPhaseCount, ClsCountPhases)) ~
      ("size" -> m.totalClassBytes)

  /**
    * Returns the row of the def `s`.
    *
    * The name alone does not identify a def, since instance defs share a name. The source and line do.
    * They are `null` for a def without a real source location.
    */
  private def defRow(s: DefnStats): JObject =
    ("def" -> s.sym.toString) ~
      ("source" -> (if (s.loc.isReal) JString(s.loc.source.name) else JNull)) ~
      ("line" -> (if (s.loc.isReal) JInt(s.loc.startLine) else JNull)) ~
      ("lines" -> lineCount(s.loc)) ~
      ("phase" -> phaseOrNull(s.dominantPhase)) ~
      ("alloc" -> s.allocBytes) ~
      ("time" -> millis(s.totalNanos)) ~
      ("cns" -> s.cns) ~
      ("tv" -> s.tvars) ~
      ("ev" -> s.evars) ~
      ("mono" -> sumPhaseCounts(s.byPhaseCount, MonoCountPhases)) ~
      ("inl" -> s.inlined) ~
      ("cls" -> sumPhaseCounts(s.byPhaseCount, ClsCountPhases)) ~
      ("size" -> s.classBytes)

  /** Returns the phase a row spent the most time in, or `null` for a row without profiled time. */
  private def phaseOrNull(phase: Option[String]): JValue = phase.map(JString(_)).getOrElse(JNull)

  /** Returns `nanos` in whole milliseconds, rounded down as the TUI does. */
  private def millis(nanos: Long): Long = nanos / 1_000_000L

  /**
    * Writes `rows` to the file `p` as a JSON array with one row per line.
    *
    * A table is then cut and searched by line: the first lines of `defs.json` are the slowest defs.
    */
  private def writeRows(p: Path, rows: Vector[JValue]): Unit = {
    val lines = rows.map(row => JsonMethods.compact(JsonMethods.render(row)))
    FileOps.writeString(p, lines.mkString("[\n", ",\n", "\n]\n"))
  }

}
