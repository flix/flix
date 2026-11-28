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
  * The files hold what the TUI shows, but every row of every table, with no filter applied.
  * All times are in nanoseconds and all sizes are in bytes.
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
    val wallNanos = System.nanoTime() - profiler.startNanos
    val runtime = Runtime.getRuntime
    val heapUsedBytes = runtime.totalMemory() - runtime.freeMemory()
    val heapMaxBytes = runtime.maxMemory()

    val defs = profiler.snapshot().sortBy(s => (-s.totalNanos, s.sym.toString))
    val modules = aggregateByModule(defs, Sort.Time)
    val defsPerModule = defs.groupMapReduce(moduleName)(_ => 1)(_ + _)
    val pipeline = phaseTimers.map(_.phase).distinct
    val phases = aggregateByPhase(defs, phaseTimers, PhaseFilter.All, threads).sortBy(p => pipeline.indexOf(p.phase))
    val coverage = computeCoverage(defs, phaseTimers, PhaseFilter.All, threads)

    val summary =
      ("wallNanos" -> wallNanos) ~
        ("threads" -> threads) ~
        ("heapUsedBytes" -> heapUsedBytes) ~
        ("heapMaxBytes" -> heapMaxBytes) ~
        ("observedNanos" -> coverage.accountedNanos) ~
        ("unobservedNanos" -> coverage.unaccountedNanos) ~
        ("phases" -> phases.length) ~
        ("modules" -> modules.length) ~
        ("defs" -> defs.length)

    FileOps.writeJSON(dir.resolve("summary.json"), summary)
    writeRows(dir.resolve("phases.json"), phases.map(phaseRow))
    writeRows(dir.resolve("modules.json"), modules.map(m => moduleRow(m, defsPerModule(m.module), pipeline)))
    writeRows(dir.resolve("defs.json"), defs.map(defRow(_, pipeline)))
  }

  /** Returns the row of the phase `p`. */
  private def phaseRow(p: PhaseStats): JObject =
    ("phase" -> p.phase) ~
      ("frontend" -> FrontendPhases.contains(p.phase)) ~
      ("attributable" -> !NonAttributablePhases.contains(p.phase)) ~
      ("wallNanos" -> p.wallNanos) ~
      ("threadNanos" -> p.threadSummedNanos) ~
      ("attributedWallNanos" -> p.attributedWallNanos) ~
      ("allocBytes" -> p.allocBytes)

  /** Returns the row of the module `m`, which has `defs` defs. */
  private def moduleRow(m: ModuleStats, defs: Int, pipeline: Vector[String]): JObject =
    ("module" -> m.module) ~
      ("defs" -> defs) ~
      ("lines" -> m.totalLines) ~
      ("nanos" -> m.totalNanos) ~
      ("allocBytes" -> m.totalAllocBytes) ~
      ("constraints" -> m.totalCns) ~
      ("typeVars" -> m.totalTvars) ~
      ("effectVars" -> m.totalEvars) ~
      ("monos" -> sumPhaseCounts(m.byPhaseCount, MonoCountPhases)) ~
      ("inlined" -> m.totalInlined) ~
      ("classes" -> sumPhaseCounts(m.byPhaseCount, ClsCountPhases)) ~
      ("classBytes" -> m.totalClassBytes) ~
      ("phases" -> phaseBreakdown(m.byPhase, m.byPhaseAlloc, m.byPhaseCount, pipeline))

  /**
    * Returns the row of the def `s`.
    *
    * The symbol alone does not identify a def, since instance defs share a name. The source and line do.
    * They are `null` for a def without a real source location.
    */
  private def defRow(s: DefnStats, pipeline: Vector[String]): JObject =
    ("sym" -> s.sym.toString) ~
      ("module" -> moduleName(s)) ~
      ("source" -> (if (s.loc.isReal) JString(s.loc.source.name) else JNull)) ~
      ("line" -> (if (s.loc.isReal) JInt(s.loc.startLine) else JNull)) ~
      ("lines" -> lineCount(s.loc)) ~
      ("nanos" -> s.totalNanos) ~
      ("allocBytes" -> s.allocBytes) ~
      ("constraints" -> s.cns) ~
      ("typeVars" -> s.tvars) ~
      ("effectVars" -> s.evars) ~
      ("monos" -> sumPhaseCounts(s.byPhaseCount, MonoCountPhases)) ~
      ("inlined" -> s.inlined) ~
      ("classes" -> sumPhaseCounts(s.byPhaseCount, ClsCountPhases)) ~
      ("classBytes" -> s.classBytes) ~
      ("phases" -> phaseBreakdown(s.byPhase, s.byPhaseAlloc, s.byPhaseCount, pipeline))

  /**
    * Returns an object with one field per phase, in pipeline order, that holds the time, allocation and
    * number of profiled calls of the phase.
    */
  private def phaseBreakdown(nanos: Map[String, Long], allocBytes: Map[String, Long], calls: Map[String, Long], pipeline: Vector[String]): JObject = {
    val (known, unknown) = (nanos.keySet ++ allocBytes.keySet ++ calls.keySet).toVector.sorted.partition(pipeline.contains)
    val fields = (known.sortBy(pipeline.indexOf) ++ unknown).map { phase =>
      phase -> (("nanos" -> nanos.getOrElse(phase, 0L)) ~
        ("allocBytes" -> allocBytes.getOrElse(phase, 0L)) ~
        ("calls" -> calls.getOrElse(phase, 0L)): JValue)
    }
    JObject(fields.toList)
  }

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
