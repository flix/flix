/*
 * Copyright 2015-2016 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase

import ca.uwaterloo.flix.api.{CompilerConstants, Flix}
import ca.uwaterloo.flix.language.ast.NamedAst.Declaration
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.{NamedAst, *}
import ca.uwaterloo.flix.language.dbg.AstPrinter.*
import ca.uwaterloo.flix.language.errors.NameError
import ca.uwaterloo.flix.util.collection.{ListMap, Nel}
import ca.uwaterloo.flix.util.{ChaosMonkey, InternalCompilerException, ParOps}

import java.nio.file.Path
import java.util.concurrent.ConcurrentLinkedQueue
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

/**
  * The Namer phase introduces unique symbols for each syntactic entity in the program.
  */
object Namer {

  /**
    * Introduces unique names for each syntactic entity in the given `program`.
    * */
  def run(program: DesugaredAst.Root)(implicit flix: Flix): (NamedAst.Root, List[NameError]) =
    flix.phase("Namer") {

      // Construct a new shared context.
      implicit val sctx: SharedContext = SharedContext.mk()

      // compute all the source locations
      val locations = program.units.values.foldLeft(Map.empty[Source, SourceLocation]) {
        case (macc, root) => macc + (root.loc.source -> root.loc)
      }

      val units = ParOps.parMapValues(program.units)(visitUnit)
      val SymbolTable(symbols0, instances0, uses0) = units.values.foldLeft(SymbolTable.empty)(tableUnit)

      // TODO NS-REFACTOR remove use of NName
      val symbols = symbols0.map {
        case (k, v) => Name.mkUnlocatedNName(k) -> v.m
      }
      val instances = instances0.map {
        case (k, v) => Name.mkUnlocatedNName(k) -> v
      }
      val uses = uses0.map {
        case (k, v) => Name.mkUnlocatedNName(k) -> v
      }

      val modules = buildModuleMap(units)

      // What each viewer, the root project and every package, reaches through its own mounts.
      def resolveMounts(table: Map[Mountpoint, PackageId]): Map[Mountpoint, Name.NName] =
        table.map { case (name, id) => name -> Name.packageRoot(id) }

      val rootMounts = resolveMounts(flix.rootMounts)
      val mounts = flix.packageMounts.map { case (id, table) => id -> resolveMounts(table) }

      val errors = sctx.errors.asScala.toList ++ checkOrphanModules(symbols)

      (NamedAst.Root(symbols, instances, uses, units, modules, mounts, rootMounts, program.mainEntryPoint, locations, program.tokens), errors)
    }

  /**
    * Returns every `Mod` declaration nested inside `decls`, including `decls` itself.
    */
  private def collectModNodes(decls: List[NamedAst.Declaration]): List[NamedAst.Declaration.Mod] =
    decls.flatMap {
      case m @ NamedAst.Declaration.Mod(_, _, _, _, _, _, inner, _) => m :: collectModNodes(inner)
      case _ => Nil
    }

  /**
    * Builds the canonical map from `Symbol.ModuleSym` to its `Mod` declaration.
    *
    * Each module symbol must have exactly one declaration site in the program. The first
    * site encountered (in deterministic order by source name then start line) wins and is
    * placed in the map. Any subsequent site for the same symbol is reported as a
    * [[NameError.DuplicateModule]] error against the winner.
    */
  private def buildModuleMap(units: Map[Source, NamedAst.CompilationUnit])(implicit sctx: SharedContext): Map[Symbol.ModuleSym, NamedAst.Declaration.Mod] = {
    val ordered = units.values.toList
      .flatMap(u => collectModNodes(u.decls))
      .sortBy(m => (m.loc.source.name, m.loc.startLine))

    ordered.foldLeft(Map.empty[Symbol.ModuleSym, NamedAst.Declaration.Mod]) {
      case (acc, modDecl) => acc.get(modDecl.sym) match {
        case None => acc + (modDecl.sym -> modDecl)
        case Some(prev) =>
          sctx.errors.add(NameError.DuplicateModule(modDecl.sym.toString, prev.nameLoc, modDecl.nameLoc))
          acc
      }
    }
  }

  /**
    * Check that every module has a parent.
    *
    * For example:
    *
    * If there is a module `A.B.C.D` then the module `A.B.C` must exist.
    * Moreover, the module `A.B.C` must contain a module declaration for `D`.
    */
  private def checkOrphanModules(symbols: Map[Name.NName, Map[String, List[Declaration]]]): List[NameError] = {
    // A collection of orphaned modules, their missing parent, and the source location of the orphan.
    val orphanedModules = mutable.Set.empty[(Symbol.ModuleSym, Symbol.ModuleSym, SourceLocation)]

    // For every namespace,
    for ((_, m) <- symbols) {
      // For every declaration in that namespace,
      for ((_, decls) <- m) {
        // For every declaration in that namespace, for a given name,
        for (decl <- decls) {
          decl match {
            // We check if it is a *public* module declaration.
            case Declaration.Mod(_, _, mod, sym, _, _, _, loc) if mod.isPublic =>
              // The root the module is named under, i.e. the root namespace or the root of its package, is implicitly declared.
              val root = Name.rootOf(loc.source.origin).parts
              sym.parent() match {
                case None => // No parent, nothing to check.
                case Some(parentSym) if parentSym.ns == root => // The parent is the root, nothing to check.
                case Some(parentSym) =>
                  // We have a parent. We have A.B.C and we must check that A.B is declared, i.e. that A declares B.
                  if (isUndeclared(parentSym, symbols)) {
                    orphanedModules += ((sym, parentSym, loc))
                  }
              }
            case _ => // nop
          }
        }
      }
    }

    orphanedModules.toList.map {
      case (sym, parentSym, loc) =>
        // Unfortunately the source location `loc` spans the entire module,
        // so we create a source location here to just point to the mod declaration.
        // That is, if the module is `mod Foo { ... }` we create a source location that is the `mod` keyword.
        // We cannot do better until we refactor modules to be non-overlapping.
        val sp1 = loc.start
        val sp2 = loc.start.copy(colOneIndexed = (loc.start.colOneIndexed + 3).toShort)
        val loc2 = SourceLocation(loc.isReal, loc.source, sp1, sp2)
        NameError.OrphanModule(sym, parentSym, loc2)
    }
  }

  /**
    * Given a module `A.B.C` returns `true` if `A.B` does *NOT* declare a module `C`.
    *
    * Given a top-level module `A` returns `true` if the root does *NOT* declare a module `A`.
    */
  private def isUndeclared(sym: Symbol.ModuleSym, symbols: Map[Name.NName, Map[String, List[Declaration]]]): Boolean = {
    // Compute the declarations in the parent module. For a top-level module that is the root.
    val ns = Name.mkUnlocatedNName(sym.ns.init)
    val decls = symbols.getOrElse(ns, Map.empty)
    val ds = decls.getOrElse(sym.ns.last, Nil)
    // Check that the declarations contain a module declaration for `sym`.
    val exists = ds.exists {
      case Declaration.Mod(_, _, _, otherSym, _, _, _, _) => sym == otherSym
      case _ => false
    }
    // If no declaration exists then `sym` is undeclared.
    !exists
  }

  /**
    * Performs naming on the given compilation unit `unit` under the given (partial) program `prog0`.
    */
  private def visitUnit(unit: DesugaredAst.CompilationUnit)(implicit sctx: SharedContext, flix: Flix): NamedAst.CompilationUnit = unit match {
    case DesugaredAst.CompilationUnit(usesAndImports0, decls, loc) =>
      val usesAndImports = usesAndImports0.map(visitUseOrImport)
      val ds = decls.map(visitDecl(_, Name.rootOf(loc.source.origin))(sctx, flix))
      NamedAst.CompilationUnit(usesAndImports, ds, loc)
  }

  /**
    * Performs naming on the given declaration.
    */
  private def visitDecl(decl0: DesugaredAst.Declaration, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration = decl0 match {
    case decl: DesugaredAst.Declaration.Mod => visitMod(decl, ns0)
    case decl: DesugaredAst.Declaration.Trait => visitTrait(decl, ns0)
    case decl: DesugaredAst.Declaration.Instance => visitInstance(decl, ns0)
    case decl: DesugaredAst.Declaration.Def => visitDef(decl, ns0, DefKind.NonMember)
    case decl: DesugaredAst.Declaration.Val => visitVal(decl, ns0)
    case decl: DesugaredAst.Declaration.Enum => visitEnum(decl, ns0)
    case decl: DesugaredAst.Declaration.Struct => visitStruct(decl, ns0)
    case decl: DesugaredAst.Declaration.RestrictableEnum => visitRestrictableEnum(decl, ns0)
    case decl: DesugaredAst.Declaration.TypeAlias => visitTypeAlias(decl, ns0)
    case decl: DesugaredAst.Declaration.Effect => visitEffect(decl, ns0)
  }

  /**
    * Performs naming on the given module.
    */
  private def visitMod(decl: DesugaredAst.Declaration.Mod, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Mod = decl match {
    case DesugaredAst.Declaration.Mod(doc, ann, mod, qname, usesAndImports0, decls, loc) =>

      val ns = Name.NName(ns0.idents ++ qname.namespace.idents ++ List(qname.ident), qname.loc)

      //
      // Check for [[NameError.IllegalNestedPublicModule]] -- i.e. that public modules are declared
      // at the top level -- and [[NameError.IllegalModuleFile]] -- i.e. that they reside at correct paths.
      //
      if (mod.isPublic && ns0 != Name.rootOf(loc.source.origin)) {
        // A nested public module is never at a correct path, so we report only this error.
        sctx.errors.add(NameError.IllegalNestedPublicModule(ns, qname.loc))
      } else if (mod.isPublic) {
        // If the module is A.B.C then we build the path A/B/C.flix.
        val expectedPath: Path = qname.namespace.idents.map(_.name).foldLeft(Path.of("")) {
          case (p, name) => p.resolve(name)
        }.resolve(qname.ident.name + ".flix")

        // The check applies to every real source: the user's own, the library's, and the entries of
        // packages, whose names are paths relative to the package root.
        val optPath = loc.source.origin match {
          case Origin.User => loc.source.sourceName.toPath
          case Origin.Library => loc.source.sourceName.toPath
          case Origin.Package(_) => loc.source.sourceName.toPath
          case Origin.Unknown => None
        }

        optPath match {
          case None => // Nop
          case Some(actualPath) =>
            if (!actualPath.endsWith(expectedPath)) {
              sctx.errors.add(NameError.IllegalModuleFile(qname, actualPath, qname.loc))
            }
        }
      }

      //
      // Check for [[NameError.IllegalMainModule]] -- i.e. that no top-level module takes
      // the name of the generated entry point class.
      //
      if (ns.parts == List(CompilerConstants.EntryPointClassName)) {
        sctx.errors.add(NameError.IllegalMainModule(qname.ident))
      }

      val usesAndImports = usesAndImports0.map(visitUseOrImport)
      val ds = decls.map(visitDecl(_, ns))

      //
      // Check for [[NameError.CompanionMustBePublic]] and [[NameError.IllegalPublicCompanion]] -- i.e. that
      // the companion of the module, if any, is public exactly when the module is.
      //
      checkCompanionVisibility(mod, qname, ds)

      val sym = new Symbol.ModuleSym(ns.parts, ModuleKind.Standalone)
      NamedAst.Declaration.Mod(doc, ann, mod, sym, qname.loc, usesAndImports, ds, loc)
  }

  /**
    * Checks that the companion of the module `qname`, if any, is public exactly when the module is.
    *
    * A companion is a declaration (enum, struct, effect, or trait) whose name matches its enclosing
    * module. It is lifted into the parent namespace (see [[liftCompanion]]), so the module and its
    * companion name the same entity and must have the same visibility.
    */
  private def checkCompanionVisibility(mod: Modifiers, qname: Name.QName, decls: List[NamedAst.Declaration])(implicit sctx: SharedContext): Unit = {
    val name = qname.ident.name
    val companionOpt: Option[(Modifiers, SourceLocation)] = decls.collectFirst {
      case d: NamedAst.Declaration.Enum if d.sym.name == name => (d.mod, d.sym.loc)
      case d: NamedAst.Declaration.Struct if d.sym.name == name => (d.mod, d.sym.loc)
      case d: NamedAst.Declaration.Effect if d.sym.name == name => (d.mod, d.sym.loc)
      case d: NamedAst.Declaration.Trait if d.sym.name == name => (d.mod, d.sym.loc)
    }
    companionOpt match {
      case Some((companionMod, loc)) if mod.isPublic && !companionMod.isPublic =>
        sctx.errors.add(NameError.CompanionMustBePublic(qname, loc))
      case Some((companionMod, loc)) if !mod.isPublic && companionMod.isPublic =>
        sctx.errors.add(NameError.IllegalPublicCompanion(qname, loc))
      case _ => // Nop
    }
  }

  /**
    * Adds symbols from the compilation unit to the table.
    */
  private def tableUnit(table0: SymbolTable, unit: NamedAst.CompilationUnit)(implicit sctx: SharedContext): SymbolTable = unit match {
    case NamedAst.CompilationUnit(_, decls, _) => decls.foldLeft(table0)(tableDecl)
  }

  private def tableDecl(table0: SymbolTable, decl: NamedAst.Declaration)(implicit sctx: SharedContext): SymbolTable = decl match {
    case NamedAst.Declaration.Mod(_, _, _, sym, _, usesAndImports, decls, _) =>
      // Add the namespace to the table (no validation needed)
      val table1 = addDeclToTable(table0, sym.ns.init, sym.ns.last, decl)
      val table2 = decls.foldLeft(table1)(tableDecl)
      val table3 = addUsesToTable(table2, sym.ns, usesAndImports)
      liftCompanion(table3, sym, decls)

    case NamedAst.Declaration.Trait(_, _, _, sym, _, _, assocs, sigs, _) =>
      val table1 = tryAddToTable(table0, sym.namespace, sym.name, decl)
      val assocsAndSigs = assocs ++ sigs
      assocsAndSigs.foldLeft(table1)(tableDecl)

    case inst@NamedAst.Declaration.Instance(_, _, _, clazz, _, _, _, _, _, _, ns, _) =>
      addInstanceToTable(table0, ns, clazz.ident.name, inst)

    case NamedAst.Declaration.Sig(sym, _, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, decl)

    case NamedAst.Declaration.Def(sym, _, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, decl)

    case NamedAst.Declaration.Val(sym, _, _, _, _, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, decl)

    case NamedAst.Declaration.Enum(_, _, _, sym, _, _, cases, _) =>
      val table1 = tryAddToTable(table0, sym.namespace, sym.name, decl)
      cases.foldLeft(table1)(tableDecl)

    case NamedAst.Declaration.Struct(_, _, _, sym, _, fields, _) =>
      val table1 = tryAddToTable(table0, sym.namespace, sym.name, decl)
      fields.foldLeft(table1)(tableDecl)

    case NamedAst.Declaration.StructField(_, _, sym, _, _) =>
      // Add a `€` to the beginning of the name to prevent collisions with other kinds of names
      tryAddToTable(table0, sym.namespace, "€" + sym.name, decl)

    case NamedAst.Declaration.RestrictableEnum(_, _, _, sym, _, _, _, cases, _) =>
      val table1 = tryAddToTable(table0, sym.namespace, sym.name, decl)
      cases.foldLeft(table1)(tableDecl)

    case NamedAst.Declaration.TypeAlias(_, _, _, sym, _, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, decl)

    case NamedAst.Declaration.AssocTypeSig(_, _, sym, _, _, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, decl)

    case NamedAst.Declaration.Effect(_, _, _, sym, _, cases, ops, _) =>
      val table1 = tryAddToTable(table0, sym.namespace, sym.name, decl)
      val table2 = ops.foldLeft(table1)(tableDecl)
      cases match {
        case None => table2
        case Some(NamedAst.EffectCases(valueIdent, cs, l)) =>
          // The value type and the cases of a family live in the namespace of the effect, like its operations.
          val value = NamedAst.Declaration.EffectValue(sym, valueIdent, l)
          val table3 = tryAddToTable(table2, sym.namespace :+ sym.name, valueIdent.name, value)
          cs.foldLeft(table3)(tableDecl)
      }

    case caze@NamedAst.Declaration.EffectCase(sym, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, caze)

    case NamedAst.Declaration.EffectValue(sym, ident, _) =>
      tryAddToTable(table0, sym.namespace :+ sym.name, ident.name, decl)

    case NamedAst.Declaration.Op(sym, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, decl)

    case caze@NamedAst.Declaration.Case(_, sym, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, caze)

    case caze@NamedAst.Declaration.RestrictableCase(sym, _, _) =>
      tryAddToTable(table0, sym.namespace, sym.name, caze)

    case NamedAst.Declaration.AssocTypeDef(_, _, _, _, _, loc) =>
      throw InternalCompilerException("unexpected tabling of associated type definition", loc)

  }

  /**
    * Tries to add the given declaration to the table.
    */
  private def tryAddToTable(table: SymbolTable, ns: List[String], name: String, decl: NamedAst.Declaration)(implicit sctx: SharedContext): SymbolTable = {
    lookupName(name, ns, table) match {
      case LookupResult.NotDefined => addDeclToTable(table, ns, name, decl)
      case LookupResult.AlreadyDefined(loc) =>
        mkDuplicateNamePair(name, getSymLocation(decl), loc)
        table
    }
  }

  /**
    * Returns true if the given name is reserved.
    */
  private def isReservedName(name: String): Boolean = name match {
    case "Void" => true
    case "AnyType" => true
    case "Unit" => true
    case "Bool" => true
    case "Char" => true
    case "Float32" => true
    case "Float64" => true
    case "BigDecimal" => true
    case "Int8" => true
    case "Int16" => true
    case "Int32" => true
    case "Int64" => true
    case "BigInt" => true
    case "String" => true
    case "Regex" => true
    case _ => false
  }

  /**
    * Adds the given declaration to the table.
    */
  private def addDeclToTable(table: SymbolTable, ns: List[String], name: String, decl: NamedAst.Declaration): SymbolTable = table match {
    case SymbolTable(symbols0, instances, uses) =>
      val oldMap = symbols0.getOrElse(ns, ListMap.empty)
      val newMap = oldMap + (name -> decl)
      val symbols = symbols0 + (ns -> newMap)
      SymbolTable(symbols, instances, uses)
  }

  /**
    * Lifts a companion from its enclosing module for backwards-compatible resolution.
    *
    * If module `A.B` contains a declaration (enum, struct, effect, or trait) named `B`,
    * the companion's symbol is created with parent namespace `A` (so its canonical identity is `A.B`).
    * The companion is tabled at the parent namespace by the normal `tableDecl` flow, and child
    * declarations (cases, fields) naturally land at the module namespace `A.B`.
    *
    * This method creates aliases so that old paths still resolve:
    *
    * 1. Downward alias: the companion is added to `[A, B]["B"]` so `A.B.B` resolves.
    * 2. Old child path aliases: cases/fields are aliased at `[A, B, B]["name"]` so
    *    `use A.B.B.{CaseName}` still resolves (backwards compat).
    * 3. Same-name case alias: if a case shares its name with the enum, it is also added
    *    at `[A]["B"]` so that `infallableLookupSym` on the EnumSym finds both the type
    *    and the constructor.
    */
  private def liftCompanion(table: SymbolTable, modSym: Symbol.ModuleSym, decls: List[NamedAst.Declaration])(implicit sctx: SharedContext): SymbolTable = {
    if (modSym.ns.isEmpty) return table // root module, nothing to lift

    val moduleName = modSym.ns.last
    val parentNs = modSym.ns.init

    // Find a companion: a declaration whose name matches the enclosing module name.
    val companionOpt: Option[(NamedAst.Declaration, SourceLocation)] = decls.collectFirst {
      case d: NamedAst.Declaration.Enum if d.sym.name == moduleName => (d, d.loc)
      case d: NamedAst.Declaration.Struct if d.sym.name == moduleName => (d, d.loc)
      case d: NamedAst.Declaration.Effect if d.sym.name == moduleName => (d, d.loc)
      case d: NamedAst.Declaration.Trait if d.sym.name == moduleName => (d, d.loc)
    }

    companionOpt match {
      case None => table
      case Some((companion, loc)) =>
        // Error if the companion is not the first declaration in its enclosing module.
        // Reference equality is safe here: collectFirst returns the same object that is in decls.
        if (!decls.headOption.exists(_ eq companion)) {
          sctx.errors.add(NameError.CompanionMustBeFirst(moduleName, loc))
        }
        // 1. Downward alias: add companion into the module namespace [A, B]["B"].
        //    Uses addDeclToTable (prepend) so the type comes before any same-named case,
        //    which is required because visitUseOrImport takes the first declaration.
        val table1 = addDeclToTable(table, modSym.ns, moduleName, companion)
        // 2 & 3. Alias child declarations for backwards compat and infallableLookupSym.
        aliasChildDeclarations(table1, modSym, parentNs, moduleName, companion)
    }
  }

  /**
    * Aliases child declarations (enum cases, struct fields) for backwards compatibility.
    *
    * With the companion at parent namespace `A`, child symbols naturally land at `A.B`.
    * Previously they lived at `A.B.B`, so we alias them there too. Additionally, if a case
    * shares its name with the enum, we alias it at `A` alongside the enum so that
    * `infallableLookupSym` on the EnumSym finds both type and constructor.
    */
  private def aliasChildDeclarations(table: SymbolTable, modSym: Symbol.ModuleSym, parentNs: List[String], moduleName: String, companion: NamedAst.Declaration): SymbolTable = {
    val oldChildNs = modSym.ns :+ moduleName // [A, B, B] — the old path where cases used to live
    companion match {
      case NamedAst.Declaration.Enum(_, _, _, _, _, _, cases, _) =>
        // Add cases to the old path for backwards compat (use A.B.B.{CaseName}).
        val t1 = cases.foldLeft(table) { (tbl, caseDecl) =>
          addDeclToTable(tbl, oldChildNs, caseDecl.sym.name, caseDecl)
        }
        // Also add same-named cases to the parent namespace for infallableLookupSym.
        cases.filter(_.sym.name == moduleName).foldLeft(t1) { (tbl, caseDecl) =>
          appendDeclToTable(tbl, parentNs, moduleName, caseDecl)
        }
      case NamedAst.Declaration.Struct(_, _, _, _, _, fields, _) =>
        fields.foldLeft(table) { (tbl, fieldDecl) =>
          addDeclToTable(tbl, oldChildNs, "€" + fieldDecl.sym.name, fieldDecl)
        }
      case _ => table
    }
  }

  /**
    * Adds the given declaration to the table by appending to the end of the list.
    */
  private def appendDeclToTable(table: SymbolTable, ns: List[String], name: String, decl: NamedAst.Declaration): SymbolTable = table match {
    case SymbolTable(symbols0, instances, uses) =>
      val oldMap = symbols0.getOrElse(ns, ListMap.empty)
      val oldList = oldMap.m.getOrElse(name, Nil)
      val newMap = ListMap(oldMap.m + (name -> (oldList :+ decl)))
      val symbols = symbols0 + (ns -> newMap)
      SymbolTable(symbols, instances, uses)
  }

  /**
    * Adds the given instance to the table.
    */
  private def addInstanceToTable(table: SymbolTable, ns: List[String], name: String, decl: NamedAst.Declaration.Instance): SymbolTable = table match {
    case SymbolTable(symbols, instances0, uses) =>
      val oldMap = instances0.getOrElse(ns, Map.empty)
      val newMap = oldMap.updatedWith(name) {
        case None => Some(List(decl))
        case Some(insts) => Some(decl :: insts)
      }
      val instances = instances0 + (ns -> newMap)
      SymbolTable(symbols, instances, uses)
  }

  /**
    * Adds the given uses to the table.
    */
  private def addUsesToTable(table: SymbolTable, ns: List[String], usesAndImports: List[NamedAst.UseOrImport]): SymbolTable = table match {
    case SymbolTable(symbols, instances, uses0) =>
      val oldList = uses0.getOrElse(ns, Nil)
      val newList = usesAndImports ::: oldList
      val uses = uses0 + (ns -> newList)
      SymbolTable(symbols, instances, uses)
  }

  /**
    * Creates a pair of errors reporting a duplicate type declaration at each location.
    */
  private def mkDuplicateNamePair(name: String, loc1: SourceLocation, loc2: SourceLocation)(implicit sctx: SharedContext): Unit = {
    // NB: We report an error at both source locations.
    // NB: Sometimes `name` can be empty so we carefully check this
    if (name.nonEmpty && name.charAt(0).isUpper) {
      // Case 1: uppercase name
      sctx.errors.add(NameError.DuplicateUpperName(name, loc1, loc2))
      sctx.errors.add(NameError.DuplicateUpperName(name, loc2, loc1))
    } else {
      // Case 2: lowercase name
      sctx.errors.add(NameError.DuplicateLowerName(name, loc1, loc2))
      sctx.errors.add(NameError.DuplicateLowerName(name, loc2, loc1))
    }
  }

  /**
    * The result of looking up a type or trait name in an ast root.
    */
  private sealed trait NameLookupResult

  private object LookupResult {

    case object NotDefined extends NameLookupResult

    case class AlreadyDefined(loc: SourceLocation) extends NameLookupResult

  }

  /**
    * Looks up the uppercase name in the given namespace and root.
    */
  private def lookupName(name: String, ns0: List[String], table: SymbolTable): NameLookupResult = {
    val symbols0 = table.symbols.getOrElse(ns0, ListMap.empty)
    // ignore namespaces
    symbols0(name).flatMap {
      case _: NamedAst.Declaration.Mod => None
      case decl => Some(decl)
    }.headOption match {
      // Case 1: The name is unused.
      case None => LookupResult.NotDefined
      // Case 2: An symbol with the name already exists.
      case Some(decl) => LookupResult.AlreadyDefined(getSymLocation(decl))
    }
  }

  /**
    * Performs naming on the given constraint `c0`.
    */
  private def visitConstraint(c0: DesugaredAst.Constraint)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Constraint = c0 match {
    case DesugaredAst.Constraint(h, bs, loc) =>

      // Introduce a symbol for every unique ident in the body, removing wildcards
      val idents = bs.flatMap {
        case DesugaredAst.Predicate.Body.Atom(_, _, _, _, terms, _) => terms.flatMap(freeVars)
        case DesugaredAst.Predicate.Body.Functional(idents1, _, _) => idents1
        case DesugaredAst.Predicate.Body.Guard(_, _) => Nil
      }.distinct.filterNot(_.isWild)

      val cparams = idents.map {
        case i =>
          val sym = Symbol.freshVarSym(i, BoundBy.Constraint)
          NamedAst.ConstraintParam(sym, loc)
      }

      // Perform naming on the head and body predicates.
      val head = visitHeadPredicate(h)
      val body = bs.map(visitBodyPredicate)
      NamedAst.Constraint(cparams, head, body, loc)
  }

  /**
    * Performs naming on the given enum `enum0`.
    */
  private def visitEnum(enum0: DesugaredAst.Declaration.Enum, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Enum = enum0 match {
    case DesugaredAst.Declaration.Enum(doc, ann, mod0, ident, tparams0, derives0, cases0, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      // If this enum is the companion (name matches enclosing module), create the symbol
      // in the parent namespace so its canonical location is e.g. Fs.Size, not Fs.Size.Size.
      val isCompanion = ns0.parts.nonEmpty && ns0.parts.last == ident.name
      val symNs = if (isCompanion) Name.NName(ns0.idents.init, ns0.loc) else ns0
      val sym = Symbol.mkEnumSym(symNs, ident)

      // Compute the type parameters.
      val tparams = tparams0.map(visitTypeParam)

      val mod = visitModifiers(mod0, ns0)
      val derives = visitDerivations(derives0)
      // Assign each case a 0-based ordinal reflecting its declaration order.
      // The ordinal is used for derived Eq, Order, ToString, etc.
      val casesWithOrdinals = cases0.zipWithIndex.map { case (c, i) => visitCase(c, sym, i) }
      val cases = ChaosMonkey.chaos(casesWithOrdinals)

      NamedAst.Declaration.Enum(doc, ann, mod, sym, tparams, derives, cases, loc)
  }

  /**
    * Performs the naming on the given struct `struct0`.
    */
  private def visitStruct(struct0: DesugaredAst.Declaration.Struct, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Struct = struct0 match {
    case DesugaredAst.Declaration.Struct(doc, ann, mod0, ident, tparams0, fields0, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      // If this struct is the companion, create the symbol in the parent namespace.
      val isCompanion = ns0.parts.nonEmpty && ns0.parts.last == ident.name
      val symNs = if (isCompanion) Name.NName(ns0.idents.init, ns0.loc) else ns0
      val sym = Symbol.mkStructSym(symNs, ident)

      // Compute the type parameters.
      val tparams = tparams0.map(visitTypeParam)

      val mod = visitModifiers(mod0, ns0)
      val fields = ChaosMonkey.chaos(fields0.map(visitField(sym, _)))

      NamedAst.Declaration.Struct(doc, ann, mod, sym, tparams, fields, loc)
  }

  /**
    * Performs naming on the given enum `enum0`.
    */
  private def visitRestrictableEnum(enum0: DesugaredAst.Declaration.RestrictableEnum, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.RestrictableEnum = enum0 match {
    case DesugaredAst.Declaration.RestrictableEnum(doc, ann, mod0, ident, index0, tparams0, derives0, cases, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      val caseIdents = cases.map(_.ident)
      val sym = Symbol.mkRestrictableEnumSym(ns0, ident, caseIdents)

      // Compute the type parameters.
      val index = visitTypeParam(index0)
      val tparams = tparams0.map(visitTypeParam)

      val mod = visitModifiers(mod0, ns0)
      val derives = visitDerivations(derives0)
      val cs = ChaosMonkey.chaos(cases.map(visitRestrictableCase(_, sym)))

      NamedAst.Declaration.RestrictableEnum(doc, ann, mod, sym, index, tparams, derives, cs, loc)
  }

  /**
    * Performs naming on the given enum derivations.
    */
  private def visitDerivations(derives0: DesugaredAst.Derivations): NamedAst.Derivations =
    NamedAst.Derivations(derives0.traits, derives0.loc)

  /**
    * Performs naming on the given enum case.
    */
  private def visitCase(case0: DesugaredAst.Case, enumSym: Symbol.EnumSym, ordinal: Int)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Case = case0 match {
    case DesugaredAst.Case(doc, ident, tpes, loc) =>
      val ts = tpes.map(visitType)
      val caseSym = Symbol.mkCaseSym(enumSym, ident, ordinal)
      NamedAst.Declaration.Case(doc, caseSym, ts, loc)
  }

  /**
    * Performs naming on the given field.
    */
  private def visitField(struct: Symbol.StructSym, field0: DesugaredAst.StructField)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.StructField = field0 match {
    case DesugaredAst.StructField(doc, mod, name, tpe, loc) =>
      val t = visitType(tpe)
      val sym = Symbol.mkStructFieldSym(struct, name)
      NamedAst.Declaration.StructField(doc, mod, sym, t, loc)
  }

  /**
    * Performs naming on the given enum case.
    */
  private def visitRestrictableCase(case0: DesugaredAst.RestrictableCase, enumSym: Symbol.RestrictableEnumSym)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.RestrictableCase = case0 match {
    case DesugaredAst.RestrictableCase(ident, tpes, loc) =>
      val ts = tpes.map(visitType)
      val caseSym = Symbol.mkRestrictableCaseSym(enumSym, ident)
      NamedAst.Declaration.RestrictableCase(caseSym, ts, loc)
  }

  /**
    * Performs naming on the given type alias `alias0`.
    */
  private def visitTypeAlias(alias0: DesugaredAst.Declaration.TypeAlias, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.TypeAlias = alias0 match {
    case DesugaredAst.Declaration.TypeAlias(doc, ann, mod0, ident, tparams0, tpe, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      val mod = visitModifiers(mod0, ns0)
      val tparams = tparams0.map(visitTypeParam)
      val t = visitType(tpe)
      val sym = Symbol.mkTypeAliasSym(ns0, ident)
      NamedAst.Declaration.TypeAlias(doc, ann, mod, sym, tparams, t, loc)
  }

  /**
    * Performs naming on the given associated type signature `s0`.
    */
  private def visitAssocTypeSig(s0: DesugaredAst.Declaration.AssocTypeSig, trt: Symbol.TraitSym)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.AssocTypeSig = s0 match {
    case DesugaredAst.Declaration.AssocTypeSig(doc, mod, ident, tparams0, kind0, tpe, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      val sym = Symbol.mkAssocTypeSym(trt, ident)
      val tparam = visitTypeParam(tparams0)
      val kind = visitKind(kind0)
      val t = tpe.map(visitType)
      NamedAst.Declaration.AssocTypeSig(doc, mod, sym, tparam, kind, t, loc)
  }

  /**
    * Performs naming on the given associated type definition `d0`.
    */
  private def visitAssocTypeDef(d0: DesugaredAst.Declaration.AssocTypeDef)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.AssocTypeDef = d0 match {
    case DesugaredAst.Declaration.AssocTypeDef(doc, mod, ident, arg, tpe, loc) =>
      val t1 = visitType(arg)
      val t2 = visitType(tpe)
      NamedAst.Declaration.AssocTypeDef(doc, mod, ident, t1, t2, loc)
  }

  /**
    * Performs naming on the given trait `trt`.
    */
  private def visitTrait(trt: DesugaredAst.Declaration.Trait, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Trait = trt match {
    case DesugaredAst.Declaration.Trait(doc, ann, mod0, ident, tparams0, superTraits, assocs, signatures, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      // If this trait is the companion, create the symbol in the parent namespace.
      val isCompanion = ns0.parts.nonEmpty && ns0.parts.last == ident.name
      val symNs = if (isCompanion) Name.NName(ns0.idents.init, ns0.loc) else ns0
      val sym = Symbol.mkTraitSym(symNs, ident)
      val mod = visitModifiers(mod0, ns0)
      if (mod.isSealed && sym.namespace.isEmpty) {
        // A top-level trait cannot be sealed: anyone may define an instance at the top level.
        sctx.errors.add(NameError.IllegalSealedTrait(ident.name, ident.loc))
      }
      val tparam = visitTypeParam(tparams0)

      val sts = superTraits.map(visitTraitConstraint)
      val ascs = assocs.map(visitAssocTypeSig(_, sym)) // TODO switch param order to match visitSig
      val sigs = signatures.map(visitSig(_, ns0, sym))

      NamedAst.Declaration.Trait(doc, ann, mod, sym, tparam, sts, ascs, sigs, loc)
  }

  /**
    * Performs naming on the given instance `instance`.
    */
  private def visitInstance(instance: DesugaredAst.Declaration.Instance, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Instance = instance match {
    case DesugaredAst.Declaration.Instance(doc, ann, mod, clazz, tpe, tconstrs, econstrs, assocs, defs, loc) =>
      val tparams = getImplicitTypeParamsFromTypes(List(tpe))
      val t = visitType(tpe)
      val tcsts = tconstrs.map(visitTraitConstraint)
      val ecsts = econstrs.map(visitEqualityConstraint)
      val ascs = assocs.map(visitAssocTypeDef)
      val ds = defs.map(visitDef(_, ns0, DefKind.Member))
      NamedAst.Declaration.Instance(doc, ann, mod, clazz, tparams, t, tcsts, ecsts, ascs, ds, ns0.parts, loc)
  }

  /**
    * Performs naming on the given trait constraint `tconstr`.
    */
  private def visitTraitConstraint(tconstr: DesugaredAst.TraitConstraint)(implicit sctx: SharedContext, flix: Flix): NamedAst.TraitConstraint = tconstr match {
    case DesugaredAst.TraitConstraint(trt, tparam, loc) =>
      val t = visitType(tparam)
      NamedAst.TraitConstraint(trt, t, loc)
  }

  /**
    * Performs naming on the given equality constraint `econstr`.
    */
  private def visitEqualityConstraint(econstr: DesugaredAst.EqualityConstraint)(implicit sctx: SharedContext, flix: Flix): NamedAst.EqualityConstraint = econstr match {
    case DesugaredAst.EqualityConstraint(qname, tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.EqualityConstraint(qname, t1, t2, loc)
  }

  /**
    * Performs naming on the given signature declaration `sig`.
    */
  private def visitSig(sig: DesugaredAst.Declaration.Sig, ns0: Name.NName, traitSym: Symbol.TraitSym)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Sig = sig match {
    case DesugaredAst.Declaration.Sig(doc, ann, mod0, ident, tparams0, fparams, exp, tpe, eff, tconstrs, econstrs, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      val tparams = getTypeParamsFromFormalParams(tparams0, fparams, tpe, eff, econstrs)

      // First visit all the top-level information
      val mod = visitModifiers(mod0, ns0)
      val fps = fparams.map(visitFormalParam(_)(RegionScope.Top, sctx, flix))
      val t = visitType(tpe)
      val ef = eff.map(visitType)
      val tcsts = ChaosMonkey.chaos(tconstrs.map(visitTraitConstraint))
      val ecsts = ChaosMonkey.chaos(econstrs.map(visitEqualityConstraint))

      // Then visit the parts depending on the parameters
      val e = exp.map(visitExp(_)(RegionScope.Top, sctx, flix))

      val sym = Symbol.mkSigSym(traitSym, ident)
      val spec = NamedAst.Spec(doc, ann, mod, tparams, fps, t, ef, tcsts, ecsts)
      NamedAst.Declaration.Sig(sym, spec, e, loc)
  }

  /**
    * Performs naming on the given definition declaration `decl0`.
    */
  private def visitDef(decl0: DesugaredAst.Declaration.Def, ns0: Name.NName, defKind: DefKind)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Def = decl0 match {
    case DesugaredAst.Declaration.Def(doc, ann, mod0, ident, tparams0, fparams, exp, tpe, eff, tconstrs, econstrs, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      val tparams = getTypeParamsFromFormalParams(tparams0, fparams, tpe, eff, econstrs)

      // First visit all the top-level information
      val mod = visitModifiers(mod0, ns0)
      val fps = fparams.map(visitFormalParam(_)(RegionScope.Top, sctx, flix))
      val t = visitType(tpe)
      val ef = eff.map(visitType)
      val tcsts = ChaosMonkey.chaos(tconstrs.map(visitTraitConstraint))
      val ecsts = ChaosMonkey.chaos(econstrs.map(visitEqualityConstraint))

      // Then visit the parts depending on the parameters
      val e = visitExp(exp)(RegionScope.Top, sctx, flix)

      // Give the def an id only if it is an instance def.
      // This distinguishes instance defs that could share a namespace.
      val id = defKind match {
        case DefKind.Member => Some(flix.genSym.freshId())
        case DefKind.NonMember => None
      }
      val sym = Symbol.mkDefnSym(ns0, ident, id)
      val spec = NamedAst.Spec(doc, ann, mod, tparams, fps, t, ef, tcsts, ecsts)
      NamedAst.Declaration.Def(sym, spec, e, loc)
  }

  /**
    * Performs naming on the given val declaration `decl0`.
    */
  private def visitVal(decl0: DesugaredAst.Declaration.Val, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Val = decl0 match {
    case DesugaredAst.Declaration.Val(doc, ann, mod0, ident, tpe, exp, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }

      // A val must be monomorphic: its declared type may not contain an unbound type variable.
      // (Unlike `visitDef`, we do not call `getImplicitTypeParamsFromTypes` here: a val has
      // no type parameters to bind such a variable.)
      for (tvar <- freeTypeVars(tpe)) {
        sctx.errors.add(NameError.IllegalPolymorphicVal(ident.name, tvar.name, tvar.loc))
      }

      val mod = visitModifiers(mod0, ns0)
      val t = visitType(tpe)
      val e = visitExp(exp)(RegionScope.Top, sctx, flix)

      val sym = Symbol.mkValSym(ns0, ident)
      NamedAst.Declaration.Val(sym, doc, ann, mod, t, e, loc)
  }

  /**
    * Performs naming on the given effect `eff0`.
    */
  private def visitEffect(eff0: DesugaredAst.Declaration.Effect, ns0: Name.NName)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Effect = eff0 match {
    case DesugaredAst.Declaration.Effect(doc, ann, mod0, ident, tparams0, cases0, ops0, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      // If this effect is the companion, create the symbol in the parent namespace.
      val isCompanion = ns0.parts.nonEmpty && ns0.parts.last == ident.name
      val symNs = if (isCompanion) Name.NName(ns0.idents.init, ns0.loc) else ns0
      // The symbol of an effect family knows its cases and the name of its value type.
      val sym = cases0 match {
        case None => Symbol.mkEffSym(symNs, ident)
        case Some(DesugaredAst.EffectCases(valueIdent, cs, _)) => Symbol.mkEffSym(symNs, ident, valueIdent, cs.map(_.ident))
      }
      val mod = visitModifiers(mod0, ns0)
      val tparams = visitExplicitTypeParams(tparams0)
      val cases = cases0.map {
        case DesugaredAst.EffectCases(valueIdent, cs, l) =>
          val cs1 = cs.map {
            case DesugaredAst.Case(_, caseIdent, tpes, caseLoc) =>
              NamedAst.Declaration.EffectCase(Symbol.mkEffCaseSym(sym, caseIdent), tpes.map(visitType), caseLoc)
          }
          NamedAst.EffectCases(valueIdent, cs1, l)
      }
      val ops = ops0.map(visitOp(_, ns0, sym))
      NamedAst.Declaration.Effect(doc, ann, mod, sym, tparams, cases, ops, loc)
  }

  /**
    * Performs naming on the given effect operation `op0`.
    */
  private def visitOp(op0: DesugaredAst.Declaration.Op, ns0: Name.NName, effSym: Symbol.EffSym)(implicit sctx: SharedContext, flix: Flix): NamedAst.Declaration.Op = op0 match {
    case DesugaredAst.Declaration.Op(doc, ann, mod0, ident, fparams, tpe, tconstrs, loc) =>
      if (isReservedName(ident.name)) {
        sctx.errors.add(NameError.IllegalReservedName(ident))
      }
      // First visit all the top-level information
      val mod = visitModifiers(mod0, ns0)
      val fps = fparams.map(visitFormalParam(_)(RegionScope.Top, sctx, flix))
      val t = visitType(tpe)
      val tcsts = tconstrs.map(visitTraitConstraint)

      val tparams = Nil // operations are monomorphic
      val eff = None // operations are pure
      val econstrs = Nil // TODO ASSOC-TYPES allow econstrs here

      val sym = Symbol.mkOpSym(effSym, ident)
      val spec = NamedAst.Spec(doc, ann, mod, tparams, fps, t, eff, tcsts, econstrs)
      NamedAst.Declaration.Op(sym, spec, loc)
  }

  /**
    * Performs naming on the given expression `exp0`.
    */
  private def visitExp(exp0: DesugaredAst.Expr)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Expr = exp0 match {
    case DesugaredAst.Expr.Ambiguous(name, loc) =>
      NamedAst.Expr.Ambiguous(name, loc)

    case DesugaredAst.Expr.OpenAs(name, exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.OpenAs(name, e, loc)

    case DesugaredAst.Expr.Open(name, loc) =>
      NamedAst.Expr.Open(name, loc)

    case DesugaredAst.Expr.Hole(name, loc) =>
      NamedAst.Expr.Hole(name, loc)

    case DesugaredAst.Expr.HoleWithExp(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.HoleWithExp(e, loc)

    case DesugaredAst.Expr.Use(uses0, exp, loc) =>
      val uses = uses0.map(visitUseOrImport)
      val e = visitExp(exp)
      uses.foldRight(e) {
        case (use, acc) => NamedAst.Expr.Use(use, acc, loc)
      }

    case DesugaredAst.Expr.Cst(cst, loc) =>
      NamedAst.Expr.Cst(cst, loc)

    case DesugaredAst.Expr.Apply(exp, exps, loc) =>
      val e = visitExp(exp)
      val es = exps.map(visitExp(_))
      NamedAst.Expr.Apply(e, es, loc)

    case DesugaredAst.Expr.Lambda(fparam, exp, loc) =>
      val fp = visitFormalParam(fparam)
      val e = visitExp(exp)
      NamedAst.Expr.Lambda(fp, e, loc)

    case DesugaredAst.Expr.Unary(sop, exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.Unary(sop, e, loc)

    case DesugaredAst.Expr.Binary(sop, exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.Binary(sop, e1, e2, loc)

    case DesugaredAst.Expr.IfThenElse(exp1, exp2, exp3, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      NamedAst.Expr.IfThenElse(e1, e2, e3, loc)

    case DesugaredAst.Expr.Stm(exps, exp, loc) =>
      val es = exps.map(visitExp)
      val e = visitExp(exp)
      NamedAst.Expr.Stm(es, e, loc)

    case DesugaredAst.Expr.Discard(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.Discard(e, loc)

    case DesugaredAst.Expr.Let(ident, exp1, exp2, loc) =>
      // make a fresh variable symbol for the local variable.
      val sym = Symbol.freshVarSym(ident, BoundBy.Let)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.Let(sym, e1, e2, loc)

    case DesugaredAst.Expr.LocalDef(ann, ident, fparams, exp1, exp2, loc) =>
      val sym = Symbol.freshVarSym(ident, BoundBy.LocalDef)
      val fps = fparams.map(visitFormalParam(_))
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.LocalDef(ann, sym, fps, e1, e2, loc)

    case DesugaredAst.Expr.Region(ident, exp, loc) =>
      // Introduce a rigid region variable for the region.
      val regSym = Symbol.freshRegionSym(ident)

      // Create a new scope for the region.
      val newScope = scope.enter(regSym)

      // Introduce a fresh variable symbol for the region.
      // The fresh variable is considered to be in the region.
      val sym = Symbol.freshVarSym(ident, BoundBy.Let)(newScope, flix)

      // Visit the body in the inner scope
      val e = visitExp(exp)(newScope, sctx, flix)
      NamedAst.Expr.Region(sym, regSym, e, loc)

    case DesugaredAst.Expr.Match(exp, rules, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitMatchRule(_))
      NamedAst.Expr.Match(e, rs, loc)

    case DesugaredAst.Expr.RestrictableChoose(star, exp, rules, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitRestrictableChooseRule)
      NamedAst.Expr.RestrictableChoose(star, e, rs, loc)

    case DesugaredAst.Expr.ExtMatch(exp, rules, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitExtMatchRule)
      NamedAst.Expr.ExtMatch(e, rs, loc)

    case e: DesugaredAst.Expr.DataExpr => visitDataExpr(e)

    case DesugaredAst.Expr.AmbiguousNew(tpe, region0, fields0, constructors, methods, loc) =>
      val t = visitType(tpe)
      val region = region0.map(visitExp)
      val fields = fields0.map(visitStructField)
      val cs = constructors.map(visitJvmConstructor)
      val ms = methods.map(visitJvmMethod)
      NamedAst.Expr.AmbiguousNew(t, region, fields, cs, ms, loc)

    case DesugaredAst.Expr.Ascribe(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      val t = tpe.map(visitType)
      val ef = eff.map(visitType)
      NamedAst.Expr.Ascribe(e, t, ef, loc)

    case DesugaredAst.Expr.InstanceOf(exp, className, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.InstanceOf(e, className, loc)

    case DesugaredAst.Expr.CheckedCast(c, exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.CheckedCast(c, e, loc)

    case DesugaredAst.Expr.UncheckedCast(exp, tpe, eff, loc) =>
      val e = visitExp(exp)
      val t = tpe.map(visitType)
      val ef = eff.map(visitType)
      NamedAst.Expr.UncheckedCast(e, t, ef, loc)

    case DesugaredAst.Expr.Unsafe(exp, eff0, asEff0, loc) =>
      val e = visitExp(exp)
      val eff = visitType(eff0)
      val asEff = asEff0.map(visitType)
      NamedAst.Expr.Unsafe(e, eff, asEff, loc)

    case DesugaredAst.Expr.TryCatch(exp, rules, loc) =>
      val e = visitExp(exp)
      val rs = rules.map(visitTryCatchRule)
      NamedAst.Expr.TryCatch(e, rs, loc)

    case DesugaredAst.Expr.Throw(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.Throw(e, loc)

    case DesugaredAst.Expr.Handler(qname, rules, loc) =>
      val rs = rules.map(visitRunWithRule)
      NamedAst.Expr.Handler(qname, rs, loc)

    case DesugaredAst.Expr.Intercept(exp, qname, rules, loc) =>
      val e = visitExp(exp)
      val rs = rules.map {
        case DesugaredAst.InterceptRule(pat0, resumption0, body, l) =>
          val pat = pat0 match {
            case DesugaredAst.InterceptPattern.Case(alias, caseName, pats, l1) =>
              NamedAst.InterceptPattern.Case(alias.map(Symbol.freshVarSym(_, BoundBy.Pattern)), caseName, pats.map(_.map(Symbol.freshVarSym(_, BoundBy.Pattern))), l1)
            case DesugaredAst.InterceptPattern.Wild(alias, l1) =>
              NamedAst.InterceptPattern.Wild(alias.map(Symbol.freshVarSym(_, BoundBy.Pattern)), l1)
          }
          val resumption = resumption0.map(Symbol.freshVarSym(_, BoundBy.Pattern))
          NamedAst.InterceptRule(pat, resumption, visitExp(body), l)
      }
      NamedAst.Expr.Intercept(e, qname, rs, loc)

    case DesugaredAst.Expr.RunWith(exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.RunWith(e1, e2, loc)

    case e: DesugaredAst.Expr.JvmExpr => visitJvmExpr(e)

    case e: DesugaredAst.Expr.ChannelExpr => visitChannelExpr(e)

    case e: DesugaredAst.Expr.FixpointExpr => visitFixpointExpr(e)

    case DesugaredAst.Expr.Error(m) =>
      NamedAst.Expr.Error(m)

  }

  /** Performs naming on the data expression `exp0`: tags, tuples, records, arrays, structs, vectors and lazy values. */
  private def visitDataExpr(exp0: DesugaredAst.Expr.DataExpr)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Expr = exp0 match {
    case DesugaredAst.Expr.ExtTag(label, exps, loc) =>
      val es = exps.map(visitExp(_))
      NamedAst.Expr.ExtTag(label, es, loc)

    case DesugaredAst.Expr.Tuple(exps, loc) =>
      val es = exps.map(visitExp(_))
      NamedAst.Expr.Tuple(es, loc)

    case DesugaredAst.Expr.RecordSelect(exp, label, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.RecordSelect(e, label, loc)

    case DesugaredAst.Expr.RecordExtend(label, exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.RecordExtend(label, e1, e2, loc)

    case DesugaredAst.Expr.RecordRestrict(label, exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.RecordRestrict(label, e, loc)

    case DesugaredAst.Expr.ArrayLit(exps, exp, loc) =>
      val es = exps.map(visitExp(_))
      val e = visitExp(exp)
      NamedAst.Expr.ArrayLit(es, e, loc)

    case DesugaredAst.Expr.ArrayNew(exp1, exp2, exp3, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      NamedAst.Expr.ArrayNew(e1, e2, e3, loc)

    case DesugaredAst.Expr.ArrayLoad(exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.ArrayLoad(e1, e2, loc)

    case DesugaredAst.Expr.ArrayLength(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.ArrayLength(e, loc)

    case DesugaredAst.Expr.ArrayStore(exp1, exp2, exp3, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      NamedAst.Expr.ArrayStore(e1, e2, e3, loc)

    case DesugaredAst.Expr.ArraySlice(exp1, exp2, exp3, exp4, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      val e3 = visitExp(exp3)
      val e4 = visitExp(exp4)
      NamedAst.Expr.ArraySlice(e1, e2, e3, e4, loc)

    case DesugaredAst.Expr.StructGet(exp, name, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.StructGet(e, name, loc)

    case DesugaredAst.Expr.StructPut(exp1, name, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.StructPut(e1, name, e2, loc)

    case DesugaredAst.Expr.VectorLit(exps, loc) =>
      val es = exps.map(visitExp(_))
      NamedAst.Expr.VectorLit(es, loc)

    case DesugaredAst.Expr.VectorLoad(exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.VectorLoad(e1, e2, loc)

    case DesugaredAst.Expr.VectorLength(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.VectorLength(e, loc)

    case DesugaredAst.Expr.Lazy(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.Lazy(e, loc)

    case DesugaredAst.Expr.Force(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.Force(e, loc)
  }

  /** Performs naming on the Java interop expression `exp0`. */
  private def visitJvmExpr(exp0: DesugaredAst.Expr.JvmExpr)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Expr = exp0 match {
    case DesugaredAst.Expr.InvokeConstructor(className, exps, loc) =>
      val es = exps.map(visitExp(_))
      NamedAst.Expr.InvokeConstructor(className, es, loc)

    case DesugaredAst.Expr.InvokeSuperConstructor(exps, loc) =>
      val es = exps.map(visitExp(_))
      NamedAst.Expr.InvokeSuperConstructor(es, loc)

    case DesugaredAst.Expr.InvokeMethod(exp, name, exps, loc) =>
      val e = visitExp(exp)
      val es = exps.map(visitExp(_))
      NamedAst.Expr.InvokeMethod(e, name, es, loc)

    case DesugaredAst.Expr.InvokeSuperMethod(methodName, exps, loc) =>
      val es = exps.map(visitExp(_))
      NamedAst.Expr.InvokeSuperMethod(methodName, es, loc)

    case DesugaredAst.Expr.GetField(exp, name, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.GetField(e, name, loc)
  }

  /** Performs naming on the channel or concurrency expression `exp0`. */
  private def visitChannelExpr(exp0: DesugaredAst.Expr.ChannelExpr)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Expr = exp0 match {
    case DesugaredAst.Expr.NewChannel(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.NewChannel(e, loc)

    case DesugaredAst.Expr.GetChannel(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Expr.GetChannel(e, loc)

    case DesugaredAst.Expr.PutChannel(exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.PutChannel(e1, e2, loc)

    case DesugaredAst.Expr.SelectChannel(rules, exp, loc) =>
      val rs = rules.map(visitSelectChannelRule)
      val e = exp.map(visitExp(_))
      NamedAst.Expr.SelectChannel(rs, e, loc)

    case DesugaredAst.Expr.Spawn(exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.Spawn(e1, e2, loc)

    case DesugaredAst.Expr.ParYield(frags, exp, loc) =>
      val e = visitExp(exp)
      val fs = frags.map(visitParYieldFragment(_))
      NamedAst.Expr.ParYield(fs, e, loc)
  }

  /** Performs naming on the Datalog expression `exp0`. */
  private def visitFixpointExpr(exp0: DesugaredAst.Expr.FixpointExpr)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Expr = exp0 match {
    case DesugaredAst.Expr.FixpointConstraintSet(cs0, loc) =>
      val cs = cs0.map(visitConstraint)
      NamedAst.Expr.FixpointConstraintSet(cs, loc)

    case DesugaredAst.Expr.FixpointLambda(pparams, exp, loc) =>
      val ps = pparams.map(visitPredicateParam)
      val e = visitExp(exp)
      NamedAst.Expr.FixpointLambda(ps, e, loc)

    case DesugaredAst.Expr.FixpointMerge(exp1, exp2, loc) =>
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.Expr.FixpointMerge(e1, e2, loc)

    case DesugaredAst.Expr.FixpointQueryWithProvenance(exps, select, withh, loc) =>
      val es = exps.map(visitExp)
      val s = visitHeadPredicate(select)
      NamedAst.Expr.FixpointQueryWithProvenance(es, s, withh, loc)

    case DesugaredAst.Expr.FixpointQueryWithSelect(exps, queryExp, selects, from, where, pred, loc) =>
      val es = exps.map(visitExp)
      val qe = visitExp(queryExp)
      val ss = selects.map(visitExp)
      val f = from.map(visitBodyPredicate)
      val w = where.map(visitExp)
      NamedAst.Expr.FixpointQueryWithSelect(es, qe, ss, f, w, pred, loc)

    case DesugaredAst.Expr.FixpointSolveWithProject(exps, optPreds, mode, loc) =>
      val es = exps.map(visitExp)
      NamedAst.Expr.FixpointSolveWithProject(es, optPreds, mode, loc)

    case DesugaredAst.Expr.FixpointInjectInto(exps, predsAndArities, loc) =>
      val es = exps.map(visitExp)
      NamedAst.Expr.FixpointInjectInto(es, predsAndArities, loc)
  }

  /**
    * Performs naming on the given match rule `rule0`.
    */
  private def visitMatchRule(rule0: DesugaredAst.MatchRule)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.MatchRule = rule0 match {
    case DesugaredAst.MatchRule(pat, exp1, exp2, loc) =>
      val p = visitPattern(pat)
      val e1 = exp1.map(visitExp(_))
      val e2 = visitExp(exp2)
      NamedAst.MatchRule(p, e1, e2, loc)
  }

  /**
    * Performs naming on the given ext match rule `rule0`.
    */
  private def visitExtMatchRule(rule0: DesugaredAst.ExtMatchRule)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.ExtMatchRule = rule0 match {
    case DesugaredAst.ExtMatchRule(pat, exp, loc) =>
      val p = visitExtPattern(pat)
      val e = visitExp(exp)
      NamedAst.ExtMatchRule(p, e, loc)
  }

  /**
    * Performs naming on the given restrictable choose rule `rule0`.
    */
  private def visitRestrictableChooseRule(rule0: DesugaredAst.RestrictableChooseRule)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.RestrictableChooseRule = rule0 match {
    case DesugaredAst.RestrictableChooseRule(pat, exp1) =>
      val p = visitRestrictablePattern(pat)
      val e1 = visitExp(exp1)
      NamedAst.RestrictableChooseRule(p, e1)
  }

  /**
    * Performs naming on the given struct field expression `exp0`.
    */
  private def visitStructField(field: (Name.Label, DesugaredAst.Expr))(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): (Name.Label, NamedAst.Expr) = field match {
    case (n, exp0) =>
      val e = visitExp(exp0)
      (n, e)
  }

  /**
    * Performs naming on the given try-catch rule `rule0`.
    */
  private def visitTryCatchRule(rule0: DesugaredAst.CatchRule)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.CatchRule = rule0 match {
    case DesugaredAst.CatchRule(ident, className, body, loc) =>
      val sym = Symbol.freshVarSym(ident, BoundBy.CatchRule)
      val b = visitExp(body)
      NamedAst.CatchRule(sym, className, b, loc)
  }

  /**
    * Performs naming on the given handler rule `rule0`.
    */
  private def visitRunWithRule(rule0: DesugaredAst.HandlerRule)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.HandlerRule = rule0 match {
    case DesugaredAst.HandlerRule(op, fparams, body0, loc) =>
      val fps = fparams.map(visitFormalParam)
      val b = visitExp(body0)
      NamedAst.HandlerRule(op, fps, b, loc)
  }

  /**
    * Performs naming on the given select channel rule `rule0`.
    */
  private def visitSelectChannelRule(rule0: DesugaredAst.SelectChannelRule)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.SelectChannelRule = rule0 match {
    case DesugaredAst.SelectChannelRule(ident, exp1, exp2, loc) =>
      // make a fresh variable symbol for the local recursive variable.
      val sym = Symbol.freshVarSym(ident, BoundBy.SelectRule)
      val e1 = visitExp(exp1)
      val e2 = visitExp(exp2)
      NamedAst.SelectChannelRule(sym, e1, e2, loc)
  }

  /**
    * Performs naming on the given par-yield fragment `frag0`.
    */
  private def visitParYieldFragment(frag0: DesugaredAst.ParYieldFragment)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.ParYieldFragment = frag0 match {
    case DesugaredAst.ParYieldFragment(pat, exp1, l) =>
      val p = visitPattern(pat)
      val e1 = visitExp(exp1)
      NamedAst.ParYieldFragment(p, e1, l)
  }

  /**
    * Names the given pattern `pat0`.
    */
  private def visitPattern(pat0: DesugaredAst.Pattern)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Pattern = pat0 match {
    case DesugaredAst.Pattern.Wild(loc) => NamedAst.Pattern.Wild(loc)
    case DesugaredAst.Pattern.Var(ident, loc) =>
      // make a fresh variable symbol for the local variable.
      val sym = Symbol.freshVarSym(ident, BoundBy.Pattern)
      NamedAst.Pattern.Var(sym, loc)

    case DesugaredAst.Pattern.Cst(cst, loc) => NamedAst.Pattern.Cst(cst, loc)

    case DesugaredAst.Pattern.Tag(qname, pats, loc) =>
      NamedAst.Pattern.Tag(qname, pats.map(visitPattern), loc)

    case DesugaredAst.Pattern.Tuple(elms, loc) =>
      NamedAst.Pattern.Tuple(elms.map(visitPattern), loc)

    case DesugaredAst.Pattern.Record(pats, pat, loc) =>
      val psVal = pats.map {
        case DesugaredAst.Pattern.Record.RecordLabelPattern(label, pat1, loc1) =>
          val p = pat1 match {
            case Some(p1) => visitPattern(p1)
            case None =>
              // Introduce new symbols if there is no pattern
              val sym = Symbol.freshVarSym(label.name, BoundBy.Pattern, label.loc)
              NamedAst.Pattern.Var(sym, label.loc)
          }
          NamedAst.Pattern.Record.RecordLabelPattern(label, p, loc1)
      }
      val pVal = visitPattern(pat)
      NamedAst.Pattern.Record(psVal, pVal, loc)

    case DesugaredAst.Pattern.Error(loc) => NamedAst.Pattern.Error(loc)
  }

  /**
    * Names the given ext pattern `pat0`.
    */
  private def visitExtPattern(pat0: DesugaredAst.ExtPattern)(implicit scope: RegionScope, flix: Flix): NamedAst.ExtPattern = pat0 match {
    case DesugaredAst.ExtPattern.Default(loc) =>
      NamedAst.ExtPattern.Default(loc)

    case DesugaredAst.ExtPattern.Tag(label, pats, loc) =>
      val ps = pats.map(visitExtTagPattern)
      NamedAst.ExtPattern.Tag(label, ps, loc)

    case DesugaredAst.ExtPattern.Error(loc) =>
      NamedAst.ExtPattern.Error(loc)
  }

  /**
    * Names the given ext tag pattern `pat0`.
    */
  private def visitExtTagPattern(pat0: DesugaredAst.ExtTagPattern)(implicit scope: RegionScope, flix: Flix): NamedAst.ExtTagPattern = pat0 match {
    case DesugaredAst.ExtTagPattern.Wild(loc) =>
      NamedAst.ExtTagPattern.Wild(loc)

    case DesugaredAst.ExtTagPattern.Var(ident, loc) =>
      // make a fresh variable symbol for the local variable.
      val sym = Symbol.freshVarSym(ident, BoundBy.Pattern)
      NamedAst.ExtTagPattern.Var(sym, loc)

    case DesugaredAst.ExtTagPattern.Unit(loc) =>
      NamedAst.ExtTagPattern.Unit(loc)

    case DesugaredAst.ExtTagPattern.Error(loc) =>
      NamedAst.ExtTagPattern.Error(loc)
  }

  /**
    * Names the given pattern `pat0`
    */
  private def visitRestrictablePattern(pat0: DesugaredAst.RestrictableChoosePattern)(implicit scope: RegionScope, flix: Flix): NamedAst.RestrictableChoosePattern = {
    def visitVarPlace(vp: DesugaredAst.RestrictableChoosePattern.VarOrWild): NamedAst.RestrictableChoosePattern.VarOrWild = vp match {
      case DesugaredAst.RestrictableChoosePattern.Wild(loc) => NamedAst.RestrictableChoosePattern.Wild(loc)
      case DesugaredAst.RestrictableChoosePattern.Var(ident, loc) =>
        // make a fresh variable symbol for the local variable.
        val sym = Symbol.freshVarSym(ident, BoundBy.Pattern)
        NamedAst.RestrictableChoosePattern.Var(sym, loc)
      case DesugaredAst.RestrictableChoosePattern.Error(loc) => NamedAst.RestrictableChoosePattern.Error(loc)
    }

    pat0 match {
      case DesugaredAst.RestrictableChoosePattern.Tag(qname, pats, loc) =>
        NamedAst.RestrictableChoosePattern.Tag(qname, pats.map(visitVarPlace), loc)
      case DesugaredAst.RestrictableChoosePattern.Error(loc) =>
        NamedAst.RestrictableChoosePattern.Error(loc)
    }
  }

  /**
    * Names the given head predicate `head`.
    */
  private def visitHeadPredicate(head: DesugaredAst.Predicate.Head)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Predicate.Head = head match {
    case DesugaredAst.Predicate.Head.Atom(pred, den, exps, loc) =>
      val es = exps.map(visitExp)
      NamedAst.Predicate.Head.Atom(pred, den, es, loc)
  }

  /**
    * Names the given body predicate `body`.
    */
  private def visitBodyPredicate(body: DesugaredAst.Predicate.Body)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.Predicate.Body = body match {
    case DesugaredAst.Predicate.Body.Atom(pred, den, polarity, fixity, terms, loc) =>
      val ts = terms.map(visitPattern)
      NamedAst.Predicate.Body.Atom(pred, den, polarity, fixity, ts, loc)

    case DesugaredAst.Predicate.Body.Functional(idents, exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Predicate.Body.Functional(idents, e, loc)

    case DesugaredAst.Predicate.Body.Guard(exp, loc) =>
      val e = visitExp(exp)
      NamedAst.Predicate.Body.Guard(e, loc)
  }

  /**
    * Names the given type `tpe0`.
    */
  private def visitType(tpe0: DesugaredAst.Type)(implicit sctx: SharedContext, flix: Flix): NamedAst.Type = tpe0 match {
    case DesugaredAst.Type.Unit(loc) =>
      NamedAst.Type.Unit(loc)

    case DesugaredAst.Type.Var(ident, loc) =>
      //
      // Check for [[NameError.SuspiciousTypeVarName]].
      //
      if (isSuspiciousTypeVarName(ident.name)) {
        // TODO NS-REFACTOR maybe check this at declaration site instead of use site
        sctx.errors.add(NameError.SuspiciousTypeVarName(ident.name, loc))
      }
      NamedAst.Type.Var(ident, loc)

    case DesugaredAst.Type.Ambiguous(qname, loc) =>
      NamedAst.Type.Ambiguous(qname, loc)

    case DesugaredAst.Type.Tuple(tpes, loc) =>
      val ts = tpes.map(visitType)
      NamedAst.Type.Tuple(ts, loc)

    case DesugaredAst.Type.RecordRowEmpty(loc) =>
      NamedAst.Type.RecordRowEmpty(loc)

    case DesugaredAst.Type.RecordRowExtend(label, tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.RecordRowExtend(label, t1, t2, loc)

    case DesugaredAst.Type.Record(tpe, loc) =>
      val t = visitType(tpe)
      NamedAst.Type.Record(t, loc)

    case DesugaredAst.Type.SchemaRowEmpty(loc) =>
      NamedAst.Type.SchemaRowEmpty(loc)

    case DesugaredAst.Type.SchemaRowExtendByAlias(qname, targs, tpe, loc) =>
      val ts = targs.map(visitType)
      val t = visitType(tpe)
      NamedAst.Type.SchemaRowExtendWithAlias(qname, ts, t, loc)

    case DesugaredAst.Type.SchemaRowExtendByTypes(ident, den, tpes, tpe, loc) =>
      val ts = tpes.map(visitType)
      val t = visitType(tpe)
      NamedAst.Type.SchemaRowExtendWithTypes(ident, den, ts, t, loc)

    case DesugaredAst.Type.Schema(tpe, loc) =>
      val t = visitType(tpe)
      NamedAst.Type.Schema(t, loc)

    case DesugaredAst.Type.Extensible(tpe, loc) =>
      val t = visitType(tpe)
      NamedAst.Type.Extensible(t, loc)

    case DesugaredAst.Type.Arrow(tparams, eff, tpe, loc) =>
      val ts = tparams.map(visitType)
      val ef = eff.map(visitType)
      val t = visitType(tpe)
      NamedAst.Type.Arrow(ts, ef, t, loc)

    case DesugaredAst.Type.Apply(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.Apply(t1, t2, loc)

    case DesugaredAst.Type.True(loc) =>
      NamedAst.Type.True(loc)

    case DesugaredAst.Type.False(loc) =>
      NamedAst.Type.False(loc)

    case DesugaredAst.Type.Not(tpe, loc) =>
      val t = visitType(tpe)
      NamedAst.Type.Not(t, loc)

    case DesugaredAst.Type.And(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.And(t1, t2, loc)

    case DesugaredAst.Type.Or(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.Or(t1, t2, loc)

    case DesugaredAst.Type.Complement(tpe, loc) =>
      val t = visitType(tpe)
      NamedAst.Type.Complement(t, loc)

    case DesugaredAst.Type.Union(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.Union(t1, t2, loc)

    case DesugaredAst.Type.Intersection(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.Intersection(t1, t2, loc)

    case DesugaredAst.Type.Difference(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.Difference(t1, t2, loc)

    case DesugaredAst.Type.Pure(loc) =>
      NamedAst.Type.Pure(loc)

    case DesugaredAst.Type.CaseSet(cases, loc) =>
      NamedAst.Type.CaseSet(cases, loc)

    case DesugaredAst.Type.CaseComplement(tpe, loc) =>
      val t = visitType(tpe)
      NamedAst.Type.CaseComplement(t, loc)

    case DesugaredAst.Type.CaseUnion(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.CaseUnion(t1, t2, loc)

    case DesugaredAst.Type.CaseIntersection(tpe1, tpe2, loc) =>
      val t1 = visitType(tpe1)
      val t2 = visitType(tpe2)
      NamedAst.Type.CaseIntersection(t1, t2, loc)

    case DesugaredAst.Type.Ascribe(tpe, kind, loc) =>
      val t = visitType(tpe)
      val k = visitKind(kind)
      NamedAst.Type.Ascribe(t, k, loc)

    case DesugaredAst.Type.Error(loc) =>
      NamedAst.Type.Error(loc)
  }

  /**
    * Performs naming on the given kind.
    */
  private def visitKind(k0: DesugaredAst.Kind): NamedAst.Kind = k0 match {
    case DesugaredAst.Kind.Ambiguous(qname, loc) => NamedAst.Kind.Ambiguous(qname, loc)
    case DesugaredAst.Kind.Arrow(k10, k20, loc) =>
      val k1 = visitKind(k10)
      val k2 = visitKind(k20)
      NamedAst.Kind.Arrow(k1, k2, loc)
  }

  /**
    * Returns `true` if the given string `s` is a suspicious type variable name.
    */
  private def isSuspiciousTypeVarName(s: String): Boolean = s match {
    case "void" => true
    case "unit" => true
    case "bool" => true
    case "char" => true
    case "float" => true
    case "float32" => true
    case "float64" => true
    case "int8" => true
    case "int16" => true
    case "int32" => true
    case "int64" => true
    case "bigint" => true
    case "string" => true
    case "array" => true
    case "vector" => true
    case "univ" => true
    case _ => false
  }

  /**
    * Returns all the free variables in the given pattern `pat0`.
    */
  private def freeVars(pat0: DesugaredAst.Pattern): List[Name.Ident] = pat0 match {
    case DesugaredAst.Pattern.Var(ident, _) => List(ident)
    case DesugaredAst.Pattern.Wild(_) => Nil
    case DesugaredAst.Pattern.Cst(_, _) => Nil
    case DesugaredAst.Pattern.Tag(_, ps, _) => ps.flatMap(freeVars)
    case DesugaredAst.Pattern.Tuple(elms, _) => elms.toList.flatMap(freeVars)
    case DesugaredAst.Pattern.Record(pats, pat, _) => recordPatternFreeVars(pats) ++ freeVars(pat)
    case DesugaredAst.Pattern.Error(_) => Nil
  }

  /**
    * Returns the free variables in the list of [[DesugaredAst.Pattern.Record.RecordLabelPattern]] `pats`.
    */
  private def recordPatternFreeVars(pats: List[DesugaredAst.Pattern.Record.RecordLabelPattern]): List[Name.Ident] = {
    def optFreeVars(rfp: DesugaredAst.Pattern.Record.RecordLabelPattern): List[Name.Ident] = rfp.pat.map(freeVars).getOrElse(Nil)

    pats.flatMap(optFreeVars)
  }

  /**
    * Returns the free variables in the given type `tpe0`.
    *
    * Does not include wildcard variables.
    */
  private def freeTypeVars(tpe0: DesugaredAst.Type): List[Name.Ident] = tpe0 match {
    case DesugaredAst.Type.Var(ident, _) if ident.isWild => Nil
    case DesugaredAst.Type.Var(ident, _) => ident :: Nil
    case DesugaredAst.Type.Ambiguous(_, _) => Nil
    case DesugaredAst.Type.Unit(_) => Nil
    case DesugaredAst.Type.Tuple(elms, _) => elms.toList.flatMap(freeTypeVars)
    case DesugaredAst.Type.RecordRowEmpty(_) => Nil
    case DesugaredAst.Type.RecordRowExtend(_, t, r, _) => freeTypeVars(t) ::: freeTypeVars(r)
    case DesugaredAst.Type.Record(row, _) => freeTypeVars(row)
    case DesugaredAst.Type.SchemaRowEmpty(_) => Nil
    case DesugaredAst.Type.SchemaRowExtendByTypes(_, _, ts, r, _) => ts.flatMap(freeTypeVars) ::: freeTypeVars(r)
    case DesugaredAst.Type.SchemaRowExtendByAlias(_, ts, r, _) => ts.flatMap(freeTypeVars) ::: freeTypeVars(r)
    case DesugaredAst.Type.Schema(row, _) => freeTypeVars(row)
    case DesugaredAst.Type.Extensible(row, _) => freeTypeVars(row)
    case DesugaredAst.Type.Arrow(tparams, eff, tresult, _) => tparams.flatMap(freeTypeVars) ::: eff.toList.flatMap(freeTypeVars) ::: freeTypeVars(tresult)
    case DesugaredAst.Type.Apply(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.True(_) => Nil
    case DesugaredAst.Type.False(_) => Nil
    case DesugaredAst.Type.Not(tpe, _) => freeTypeVars(tpe)
    case DesugaredAst.Type.And(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.Or(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.Complement(tpe, _) => freeTypeVars(tpe)
    case DesugaredAst.Type.Union(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.Intersection(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.Difference(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.Pure(_) => Nil
    case DesugaredAst.Type.CaseSet(_, _) => Nil
    case DesugaredAst.Type.CaseComplement(tpe, _) => freeTypeVars(tpe)
    case DesugaredAst.Type.CaseUnion(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.CaseIntersection(tpe1, tpe2, _) => freeTypeVars(tpe1) ++ freeTypeVars(tpe2)
    case DesugaredAst.Type.Ascribe(tpe, _, _) => freeTypeVars(tpe)
    case DesugaredAst.Type.Error(_) => Nil
  }

  /**
    * Performs naming on the given modifiers.
    *
    * Adds the `pub` modifier if in the root namespace.
    */
  private def visitModifiers(mod: Modifiers, ns0: Name.NName): Modifiers = {
    if (ns0.isRoot) {
      mod.asPublic
    } else {
      mod
    }
  }

  /**
    * Translates the given weeded formal parameter to a named formal parameter.
    */
  private def visitFormalParam(fparam: DesugaredAst.FormalParam)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.FormalParam = fparam match {
    case DesugaredAst.FormalParam(ident, tpe, loc) =>
      // Generate a fresh variable symbol for the identifier.
      val freshSym = Symbol.freshVarSym(ident, BoundBy.FormalParam)

      // Compute the type of the formal parameter or use the type variable of the symbol.
      val t = tpe.map(visitType)

      // Construct the formal parameter.
      NamedAst.FormalParam(freshSym, t, loc)
  }

  /**
    * Translates the given weeded predicate parameter to a named predicate parameter.
    */
  private def visitPredicateParam(pparam: DesugaredAst.PredicateParam)(implicit sctx: SharedContext, flix: Flix): NamedAst.PredicateParam = pparam match {
    case DesugaredAst.PredicateParam.PredicateParamUntyped(pred, loc) =>
      NamedAst.PredicateParam.PredicateParamUntyped(pred, loc)

    case DesugaredAst.PredicateParam.PredicateParamWithType(pred, den, tpes, loc) =>
      val ts = tpes.map(visitType)
      NamedAst.PredicateParam.PredicateParamWithType(pred, den, ts, loc)
  }

  /**
    * Translates the given weeded JvmMethod to a named JvmMethod.
    */
  private def visitJvmMethod(method: DesugaredAst.JvmMethod)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.JvmMethod = method match {
    case DesugaredAst.JvmMethod(ann, ident, fparams, exp0, tpe, eff, loc) =>
      val a = ann.map(visitJvmAnnotation)
      val fps = fparams.map(visitFormalParam)
      val t = visitType(tpe)
      val ef = eff.map(visitType)
      val e = visitExp(exp0)
      NamedAst.JvmMethod(a, ident, fps, e, t, ef, loc)
  }

  /**
    * Translates the given desugared JvmAnnotation to a named JvmAnnotation.
    */
  private def visitJvmAnnotation(ann0: DesugaredAst.JvmAnnotation): NamedAst.JvmAnnotation =
    NamedAst.JvmAnnotation(ann0.name, ann0.loc)

  /**
    * Translates the given weeded JvmConstructor to a named JvmConstructor.
    */
  private def visitJvmConstructor(constructor: DesugaredAst.JvmConstructor)(implicit scope: RegionScope, sctx: SharedContext, flix: Flix): NamedAst.JvmConstructor = constructor match {
    case DesugaredAst.JvmConstructor(exp0, tpe, eff, loc) =>
      val t = visitType(tpe)
      val ef = eff.map(visitType)
      val e = visitExp(exp0)
      NamedAst.JvmConstructor(e, t, ef, loc)
  }

  /**
    * Performs naming on the given type parameter.
    */
  private def visitTypeParam(tparam0: DesugaredAst.TypeParam)(implicit flix: Flix): NamedAst.TypeParam = tparam0 match {
    case DesugaredAst.TypeParam.Kinded(ident, kind) =>
      NamedAst.TypeParam.Kinded(ident, mkTypeVarSym(ident), visitKind(kind), ident.loc)
    case DesugaredAst.TypeParam.Unkinded(ident) =>
      NamedAst.TypeParam.Unkinded(ident, mkTypeVarSym(ident), ident.loc)
  }

  /**
    * Performs naming on the given type parameters `tparams0` from the given formal params `fparams` and overall type `tpe`.
    */
  private def getTypeParamsFromFormalParams(tparams0: List[DesugaredAst.TypeParam], fparams: Nel[DesugaredAst.FormalParam], tpe: DesugaredAst.Type, eff: Option[DesugaredAst.Type], econstrs: List[DesugaredAst.EqualityConstraint])(implicit flix: Flix): List[NamedAst.TypeParam] = {
    tparams0 match {
      case Nil => visitImplicitTypeParamsFromFormalParams(fparams, tpe, eff, econstrs)
      case tparams@(_ :: _) => visitExplicitTypeParams(tparams)
    }
  }

  /**
    * Returns the explicit type parameters from the given type parameter names.
    */
  private def visitExplicitTypeParams(tparams0: List[DesugaredAst.TypeParam])(implicit flix: Flix): List[NamedAst.TypeParam] = {
    tparams0.map {
      case DesugaredAst.TypeParam.Kinded(ident, kind) =>
        NamedAst.TypeParam.Kinded(ident, mkTypeVarSym(ident), visitKind(kind), ident.loc)
      case DesugaredAst.TypeParam.Unkinded(ident) =>
        NamedAst.TypeParam.Unkinded(ident, mkTypeVarSym(ident), ident.loc)
    }
  }

  /**
    * Returns the implicit type parameters constructed from the given types.
    */
  private def getImplicitTypeParamsFromTypes(types: List[DesugaredAst.Type])(implicit flix: Flix): List[NamedAst.TypeParam] = {
    val tvars = types.flatMap(freeTypeVars).distinct
    tvars.map {
      ident => NamedAst.TypeParam.Implicit(ident, mkTypeVarSym(ident), ident.loc)
    }
  }

  /**
    * Returns the implicit type parameters constructed from the given formal parameters and type.
    *
    * Does not include wildcard parameters. These are handled by the Resolver.
    */
  private def visitImplicitTypeParamsFromFormalParams(fparams: Nel[DesugaredAst.FormalParam], tpe: DesugaredAst.Type, eff: Option[DesugaredAst.Type], econstrs: List[DesugaredAst.EqualityConstraint])(implicit flix: Flix): List[NamedAst.TypeParam] = {
    // Compute the type variables that occur in the formal parameters.
    val fparamTvars = fparams.flatMap {
      case DesugaredAst.FormalParam(_, Some(tpe1), _) => freeTypeVars(tpe1)
      case DesugaredAst.FormalParam(_, None, _) => Nil
    }

    val tpeTvars = freeTypeVars(tpe)

    val effTvars = eff.toList.flatMap(freeTypeVars)

    val econstrTvars = econstrs.flatMap {
      // We only infer vars from the right-hand-side of the constraint.
      case DesugaredAst.EqualityConstraint(_, _, tpe2, _) => freeTypeVars(tpe2)
    }

    (fparamTvars ::: tpeTvars ::: effTvars ::: econstrTvars).distinct.map {
      ident => NamedAst.TypeParam.Implicit(ident, mkTypeVarSym(ident), ident.loc)
    }
  }

  /**
    * Gets the location of the symbol of the declaration.
    */
  private def getSymLocation(f: NamedAst.Declaration): SourceLocation = f match {
    case NamedAst.Declaration.Trait(_, _, _, sym, _, _, _, _, _) => sym.loc
    case NamedAst.Declaration.Sig(sym, _, _, _) => sym.loc
    case NamedAst.Declaration.Def(sym, _, _, _) => sym.loc
    case NamedAst.Declaration.Val(sym, _, _, _, _, _, _) => sym.loc
    case NamedAst.Declaration.Enum(_, _, _, sym, _, _, _, _) => sym.loc
    case NamedAst.Declaration.Struct(_, _, _, sym, _, _, _) => sym.loc
    case NamedAst.Declaration.StructField(_, _, sym, _, _) => sym.loc
    case NamedAst.Declaration.RestrictableEnum(_, _, _, sym, _, _, _, _, _) => sym.loc
    case NamedAst.Declaration.TypeAlias(_, _, _, sym, _, _, _) => sym.loc
    case NamedAst.Declaration.Effect(_, _, _, sym, _, _, _, _) => sym.loc
    case NamedAst.Declaration.EffectCase(sym, _, _) => sym.loc
    case NamedAst.Declaration.EffectValue(_, ident, _) => ident.loc
    case NamedAst.Declaration.Op(sym, _, _) => sym.loc
    case NamedAst.Declaration.Case(_, sym, _, _) => sym.loc
    case NamedAst.Declaration.RestrictableCase(sym, _, _) => sym.loc
    case NamedAst.Declaration.AssocTypeSig(_, _, sym, _, _, _, _) => sym.loc
    case NamedAst.Declaration.AssocTypeDef(_, _, _, _, _, loc) => throw InternalCompilerException("Unexpected associated type definition", loc)
    case NamedAst.Declaration.Instance(_, _, _, _, _, _, _, _, _, _, _, loc) => throw InternalCompilerException("Unexpected instance", loc)
    case NamedAst.Declaration.Mod(_, _, _, _, _, _, _, loc) => throw InternalCompilerException("Unexpected namespace", loc)
  }

  /**
    * Creates a flexible unkinded type variable symbol from the given ident.
    */
  private def mkTypeVarSym(ident: Name.Ident)(implicit flix: Flix): Symbol.UnkindedTypeVarSym = {
    // We use the top scope since this function is only used for creating top-level stuff.
    Symbol.freshUnkindedTypeVarSym(VarText.SourceText(ident.name), ident.loc)(RegionScope.Top, flix)
  }

  /**
    * Performs naming on the given `use`.
    */
  private def visitUseOrImport(use: DesugaredAst.UseOrImport): NamedAst.UseOrImport = use match {
    case DesugaredAst.UseOrImport.Use(pkg, qname, alias, loc) => NamedAst.UseOrImport.Use(pkg, qname, alias, loc)
    case DesugaredAst.UseOrImport.Import(name, alias, loc) => NamedAst.UseOrImport.Import(name, alias, loc)
  }

  /**
    * A structure holding the symbols and instances in the program.
    */
  case class SymbolTable(symbols: Map[List[String], ListMap[String, NamedAst.Declaration]], instances: Map[List[String], Map[String, List[NamedAst.Declaration.Instance]]], uses: Map[List[String], List[NamedAst.UseOrImport]])

  object SymbolTable {

    def empty: SymbolTable = SymbolTable(Map.empty, Map.empty, Map.empty)

  }

  /**
    * An enumeration of the kinds of defs.
    */
  private sealed trait DefKind

  private object DefKind {
    /**
      * A def that is a member of an instance or trait.
      */
    case object Member extends DefKind

    /**
      * A def that is not a member of an instance or trait.
      */
    case object NonMember extends DefKind
  }

  /**
    * Companion object for [[SharedContext]]
    */
  private object SharedContext {
    /**
      * Returns a fresh shared context.
      */
    def mk(): SharedContext = new SharedContext(new ConcurrentLinkedQueue())
  }

  /**
    * A global shared context. Must be thread-safe.
    *
    * @param errors the [[NameError]]s in the AST, if any.
    */
  private case class SharedContext(errors: ConcurrentLinkedQueue[NameError])

}
