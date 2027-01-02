/*
 * Copyright 2023 Holger Dal Mogensen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.tools.doc

import ca.uwaterloo.flix.api.lsp.SemanticTokenType
import ca.uwaterloo.flix.api.Version
import ca.uwaterloo.flix.language.ast.shared.*
import ca.uwaterloo.flix.language.ast.{Kind, SourceLocation, Symbol, Type, TypeConstructor, TypedAst}
import ca.uwaterloo.flix.language.fmt.{Pretty, RichText}
import ca.uwaterloo.flix.tools.pkg.Manifest
import ca.uwaterloo.flix.util.LocalResource
import org.commonmark.ext.gfm.tables.{TableCell, TablesExtension}
import org.commonmark.node.{AbstractVisitor, Heading, Node}
import org.commonmark.parser.Parser
import org.commonmark.renderer.html.{AttributeProvider, HtmlRenderer}

import java.io.IOException
import java.net.URLEncoder
import java.nio.file.{Files, Path, Paths}
import java.util.regex.Pattern
import scala.annotation.tailrec

/**
  * Generates the HTML API documentation for a compiled program.
  */
object HtmlDocumentor {

  /**
    * The "Pseudo-name" of the root namespace displayed on the pages.
    */
  private val RootNS: String = "Prelude"
  /**
    * The "Pseudo-name" of the root namespace used for its file name.
    */
  private val RootFileName: String = "index"

  /**
    * The path to the stylesheet, relative to the resources folder.
    */
  private val Stylesheet: String = "/doc/styles.css"

  /**
    * The path to the favicon, relative to the resources folder.
    */
  private val FavIcon: String = "/doc/favicon.png"

  /**
    * The path to the `index.js` script, relative to the resources folder.
    */
  private val Script: String = "/doc/index.js"

  /**
    * The path to the icon directory, relative to the resources folder.
    */
  private val Icons: String = "/doc/icons"

  /**
    * Matches an HTML comment, including any whitespace that follows it.
    */
  private val CommentPattern: Pattern = Pattern.compile("(?s)<!--.*?-->\\s*")

  /**
    * The icons of the documentation, as pairs of the CSS class that selects an icon and the name of
    * its SVG file, relative to [[Icons]].
    */
  private val IconClasses: List[(String, String)] = List(
    "check" -> "check",
    "close" -> "close",
    "open" -> "menu",
    "theme" -> "palette",
  )

  /**
    * The themes of the documentation, as pairs of the value of the `data-theme` attribute that
    * selects a theme in the stylesheet and the name of the theme in the menu, in the order of the
    * menu. `system` is no theme but the absence of one: with no attribute set, the stylesheet
    * follows the system between the light and dark variants of the default theme.
    */
  private val Themes: List[(String, String)] = List(
    "system" -> "System",
    "light" -> "Light",
    "dark" -> "Dark",
    "book-rust" -> "Book Rust",
    "book-navy" -> "Book Navy",
    "book-ayu" -> "Book Ayu",
  )

  /**
    * The font families that the stylesheet names, as `family` parameters of the Google Fonts CSS
    * API. The families of every theme are listed: a browser fetches a font only for a family and
    * weight that rendered text uses, so a reader never pays for the fonts of another theme. Only
    * the regular weight is served unless others are named; the bold weight of the font of code
    * sets the keywords of a source page.
    */
  private val FontFamilies: List[String] = List(
    "Fira+Code:wght@400;700",
    "Inter",
    "Noto+Sans",
    "Open+Sans:wght@400;700",
    "Oswald",
    "Source+Code+Pro:wght@400;700",
  )

  /**
    * The one stylesheet that serves the fonts of [[FontFamilies]].
    */
  private val FontStylesheet: String =
    FontFamilies.map("family=" + _).mkString("https://fonts.googleapis.com/css2?", "&", "&display=swap")

  /**
    * The built-in types that the documentation knows by name, e.g. `Int32` and `String`.
    *
    * The list serves two purposes:
    *   1. Its order is the order of the "Primitives" line of a trait page, see [[primitiveRank]]:
    *      the order in which the language reference presents the types, which puts `Int8` before
    *      `Int16`, where the alphabet puts it after `Int64`. A built-in type absent from the list
    *      follows the ones on it.
    *   1. Its members are the types that a module can be the module of, see [[builtinTypeOf]]: a
    *      module of the root that is named after one of them, e.g. the module `Int32`, has the
    *      instances of that type on its page.
    */
  private val BuiltinTypes: List[TypeConstructor] = List(
    TypeConstructor.Unit,
    TypeConstructor.Bool,
    TypeConstructor.Char,
    TypeConstructor.Float32,
    TypeConstructor.Float64,
    TypeConstructor.BigDecimal,
    TypeConstructor.Int8,
    TypeConstructor.Int16,
    TypeConstructor.Int32,
    TypeConstructor.Int64,
    TypeConstructor.BigInt,
    TypeConstructor.Str,
    TypeConstructor.Regex,
    TypeConstructor.Array,
    TypeConstructor.Vector,
  )

  /**
    * Generates the API documentation for `root` and writes it to `outputDir`.
    *
    * The declarations link to their source on the pages that [[HtmlHighlighter]] generates.
    *
    * The pages are presented as the documentation of the package that `pkg` is the manifest of, by
    * its name and version, or as that of Flix itself if `pkg` is `None`.
    *
    * The landing page shows `readme`, the Markdown text of the README of the package, if there is one.
    */
  def run(root: TypedAst.Root, origin: Origin, pkg: Option[Manifest], readme: Option[String], outputDir: Path): Unit = {
    val mod = documentedModules(root, origin)
    implicit val links: Links = new Links(documentedSymbols(mod), documentedBuiltins(mod), pkg, readme)
    visitMod(mod, outputDir)

    HtmlHighlighter.run(root, origin, outputDir)(documentPage)

    writeDocFile("404.html", document404(), outputDir)

    writeAssets(outputDir)
  }

  /**
    * Returns the modules under `origin` in `root` that [[run]] documents, as the tree it writes
    * pages for: split out of `root`, filtered to `origin`, and with each companion module paired
    * with the item it belongs to.
    */
  def documentedModules(root: TypedAst.Root, origin: Origin): Module = {
    val modulesRoot = splitModules(root)
    val filteredModulesRoot = filterModules(modulesRoot, origin)
    pairModules(filteredModulesRoot)
  }

  /**
    * Returns the symbols of every item that the given module tree `mod` documents: the traits,
    * effects, enums and structs, which have a page each, and the defs, signatures, operations,
    * type aliases, associated types, cases and fields, which have an anchor on one.
    */
  private def documentedSymbols(mod: Module): Set[Symbol] = {
    val syms = Set.newBuilder[Symbol]

    def addMod(m: Module): Unit = {
      m.submodules.foreach(addMod)
      m.traits.foreach(addTrait)
      m.effects.foreach(addEffect)
      m.enums.foreach(addEnum)
      m.structs.foreach(addStruct)
      syms ++= m.typeAliases.map(_.sym)
      syms ++= m.defs.map(_.sym)
    }

    def addTrait(t: Trait): Unit = {
      syms += t.decl.sym
      syms ++= t.decl.assocs.map(_.sym)
      syms ++= t.signatures.map(_.sym)
      syms ++= t.defs.map(_.sym)
      t.companionMod.foreach(addMod)
    }

    def addEffect(e: Effect): Unit = {
      syms += e.decl.sym
      syms ++= e.decl.ops.map(_.sym)
      e.companionMod.foreach(addMod)
    }

    def addEnum(e: Enum): Unit = {
      syms += e.decl.sym
      syms ++= e.decl.cases.keys
      e.companionMod.foreach(addMod)
    }

    def addStruct(s: Struct): Unit = {
      syms += s.decl.sym
      syms ++= s.decl.fields.keys
      s.companionMod.foreach(addMod)
    }

    addMod(mod)
    syms.result()
  }

  /**
    * Returns the built-in types that the given module tree `mod` documents, each with the module
    * whose page documents it, see [[builtinTypeOf]].
    *
    * Such a module is a module of the root. A companion module is not among the submodules of
    * `mod`, so a module that has no page of its own is never returned.
    */
  private def documentedBuiltins(mod: Module): Map[TypeConstructor, Symbol.ModuleSym] =
    mod.submodules.flatMap { m =>
      builtinTypeOf(m.sym) match {
        case None => Nil
        case Some(tc) => List(tc -> m.sym)
      }
    }.toMap

  /**
    * The resolver from a symbol to the URL of its documentation, given the symbols that are
    * `documented`, see [[documentedSymbols]], and from a built-in type to that of its, given the
    * `builtins` that are documented, see [[documentedBuiltins]].
    *
    * A symbol without documentation, e.g. a private declaration or one of another origin, resolves
    * to nothing, so that its name is written as a colored token rather than as a dead link. So does
    * a built-in type without a module, e.g. `Unit`.
    *
    * It also knows what the pages call the documented package, `pkg`, whose name is that of the
    * root module, which every page links to, and its `readme`, which the page of the root module shows.
    */
  private class Links(documented: Set[Symbol], builtins: Map[TypeConstructor, Symbol.ModuleSym], pkg: Option[Manifest], val readme: Option[String]) {

    /**
      * The name in the header of every page, e.g. `flix/extras`.
      */
    val siteName: String = pkg match {
      case None => "flix"
      case Some(manifest) => manifest.displayName
    }

    /**
      * The version in the header of every page, e.g. `0.5.0`.
      */
    val siteVersion: String = pkg match {
      case None => Version.CurrentVersion.toString
      case Some(manifest) => manifest.version.toString
    }

    /**
      * Returns the shortest name of the module symbol, where the root module of a package is named
      * after the package.
      */
    def nameOf(sym: Symbol.ModuleSym): String = pkg match {
      case Some(manifest) if sym.isRoot => manifest.displayName
      case _ => moduleName(sym)
    }

    def builtinLink(tc: TypeConstructor): Option[String] = builtins.get(tc) match {
      case None => None
      case Some(sym) => Some(escUrl(moduleFileName(sym)))
    }

    def link(sym: Symbol): Option[String] = if (!documented.contains(sym)) None else sym match {
      case s: Symbol.TraitSym => Some(escUrl(traitFileName(s)))
      case s: Symbol.EffSym => Some(escUrl(effectFileName(s)))
      case s: Symbol.EnumSym => Some(escUrl(enumFileName(s)))
      case s: Symbol.StructSym => Some(escUrl(structFileName(s)))
      case s: Symbol.DefnSym => Some(s"${escUrl(moduleFileName(Symbol.mkModuleSym(s.namespace)))}#def-${escUrl(s.name)}")
      case s: Symbol.SigSym => Some(s"${escUrl(traitFileName(s.trt))}#sig-${escUrl(s.name)}")
      case s: Symbol.OpSym => Some(s"${escUrl(effectFileName(s.eff))}#op-${escUrl(s.name)}")
      case s: Symbol.TypeAliasSym => Some(s"${escUrl(moduleFileName(Symbol.mkModuleSym(s.namespace)))}#ta-${escUrl(s.name)}")
      case s: Symbol.AssocTypeSym => Some(escUrl(traitFileName(s.trt)))
      case s: Symbol.CaseSym => Some(s"${escUrl(enumFileName(s.enumSym))}#case-${escUrl(s.name)}")
      case s: Symbol.StructFieldSym => Some(s"${escUrl(structFileName(s.structSym))}#field-${escUrl(s.name)}")
      case _ => None
    }

  }

  /**
    * Documents the given `Module`, `mod`, and all of its contained items, writing the resulting HTML to disk.
    */
  private def visitMod(mod: Module, outputDir: Path)(implicit links: Links): Unit = {
    writeDocFile(mod.fileName, documentModule(mod), outputDir)
    visitContents(mod, outputDir)
  }

  /**
    * Documents the given `Trait`, `trt`, and all of its contained items, writing the resulting HTML to disk.
    */
  private def visitTrait(trt: Trait, outputDir: Path)(implicit links: Links): Unit = {
    writeDocFile(trt.fileName, documentTrait(trt), outputDir)
    trt.companionMod.foreach(visitContents(_, outputDir))
  }

  /**
    * Documents the given `Effect`, `eff`, and all of its contained items, writing the resulting HTML to disk.
    */
  private def visitEffect(eff: Effect, outputDir: Path)(implicit links: Links): Unit = {
    writeDocFile(eff.fileName, documentEffect(eff), outputDir)
    eff.companionMod.foreach(visitContents(_, outputDir))
  }

  /**
    * Documents the given `Enum`, `enm`, and all of its contained items, writing the resulting HTML to disk.
    */
  private def visitEnum(enm: Enum, outputDir: Path)(implicit links: Links): Unit = {
    writeDocFile(enm.fileName, documentEnum(enm), outputDir)
    enm.companionMod.foreach(visitContents(_, outputDir))
  }

  /**
    * Documents the given `Struct`, `struct`, and all of its contained items, writing the resulting HTML to disk.
    */
  private def visitStruct(struct: Struct, outputDir: Path)(implicit links: Links): Unit = {
    writeDocFile(struct.fileName, documentStruct(struct), outputDir)
    struct.companionMod.foreach(visitContents(_, outputDir))
  }

  /**
    * Documents the items contained in the given `Module`, `mod`, but not the module itself,
    * writing the resulting HTML to disk.
    *
    * The items of a companion module are documented on the page of the item it belongs to,
    * so a companion module gets no page of its own.
    */
  private def visitContents(mod: Module, outputDir: Path)(implicit links: Links): Unit = {
    mod.submodules.foreach(visitMod(_, outputDir))
    mod.traits.foreach(visitTrait(_, outputDir))
    mod.effects.foreach(visitEffect(_, outputDir))
    mod.enums.foreach(visitEnum(_, outputDir))
    mod.structs.foreach(visitStruct(_, outputDir))
  }

  /**
    * Get the shortest name of the module symbol, e.g. 'StdOut'.
    */
  private def moduleName(sym: Symbol.ModuleSym): String = sym.ns.lastOption.getOrElse(RootNS)

  /**
    * Get the fully qualified name of the module symbol, e.g. 'System.StdOut'.
    */
  private def moduleQualifiedName(sym: Symbol.ModuleSym): String = if (sym.isRoot) RootNS else sym.toString

  /**
    * Get the file name of the module symbol, e.g. 'System.StdOut.html'.
    */
  private def moduleFileName(sym: Symbol.ModuleSym): String = s"${if (sym.isRoot) RootFileName else sym.toString}.html"

  /**
    * Get the shortest name of the trait symbol, e.g. 'Foldable'.
    */
  private def traitName(sym: Symbol.TraitSym): String = sym.name

  /**
    * Get the fully qualified name of the trait symbol, e.g. 'Fixpoint.PredSymsOf'.
    */
  private def traitQualifiedName(sym: Symbol.TraitSym): String = sym.toString

  /**
    * Get the file name of the trait symbol, e.g. 'Fixpoint.PredSymsOf.html'.
    */
  private def traitFileName(sym: Symbol.TraitSym): String = s"${sym.toString}.html"

  /**
    * Get the shortest name of the effect symbol, e.g. 'StdOut'.
    */
  private def effectName(sym: Symbol.EffSym): String = sym.name

  /**
    * Get the fully qualified name of the effect symbol, e.g. 'System.StdOut'.
    */
  private def effectQualifiedName(sym: Symbol.EffSym): String = sym.toString

  /**
    * Get the file name of the effect symbol, e.g. 'System.StdOut.html'.
    */
  private def effectFileName(sym: Symbol.EffSym): String = s"${sym.toString}.html"

  /**
    * Get the shortest name of the enum symbol, e.g. 'StdOut'.
    */
  private def enumName(sym: Symbol.EnumSym): String = sym.name

  /**
    * Get the fully qualified name of the enum symbol, e.g. 'System.StdOut'.
    */
  private def enumQualifiedName(sym: Symbol.EnumSym): String = sym.toString

  /**
    * Get the file name of the enum symbol, e.g. 'System.StdOut.html'.
    */
  private def enumFileName(sym: Symbol.EnumSym): String = s"${sym.toString}.html"

  /**
    * Get the shortest name of the struct symbol, e.g. 'MutSet'.
    */
  private def structName(sym: Symbol.StructSym): String = sym.name

  /**
    * Get the fully qualified name of the struct symbol, e.g. 'MutSet.MutSet'.
    */
  private def structQualifiedName(sym: Symbol.StructSym): String = sym.toString

  /**
    * Get the file name of the struct symbol, e.g. 'MutSet.MutSet.html'.
    */
  private def structFileName(sym: Symbol.StructSym): String = s"${sym.toString}.html"

  /**
    * Splits the modules present in the root into a tree of `HtmlDocumentor.Module`s, making them easier to work with.
    *
    * Note: This function leaves all companion module fields empty.
    * Use `pairModules` to fill them in.
    */
  private def splitModules(root: TypedAst.Root): Module = {

    /**
      * Visits a module and all of its submodules
      */
    def visitMod(moduleSym: Symbol.ModuleSym, parent: Option[Symbol.ModuleSym]): Module = {
      val mod = root.modules(moduleSym)

      var submodules: List[Symbol.ModuleSym] = Nil
      var traits: List[Trait] = Nil
      var effects: List[Effect] = Nil
      var enums: List[Enum] = Nil
      var structs: List[Struct] = Nil
      var typeAliases: List[TypedAst.TypeAlias] = Nil
      var defs: List[TypedAst.Def] = Nil
      mod.children.foreach {
        case sym: Symbol.ModuleSym => submodules = sym :: submodules
        case sym: Symbol.TraitSym =>
          traits = mkTrait(sym, moduleSym, root) :: traits
        case sym: Symbol.EffSym =>
          effects = mkEffect(sym, moduleSym, root) :: effects
        case sym: Symbol.EnumSym =>
          enums = mkEnum(sym, moduleSym, root) :: enums
        case sym: Symbol.StructSym =>
          structs = mkStruct(sym, moduleSym, root) :: structs
        case sym: Symbol.TypeAliasSym => typeAliases = root.typeAliases(sym) :: typeAliases
        case sym: Symbol.DefnSym => defs = root.defs(sym) :: defs
        case _ => // No op
      }

      val instances = builtinTypeOf(moduleSym) match {
        case None => Nil
        case Some(tc) => instancesOf(root)(_ == tc)
      }

      Module(
        moduleSym,
        mod.doc,
        instances,
        parent,
        submodules.map(visitMod(_, Some(moduleSym))),
        traits,
        effects,
        enums,
        structs,
        typeAliases,
        defs,
      )
    }

    visitMod(Symbol.mkModuleSym(Nil), None)
  }

  /**
    * Extracts all relevant information about the given `TraitSym` from the root, into a `HtmlDocumentor.Trait`,
    * leaving the companion module unpopulated.
    */
  private def mkTrait(sym: Symbol.TraitSym, parent: Symbol.ModuleSym, root: TypedAst.Root): Trait = {
    val decl = root.traits(sym)

    val (sigs, defs) = decl.sigs.partition(_.exp.isEmpty)
    val instances = root.instances.get(sym)
    val subTraits = root.traits.values.filter(t => t.superTraits.exists(_.symUse.sym == sym)).map(_.sym).toList

    Trait(decl, sigs, defs, instances, subTraits, parent, None)
  }

  /**
    * Extracts all relevant information about the given `EffSym` from the root, into a `HtmlDocumentor.Effect`,
    * * leaving the companion module unpopulated.
    */
  private def mkEffect(sym: Symbol.EffSym, parent: Symbol.ModuleSym, root: TypedAst.Root): Effect = {
    val defaultHandler = root.defaultHandlers.find(_.handledSym == sym).map(_.handlerSym)
    Effect(root.effects(sym), defaultHandler, parent, None)
  }

  /**
    * Extracts all relevant information about the given `EnumSym` from the root, into a `HtmlDocumentor.Enum`,
    * * leaving the companion module unpopulated.
    */
  private def mkEnum(sym: Symbol.EnumSym, parent: Symbol.ModuleSym, root: TypedAst.Root): Enum = {
    val instances = instancesOf(root) {
      case TypeConstructor.Enum(s, _) => s == sym
      case _ => false
    }
    Enum(root.enums(sym), instances, parent, None)
  }

  /**
    * Extracts all relevant information about the given `StructSym` from the root, into a `HtmlDocumentor.Struct`,
    * leaving the companion module unpopulated.
    */
  private def mkStruct(sym: Symbol.StructSym, parent: Symbol.ModuleSym, root: TypedAst.Root): Struct = {
    val instances = instancesOf(root) {
      case TypeConstructor.Struct(s, _) => s == sym
      case _ => false
    }
    Struct(root.structs(sym), instances, parent, None)
  }

  /**
    * Returns the built-in type that the module `sym` is the module of, if it is the module of one.
    *
    * A built-in type has no declaration, and so no companion module, but the functions of e.g.
    * `Int32` are in a module of the root that is named after it. Such a module is found by its
    * name: that of a type on [[BuiltinTypes]], as it is printed, e.g. `String` for
    * `TypeConstructor.Str`.
    */
  private def builtinTypeOf(sym: Symbol.ModuleSym): Option[TypeConstructor] = sym.ns match {
    case name :: Nil => BuiltinTypes.find(tc => Pretty.tycon(tc).plain == name)
    case _ => None
  }

  /**
    * Returns the instances in `root` that should be included on the page of the type whose
    * type constructor satisfies `isType`.
    *
    * An instance is included if:
    *   1. It is for the type directly, e.g. `Eq[Boxed]`.
    *   1. It is for the type applied to some number of arguments, e.g. `Eq[Chain[a]] with Eq[a]`.
    */
  private def instancesOf(root: TypedAst.Root)(isType: TypeConstructor => Boolean): List[TypedAst.Instance] =
    root.instances.values.filter(i => typeHead(i.tpe).exists(isType)).toList

  /**
    * Returns the type constructor at the head of `tpe`, if it has one, e.g. `List` for `List[a]`.
    */
  @tailrec
  private def typeHead(tpe: Type): Option[TypeConstructor] = tpe match {
    case Type.Cst(tc, _) => Some(tc)
    case Type.Apply(t, _, _) => typeHead(t)
    case _ => None
  }

  /**
    * Returns `true` if `tpe` is headed by a built-in type, such as `Int32`, `Vector` or a tuple,
    * which the documentation calls a primitive, and `false` if by an enum or a struct.
    */
  private def isPrimitiveType(tpe: Type): Boolean = typeHead(tpe).exists {
    case _: TypeConstructor.Enum | _: TypeConstructor.Struct => false
    case _ => true
  }

  /**
    * Returns the arity of `tpe` if it is a tuple type, e.g. `2` for `(a, b)`.
    */
  private def tupleArity(tpe: Type): Option[Int] = typeHead(tpe).collect {
    case TypeConstructor.Tuple(arity) => arity
  }

  /**
    * Returns the position of the head of `tpe` on [[BuiltinTypes]], or the length of that list
    * if it is not on it, so that such a type sorts after the ones that are.
    */
  private def primitiveRank(tpe: Type): Int = typeHead(tpe) match {
    case Some(tc) if BuiltinTypes.contains(tc) => BuiltinTypes.indexOf(tc)
    case _ => BuiltinTypes.length
  }

  /**
    * Filter the module, `mod`, and its children, removing all items and empty modules, which shouldn't appear in the documentation.
    */
  private def filterModules(mod: Module, origin: Origin): Module = {
    filterEmpty(filterContents(mod, origin))
  }

  /**
    * Returns a tree of modules corresponding to the given input,
    * but with all contained items that shouldn't appear in the documentation removed.
    *
    * Note: This function assumes that companion modules are unpopulated,
    * i.e. this should be called before `pairModules`.
    */
  private def filterContents(mod: Module, origin: Origin): Module = mod match {
    case Module(sym, doc, instances, parent, submodules, traits, effects, enums, structs, typeAliases, defs) =>
      Module(
        sym,
        doc,
        instances,
        parent,
        submodules.map(m => filterContents(m, origin)),
        traits.filter(c => c.decl.mod.isPublic && isFrom(origin, c.decl.sym.loc)).map(c => filterTrait(c)),
        effects.filter(e => e.decl.mod.isPublic && isFrom(origin, e.decl.sym.loc)).map(e => filterEffect(e)),
        enums.filter(e => e.decl.mod.isPublic && isFrom(origin, e.decl.sym.loc)).map(e => filterEnum(e)),
        structs.filter(s => s.decl.mod.isPublic && isFrom(origin, s.decl.sym.loc)).map(s => filterStruct(s)),
        typeAliases.filter(t => t.mod.isPublic && isFrom(origin, t.sym.loc)),
        defs.filter(d => d.spec.mod.isPublic && isFrom(origin, d.sym.loc)),
      )
  }

  /**
    * Returns `true` if the declaration at `loc` comes from a source with the origin `origin`.
    *
    * A module carries no location of its own, so what is documented is decided per declaration.
    * A module whose declarations are all filtered out is then pruned by [[filterEmpty]], which is
    * how the bundled library and every dependency drop out of a project's documentation.
    */
  private def isFrom(origin: Origin, loc: SourceLocation): Boolean = loc.source.origin == origin

  /**
    * Returns a `Trait` corresponding to the given `trt`,
    * but with all items that shouldn't appear in the documentation removed.
    *
    * Note: This function assumes that companion modules are unpopulated,
    * i.e. this should be called before `pairModules`.
    */
  private def filterTrait(trt: Trait): Trait = trt match {
    case Trait(TypedAst.Trait(doc, ann, mod, sym, tparam, superTraits, assocs, _, loc), signatures, defs, instances, subTraits, parent, _) =>
      Trait(
        TypedAst.Trait(
          doc,
          ann,
          mod,
          sym,
          tparam,
          superTraits,
          assocs,
          Nil,
          loc
        ),
        signatures.filter(s => s.spec.mod.isPublic),
        defs.filter(d => d.spec.mod.isPublic),
        instances,
        subTraits,
        parent,
        None
      )
  }


  /**
    * Returns an `Effect` corresponding to the given `eff`,
    * but with all items that shouldn't appear in the documentation removed.
    *
    * Note: This function assumes that companion modules are unpopulated,
    * i.e. this should be called before `pairModules`.
    */
  private def filterEffect(eff: Effect): Effect = eff match {
    case Effect(e, defaultHandler, parent, _) =>
      Effect(
        e,
        defaultHandler,
        parent,
        None,
      )
  }

  /**
    * Returns an `Enum` corresponding to the given `enm`,
    * but with all items that shouldn't appear in the documentation removed.
    *
    * Note: This function assumes that companion modules are unpopulated,
    * i.e. this should be called before `pairModules`.
    */
  private def filterEnum(enm: Enum): Enum = enm match {
    case Enum(e, instances, parent, _) =>
      Enum(
        e,
        instances,
        parent,
        None,
      )
  }

  /**
    * Returns a `Struct` corresponding to the given `struct`,
    * but with all items that shouldn't appear in the documentation removed.
    *
    * Note: This function assumes that companion modules are unpopulated,
    * i.e. this should be called before `pairModules`.
    */
  private def filterStruct(struct: Struct): Struct = struct match {
    case Struct(s, instances, parent, _) =>
      Struct(
        s,
        instances,
        parent,
        None,
      )
  }

  /**
    * Remove any modules and references to them if they:
    *   1. Contain no items
    *   1. Contain no submodules with any items
    *
    * Note: This function assumes that companion modules are unpopulated,
    * i.e. this should be called before `pairModules`.
    */
  private def filterEmpty(mod: Module): Module = {
    /**
      * Recursively walks the module tree removing empty modules.
      */
    def visitMod(mod: Module): Option[Module] = mod match {
      case Module(sym, doc, instances, parent, submodules, traits, effects, enums, structs, typeAliases, defs) =>
        val filteredSubMods = submodules.flatMap(visitMod)

        val isEmpty =
          filteredSubMods.isEmpty &&
            traits.isEmpty &&
            effects.isEmpty &&
            enums.isEmpty &&
            structs.isEmpty &&
            typeAliases.isEmpty &&
            defs.isEmpty

        if (isEmpty) None
        else Some(
          Module(
            sym,
            doc,
            instances,
            parent,
            filteredSubMods,
            traits,
            effects,
            enums,
            structs,
            typeAliases,
            defs
          )
        )
    }

    visitMod(mod)
      .getOrElse(Module(
        mod.sym,
        mod.doc,
        Nil,
        None,
        Nil,
        Nil,
        Nil,
        Nil,
        Nil,
        Nil,
        Nil,
      ))
  }

  /**
    * Get the given module tree, but with all companion modules paired to their respective items.
    */
  private def pairModules(mod: Module): Module = mod match {
    case Module(sym, doc, instances, parent, submodules, traits, effects, enums, structs, typeAliases, defs) =>

      val visitedSubmodules = submodules.map(pairModules)

      /** Modules that should not be included as a submodule */
      var companionMods: List[Module] = Nil

      val pairedTraits = traits.map { t =>
        val comp = visitedSubmodules.find(m => m.sym.ns.last == t.decl.sym.name)
        comp.foreach(c => companionMods = c :: companionMods)
        t.copy(companionMod = comp)
      }
      val pairedEffects = effects.map { e =>
        val comp = visitedSubmodules.find(m => m.sym.ns.last == e.decl.sym.name)
        comp.foreach(c => companionMods = c :: companionMods)
        e.copy(companionMod = comp)
      }
      val pairedEnums = enums.map { e =>
        val comp = visitedSubmodules.find(m => m.sym.ns.last == e.decl.sym.name)
        comp.foreach(c => companionMods = c :: companionMods)
        e.copy(companionMod = comp)
      }
      val pairedStructs = structs.map { s =>
        val comp = visitedSubmodules.find(m => m.sym.ns.last == s.decl.sym.name)
        comp.foreach(c => companionMods = c :: companionMods)
        s.copy(companionMod = comp)
      }

      val filteredSubmodules = visitedSubmodules.filterNot(companionMods.contains)

      Module(
        sym,
        doc,
        instances,
        parent,
        filteredSubmodules,
        pairedTraits,
        pairedEffects,
        pairedEnums,
        pairedStructs,
        typeAliases,
        defs,
      )
  }

  /**
    * Documents the given `Module`, `mod`, returning a string of HTML.
    */
  private def documentModule(mod: Module)(implicit links: Links): String = {
    implicit val sb: StringBuilder = new StringBuilder()

    val sortedSubModules = mod.submodules.sortBy(_.name)
    val sortedTraits = mod.traits.sortBy(_.name)
    val sortedEnums = mod.enums.sortBy(_.name)
    val sortedStructs = mod.structs.sortBy(_.name)
    val sortedEffs = mod.effects.sortBy(_.name)
    val sortedTypeAliases = mod.typeAliases.sortBy(_.sym.name)
    val sortedDefs = mod.defs.sortBy(_.sym.name)

    val name = links.nameOf(mod.sym)
    val qualifiedName = if (mod.sym.isRoot) name else mod.qualifiedName

    sb.append(mkHead(qualifiedName, mod.fileName))
    sb.append("<body>")

    docHeader()

    docSideBar(mod.parent, name) { () =>
      docSubModules(mod)
      docSideBarSection(
        "Traits",
        "traits",
        sortedTraits,
        (t: Trait) => sb.append(s"<a href='${escUrl(t.fileName)}'>${esc(t.name)}</a>"),
      )
      docSideBarSection(
        "Effects",
        "effects",
        sortedEffs,
        (e: Effect) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Enums",
        "enums",
        sortedEnums,
        (e: Enum) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Structs",
        "structs",
        sortedStructs,
        (s: Struct) => sb.append(s"<a href='${escUrl(s.fileName)}'>${esc(s.name)}</a>"),
      )
      docSideBarSection(
        "Type Aliases",
        "type-aliases",
        sortedTypeAliases,
        (t: TypedAst.TypeAlias) => sb.append(s"<a href='#ta-${escUrl(t.sym.name)}'>${esc(t.sym.name)}</a>"),
      )
      docSideBarSection(
        "Definitions",
        "definitions",
        sortedDefs,
        (d: TypedAst.Def) => sb.append(s"<a href='#def-${escUrl(d.sym.name)}'>${esc(d.sym.name)}</a>"),
      )
    }

    sb.append("<main id='main-content'>")
    docBreadcrumbs(mod.parent, name)
    // The README of the package, which the landing page shows, has a title of its own, so there the
    // name is hidden from view, but kept as the `h1` of the page.
    val readme = if (mod.sym.isRoot) links.readme.filterNot(_.isBlank) else None
    val hidden = if (readme.nonEmpty) " class='visually-hidden'" else ""
    sb.append(s"<h1$hidden>${esc(name)}</h1>")
    modDoc(mod.doc)
    readme.foreach(docReadme)
    docModuleInstances(mod.instances)
    docSummarySection("Modules", sortedSubModules, (m: Module) => m.doc)
    docSummarySection("Traits", sortedTraits, (t: Trait) => t.decl.doc)
    docSummarySection("Effects", sortedEffs, (e: Effect) => e.decl.doc)
    docSummarySection("Enums", sortedEnums, (e: Enum) => e.decl.doc)
    docSummarySection("Structs", sortedStructs, (s: Struct) => s.decl.doc)
    docSection("Type Aliases", sortedTypeAliases, docTypeAlias)
    docSection("Definitions", sortedDefs, docDef)
    sb.append("</main>")

    sb.append("</body>")
    sb.append("</html>")

    sb.toString()
  }

  /**
    * Documents the given `Trait`, `trt`, returning a string of HTML.
    */
  private def documentTrait(trt: Trait)(implicit links: Links): String = {
    implicit val sb: StringBuilder = new StringBuilder()

    val sortedAssocs = trt.decl.assocs.sortBy(_.sym.name)
    val sortedSigs = trt.signatures.sortBy(_.sym.name)
    val sortedTraitDefs = trt.defs.sortBy(_.sym.name)

    val mod = trt.companionMod
    val sortedTraits = mod.map(_.traits).getOrElse(Nil).sortBy(_.name)
    val sortedEnums = mod.map(_.enums).getOrElse(Nil).sortBy(_.name)
    val sortedStructs = mod.map(_.structs).getOrElse(Nil).sortBy(_.name)
    val sortedEffs = mod.map(_.effects).getOrElse(Nil).sortBy(_.name)
    val sortedTypeAliases = mod.map(_.typeAliases).getOrElse(Nil).sortBy(_.sym.name)
    val sortedModuleDefs = mod.map(_.defs).getOrElse(Nil).sortBy(_.sym.name)

    sb.append(mkHead(trt.qualifiedName, trt.fileName))
    sb.append("<body>")

    docHeader()

    docSideBar(Some(trt.parent), trt.name) { () =>
      mod.foreach(docSubModules)
      docSideBarSection(
        "Signatures",
        "signatures",
        sortedSigs,
        (s: TypedAst.Sig) => sb.append(s"<a href='#sig-${escUrl(s.sym.name)}'>${esc(s.sym.name)}</a>"),
      )
      docSideBarSection(
        "Trait Definitions",
        "trait-defs",
        sortedTraitDefs,
        (d: TypedAst.Sig) => sb.append(s"<a href='#sig-${escUrl(d.sym.name)}'>${esc(d.sym.name)}</a>"),
      )
      docSideBarSection(
        "Traits",
        "traits",
        sortedTraits,
        (t: Trait) => sb.append(s"<a href='${escUrl(t.fileName)}'>${esc(t.name)}</a>"),
      )
      docSideBarSection(
        "Effects",
        "effects",
        sortedEffs,
        (e: Effect) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Enums",
        "enums",
        sortedEnums,
        (e: Enum) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Structs",
        "structs",
        sortedStructs,
        (s: Struct) => sb.append(s"<a href='${escUrl(s.fileName)}'>${esc(s.name)}</a>"),
      )
      docSideBarSection(
        "Type Aliases",
        "type-aliases",
        sortedTypeAliases,
        (t: TypedAst.TypeAlias) => sb.append(s"<a href='#ta-${escUrl(t.sym.name)}'>${esc(t.sym.name)}</a>"),
      )
      docSideBarSection(
        "Module Definitions",
        "definitions",
        sortedModuleDefs,
        (d: TypedAst.Def) => sb.append(s"<a href='#def-${escUrl(d.sym.name)}'>${esc(d.sym.name)}</a>"),
      )
    }

    sb.append("<main id='main-content'>")
    docBreadcrumbs(Some(trt.parent), trt.name)
    sb.append(s"<h1>${esc(trt.name)}</h1>")
    mod.foreach(m => modDoc(m.doc))

    sb.append(s"<div class='box' id='main-box'>")
    docAnnotations(trt.decl.ann)
    sb.append("<div class='decl'>")
    sb.append("<code>")
    if (trt.decl.mod.isSealed) {
      sb.append("<span class='kw'>sealed</span> ")
    }
    sb.append("<span class='kw'>trait</span> ")
    sb.append(s"<span class='name'>${esc(trt.name)}</span>")
    docTypeParams(List(trt.decl.tparam))
    docTraitConstraints(trt.decl.superTraits)
    sb.append("</code>")
    docActions(None, trt.decl.loc)
    sb.append("</div>")
    docDoc(trt.decl.doc)
    docSubSection("Associated Types", sortedAssocs, docAssoc)
    docSubTraits(trt.subTraits)
    docInstanceTypes(trt.instances)
    sb.append("</div>")

    docSection("Signatures", sortedSigs, docSignature)
    docSection("Trait Definitions", sortedTraitDefs, docSignature)

    docSummarySection("Traits", sortedTraits, (t: Trait) => t.decl.doc)
    docSummarySection("Effects", sortedEffs, (e: Effect) => e.decl.doc)
    docSummarySection("Enums", sortedEnums, (e: Enum) => e.decl.doc)
    docSummarySection("Structs", sortedStructs, (s: Struct) => s.decl.doc)
    docSection("Type Aliases", sortedTypeAliases, docTypeAlias)
    docSection("Module Definitions", sortedModuleDefs, docDef)

    sb.append("</main>")

    sb.append("</body>")
    sb.append("</html>")

    sb.toString()
  }

  /**
    * Documents the given `Effect`, `eff`, returning a string of HTML.
    */
  private def documentEffect(eff: Effect)(implicit links: Links): String = {
    implicit val sb: StringBuilder = new StringBuilder()

    val sortedOps = eff.decl.ops.sortBy(_.sym.name)

    val mod = eff.companionMod
    val sortedTraits = mod.map(_.traits).getOrElse(Nil).sortBy(_.name)
    val sortedEnums = mod.map(_.enums).getOrElse(Nil).sortBy(_.name)
    val sortedStructs = mod.map(_.structs).getOrElse(Nil).sortBy(_.name)
    val sortedEffs = mod.map(_.effects).getOrElse(Nil).sortBy(_.name)
    val sortedTypeAliases = mod.map(_.typeAliases).getOrElse(Nil).sortBy(_.sym.name)
    val sortedModuleDefs = mod.map(_.defs).getOrElse(Nil).sortBy(_.sym.name)

    sb.append(mkHead(eff.qualifiedName, eff.fileName))
    sb.append("<body>")

    docHeader()

    docSideBar(Some(eff.parent), eff.name) { () =>
      mod.foreach(docSubModules)
      docSideBarSection(
        "Operations",
        "operations",
        sortedOps, (o: TypedAst.Op) => sb.append(s"<a href='#op-${escUrl(o.sym.name)}'>${esc(o.sym.name)}</a>")
      )
      docSideBarSection(
        "Traits",
        "traits",
        sortedTraits,
        (t: Trait) => sb.append(s"<a href='${escUrl(t.fileName)}'>${esc(t.name)}</a>"),
      )
      docSideBarSection(
        "Effects",
        "effects",
        sortedEffs,
        (e: Effect) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Enums",
        "enums",
        sortedEnums,
        (e: Enum) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Structs",
        "structs",
        sortedStructs,
        (s: Struct) => sb.append(s"<a href='${escUrl(s.fileName)}'>${esc(s.name)}</a>"),
      )
      docSideBarSection(
        "Type Aliases",
        "type-aliases",
        sortedTypeAliases,
        (t: TypedAst.TypeAlias) => sb.append(s"<a href='#ta-${escUrl(t.sym.name)}'>${esc(t.sym.name)}</a>"),
      )
      docSideBarSection(
        "Definitions",
        "definitions",
        sortedModuleDefs,
        (d: TypedAst.Def) => sb.append(s"<a href='#def-${escUrl(d.sym.name)}'>${esc(d.sym.name)}</a>"),
      )
    }

    sb.append("<main id='main-content'>")
    docBreadcrumbs(Some(eff.parent), eff.name)
    sb.append(s"<h1>${esc(eff.name)}</h1>")
    mod.foreach(m => modDoc(m.doc))

    sb.append(s"<div class='box'  id='main-box'>")
    docAnnotations(eff.decl.ann)
    sb.append("<div class='decl'>")
    sb.append("<code>")
    sb.append("<span class='kw'>eff</span> ")
    sb.append(s"<span class='name'>${esc(eff.name)}</span>")
    docTypeParams(eff.decl.tparams)
    sb.append("</code>")
    docActions(None, eff.decl.loc)
    sb.append("</div>")
    docDoc(eff.decl.doc)
    docDefaultHandler(eff.defaultHandler)
    sb.append("</div>")

    docSection("Operations", sortedOps, docOp)

    docSummarySection("Traits", sortedTraits, (t: Trait) => t.decl.doc)
    docSummarySection("Effects", sortedEffs, (e: Effect) => e.decl.doc)
    docSummarySection("Enums", sortedEnums, (e: Enum) => e.decl.doc)
    docSummarySection("Structs", sortedStructs, (s: Struct) => s.decl.doc)
    docSection("Type Aliases", sortedTypeAliases, docTypeAlias)
    docSection("Definitions", sortedModuleDefs, docDef)

    sb.append("</main>")

    sb.append("</body>")
    sb.append("</html>")

    sb.toString()
  }

  /**
    * Documents the given `Enum`, `enm`, returning a string of HTML.
    */
  private def documentEnum(enm: Enum)(implicit links: Links): String = {
    implicit val sb: StringBuilder = new StringBuilder()

    val mod = enm.companionMod
    val sortedTraits = mod.map(_.traits).getOrElse(Nil).sortBy(_.name)
    val sortedEnums = mod.map(_.enums).getOrElse(Nil).sortBy(_.name)
    val sortedStructs = mod.map(_.structs).getOrElse(Nil).sortBy(_.name)
    val sortedEffs = mod.map(_.effects).getOrElse(Nil).sortBy(_.name)
    val sortedTypeAliases = mod.map(_.typeAliases).getOrElse(Nil).sortBy(_.sym.name)
    val sortedModuleDefs = mod.map(_.defs).getOrElse(Nil).sortBy(_.sym.name)

    sb.append(mkHead(enm.qualifiedName, enm.fileName))
    sb.append("<body>")

    docHeader()

    docSideBar(Some(enm.parent), enm.name) { () =>
      mod.foreach(docSubModules)
      docSideBarSection(
        "Traits",
        "traits",
        sortedTraits,
        (t: Trait) => sb.append(s"<a href='${escUrl(t.fileName)}'>${esc(t.name)}</a>"),
      )
      docSideBarSection(
        "Effects",
        "effects",
        sortedEffs,
        (e: Effect) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Enums",
        "enums",
        sortedEnums,
        (e: Enum) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Structs",
        "structs",
        sortedStructs,
        (s: Struct) => sb.append(s"<a href='${escUrl(s.fileName)}'>${esc(s.name)}</a>"),
      )
      docSideBarSection(
        "Type Aliases",
        "type-aliases",
        sortedTypeAliases,
        (t: TypedAst.TypeAlias) => sb.append(s"<a href='#ta-${escUrl(t.sym.name)}'>${esc(t.sym.name)}</a>"),
      )
      docSideBarSection(
        "Definitions",
        "definitions",
        sortedModuleDefs,
        (d: TypedAst.Def) => sb.append(s"<a href='#def-${escUrl(d.sym.name)}'>${esc(d.sym.name)}</a>"),
      )
    }

    sb.append("<main id='main-content'>")
    docBreadcrumbs(Some(enm.parent), enm.name)
    sb.append(s"<h1>${esc(enm.name)}</h1>")
    mod.foreach(m => modDoc(m.doc))

    sb.append(s"<div class='box' id='main-box'>")
    docAnnotations(enm.decl.ann)
    sb.append("<div class='decl'>")
    sb.append("<code>")
    sb.append("<span class='kw'>enum</span> ")
    sb.append(s"<span class='name'>${esc(enm.name)}</span>")
    docTypeParams(enm.decl.tparams)
    docDerivations(enm.decl.derives)
    sb.append("</code>")
    docActions(None, enm.decl.loc)
    sb.append("</div>")
    docCases(enm.decl.cases.values.toList)
    docDoc(enm.decl.doc)
    docInstanceTraits(enm.instances)
    sb.append("</div>")

    docSummarySection("Traits", sortedTraits, (t: Trait) => t.decl.doc)
    docSummarySection("Effects", sortedEffs, (e: Effect) => e.decl.doc)
    docSummarySection("Enums", sortedEnums, (e: Enum) => e.decl.doc)
    docSummarySection("Structs", sortedStructs, (s: Struct) => s.decl.doc)
    docSection("Type Aliases", sortedTypeAliases, docTypeAlias)
    docSection("Definitions", sortedModuleDefs, docDef)

    sb.append("</main>")

    sb.append("</body>")
    sb.append("</html>")

    sb.toString()
  }

  /**
    * Documents the given `Struct`, `struct`, returning a string of HTML.
    */
  private def documentStruct(struct: Struct)(implicit links: Links): String = {
    implicit val sb: StringBuilder = new StringBuilder()

    val mod = struct.companionMod
    val sortedTraits = mod.map(_.traits).getOrElse(Nil).sortBy(_.name)
    val sortedEnums = mod.map(_.enums).getOrElse(Nil).sortBy(_.name)
    val sortedStructs = mod.map(_.structs).getOrElse(Nil).sortBy(_.name)
    val sortedEffs = mod.map(_.effects).getOrElse(Nil).sortBy(_.name)
    val sortedTypeAliases = mod.map(_.typeAliases).getOrElse(Nil).sortBy(_.sym.name)
    val sortedModuleDefs = mod.map(_.defs).getOrElse(Nil).sortBy(_.sym.name)

    sb.append(mkHead(struct.qualifiedName, struct.fileName))
    sb.append("<body>")

    docHeader()

    docSideBar(Some(struct.parent), struct.name) { () =>
      mod.foreach(docSubModules)
      docSideBarSection(
        "Traits",
        "traits",
        sortedTraits,
        (t: Trait) => sb.append(s"<a href='${escUrl(t.fileName)}'>${esc(t.name)}</a>"),
      )
      docSideBarSection(
        "Effects",
        "effects",
        sortedEffs,
        (e: Effect) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Enums",
        "enums",
        sortedEnums,
        (e: Enum) => sb.append(s"<a href='${escUrl(e.fileName)}'>${esc(e.name)}</a>"),
      )
      docSideBarSection(
        "Structs",
        "structs",
        sortedStructs,
        (s: Struct) => sb.append(s"<a href='${escUrl(s.fileName)}'>${esc(s.name)}</a>"),
      )
      docSideBarSection(
        "Type Aliases",
        "type-aliases",
        sortedTypeAliases,
        (t: TypedAst.TypeAlias) => sb.append(s"<a href='#ta-${escUrl(t.sym.name)}'>${esc(t.sym.name)}</a>"),
      )
      docSideBarSection(
        "Definitions",
        "definitions",
        sortedModuleDefs,
        (d: TypedAst.Def) => sb.append(s"<a href='#def-${escUrl(d.sym.name)}'>${esc(d.sym.name)}</a>"),
      )
    }

    sb.append("<main id='main-content'>")
    docBreadcrumbs(Some(struct.parent), struct.name)
    sb.append(s"<h1>${esc(struct.name)}</h1>")
    mod.foreach(m => modDoc(m.doc))

    sb.append(s"<div class='box' id='main-box'>")
    docAnnotations(struct.decl.ann)
    sb.append("<div class='decl'>")
    sb.append("<code>")
    sb.append("<span class='kw'>struct</span> ")
    sb.append(s"<span class='name'>${esc(struct.name)}</span>")
    docTypeParams(struct.decl.tparams)
    sb.append("</code>")
    docActions(None, struct.decl.loc)
    sb.append("</div>")
    docFields(struct.decl.fields.values.toList)
    docDoc(struct.decl.doc)
    docInstanceTraits(struct.instances)
    sb.append("</div>")

    docSummarySection("Traits", sortedTraits, (t: Trait) => t.decl.doc)
    docSummarySection("Effects", sortedEffs, (e: Effect) => e.decl.doc)
    docSummarySection("Enums", sortedEnums, (e: Enum) => e.decl.doc)
    docSummarySection("Structs", sortedStructs, (s: Struct) => s.decl.doc)
    docSection("Type Aliases", sortedTypeAliases, docTypeAlias)
    docSection("Definitions", sortedModuleDefs, docDef)

    sb.append("</main>")

    sb.append("</body>")
    sb.append("</html>")

    sb.toString()
  }

  /**
    * Documents the "page not found" error page, returning a string of HTML.
    */
  private def document404()(implicit links: Links): String = {
    implicit val sb: StringBuilder = new StringBuilder()

    sb.append(mkHead("Page Not Found", "404.html"))
    sb.append("<body>")

    docHeader()

    sb.append("<nav aria-label='Sidebar navigation'></nav>")

    sb.append("<main id='main-content'>")
    sb.append("<h1>Page Not Found</h1>")
    sb.append("<p>There is no page at this address.</p>")
    sb.append("<p><a href='index.html'>Go to the documentation home</a>.</p>")
    sb.append("</main>")

    sb.append("</body>")

    sb.toString()
  }

  /**
    * Documents a page without a sidebar that is called `name` and has the given `content`,
    * returning a string of HTML.
    *
    * This is the frame of the pages that [[HtmlHighlighter]] generates.
    */
  private def documentPage(name: String, fileName: String, content: String)(implicit links: Links): String = {
    implicit val sb: StringBuilder = new StringBuilder()

    sb.append(mkHead(name, fileName))
    sb.append("<body>")

    docHeader()

    sb.append("<main id='main-content'>")
    sb.append(content)
    sb.append("</main>")

    sb.append("</body>")
    sb.append("</html>")

    sb.toString()
  }

  /**
    * Generates the string representing the head of the HTML document.
    */
  private def mkHead(name: String, fileName: String): String = {
    s"""<!doctype html><html lang='en'>
       |<head>
       |<meta charset='utf-8'>
       |<meta name='viewport' content='width=device-width,initial-scale=1'>
       |<meta name='description' content='API documentation for ${esc(name)} | The Flix Programming Language'>
       |<!-- Runs synchronously, before the stylesheets, so the reader's stored theme is applied before first paint; a deferred/module script (like index.js below) would run too late and cause a flash of the wrong theme. -->
       |<script>
       |(function () {
       |    try {
       |        var theme = localStorage.getItem('flix-html-docs:theme');
       |        if (theme !== null) {
       |            document.documentElement.dataset.theme = theme;
       |        }
       |    } catch (e) {}
       |})();
       |</script>
       |<!-- Without script the theme menu could not apply a choice, so it is not shown. -->
       |<noscript><style>#theme-menu-button { display: none; }</style></noscript>
       |<link href='$FontStylesheet' rel='stylesheet'>
       |<link href='styles.css' rel='stylesheet'>
       |<link href='favicon.png' rel='icon'>
       |<script type='module' src='./index.js'></script>
       |<title>Flix | ${esc(name)}</title>
       |</head>
    """.stripMargin
  }

  /**
    * Generate the page header, with the name and the version of what is documented, see [[Links]].
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docHeader()(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append("<a class='skip-link' href='#main-content'>Skip to main content</a>")

    sb.append("<header>")

    // The site branding is not marked up as a heading: each page's own `h1` (in `<main>`) is
    // the sole top-level heading, so this must not introduce an `h2` that precedes it.
    sb.append("<div class='flix'>")
    sb.append(s"<p class='site-title'><a href='index.html'>${esc(links.siteName)}</a></p>")
    sb.append(s"<span class='version'>${esc(links.siteVersion)}</span>")
    sb.append("</div>")

    sb.append("<div class='spacer' role='presentation'></div>")

    // The menu is a popover: the browser opens it, closes it on Escape or a click outside, and
    // keeps it in the top layer. `index.js` applies and stores the choice, and moves the focus.
    sb.append("<button id='theme-menu-button' class='toggle' popovertarget='theme-menu' aria-label='Choose theme'>")
    docIcon("theme")
    sb.append("</button>")
    sb.append("<div id='theme-menu' popover>")
    sb.append("<ul role='menu' aria-label='Theme'>")
    for ((value, name) <- Themes) {
      // The stored theme, if any, is marked by `index.js`; until then the menu says System.
      val checked = value == "system"
      sb.append(s"<li role='none'><button role='menuitemradio' aria-checked='$checked' value='$value'>")
      docIcon("check")
      sb.append(s"$name</button></li>")
    }
    sb.append("</ul>")
    sb.append("</div>")

    // A `<label>` wrapping the checkbox gives the toggle a proper accessible name and an
    // interactive area that matches its whole visual hit target (rather than a bare `<div>`).
    sb.append("<label id='menu-toggle' class='toggle'>")
    sb.append("<input type='checkbox' aria-label='Toggle Navigation Menu'>")
    docIcon("open")
    docIcon("close")
    sb.append("</label>")

    sb.append("</header>")
  }

  /**
    * Generate the side bar with the contents specified by `docContents`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docSideBar(parent: Option[Symbol.ModuleSym], name: String)(docContents: () => Unit)(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append("<nav aria-label='Sidebar navigation'>")
    // The name of the item heads the sidebar, as the `h2` that the section `h3`s below sit under
    // in the outline of the nav landmark, with a link to the parent module beneath it.
    // On the root page of a package that name is already in the header right above the sidebar, so
    // there it is hidden from view, but kept for the outline.
    val hidden = if (parent.isEmpty && name == links.siteName) " visually-hidden" else ""
    sb.append(s"<div class='sidebar-head$hidden'>")
    sb.append(s"<h2>${esc(name)}</h2>")
    parent.foreach { p =>
      sb.append(s"<a class='parent' href='${escUrl(moduleFileName(p))}'>in ${esc(links.nameOf(p))}</a>")
    }
    sb.append("</div>")
    docContents()
    sb.append("</nav>")
  }

  /**
    * Generate the breadcrumb trail of the page of the item called `name` in the module `parent`:
    * a link to each enclosing module, outermost first, followed by `name` itself.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `parent` is `None`, i.e. the page is that of the root module, nothing will be generated.
    */
  private def docBreadcrumbs(parent: Option[Symbol.ModuleSym], name: String)(implicit links: Links, sb: StringBuilder): Unit = {
    parent.foreach { p =>
      sb.append("<div class='breadcrumbs'>")
      for (m <- p.ns.inits.toList.reverse.map(Symbol.mkModuleSym)) {
        sb.append(s"<a href='${escUrl(moduleFileName(m))}'>${esc(links.nameOf(m))}</a> / ")
      }
      sb.append(s"<span>${esc(name)}</span>")
      sb.append("</div>")
    }
  }

  /**
    * Documents a section in the side bar, (Modules, Traits, Enums, etc.), containing a `group` of items.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `group` is empty, nothing will be generated.
    *
    * @param name     The name of the section, e.g. "Modules".
    * @param cssClass A stable, purpose-named CSS class identifying the kind of items in `group`
    *                 (e.g. "traits"), used to style the list independently of `name`.
    * @param group    The list of items in the section, in the order that they should appear.
    * @param docElt   A function taking a single item from `group` and generating the corresponding HTML string.
    *                 Note that they will each be wrapped in an `<li>` tag.
    */
  private def docSideBarSection[T](name: String, cssClass: String, group: List[T], docElt: T => Unit)(implicit sb: StringBuilder): Unit = {
    if (group.isEmpty) {
      return
    }

    sb.append(s"<h3><a href='#${escUrl(name.replace(' ', '-'))}'>${esc(name)}</a></h3>")
    sb.append(s"<ul class='sidebar-list sidebar-list-${esc(cssClass)}'>")
    for (e <- group) {
      sb.append("<li>")
      docElt(e)
      sb.append("</li>")
    }
    sb.append("</ul>")
  }

  private def docSubModules(parentMod: Module)(implicit sb: StringBuilder): Unit = {
    val sortedItems = parentMod.submodules.sortBy(_.name)

    if (sortedItems.isEmpty) {
      return
    }

    sb.append("<h3>Modules</h3>")
    sb.append("<ul class='sidebar-list sidebar-list-modules'>")
    for (m <- sortedItems) {
      sb.append("<li>")
      sb.append(s"<a href='${escUrl(m.fileName)}'>${esc(m.name)}</a>")
      sb.append("</li>")
    }
    sb.append("</ul>")
  }

  /**
    * Documents a section, (Traits, Enums, Effects, etc.), containing a `group` of items.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `group` is empty, nothing will be generated.
    *
    * @param name   The name of the section, e.g. "Traits".
    *               This name will also be the id of the section.
    * @param group  The list of items in the section, in the order that they should appear.
    * @param docElt A function taking a single item from `group` and generating the corresponding HTML string.
    */
  private def docSection[T](name: String, group: List[T], docElt: T => Unit)(implicit sb: StringBuilder): Unit = {
    if (group.isEmpty) {
      return
    }

    sb.append(s"<section id='${name.replace(' ', '-')}'>")
    sb.append(s"<h2>$name</h2>")
    for (e <- group) {
      docElt(e)
    }
    sb.append("</section>")
  }

  /**
    * Documents a summary section, (Traits, Effects, Enums, Structs), in the main content column,
    * containing a `group` of items.
    *
    * Unlike [[docSection]], each item is summarized as a single table row containing its name,
    * linked to its own page, and the first paragraph of its documentation comment. This mirrors
    * how e.g. rustdoc and Javadoc summarize the members of a module/package.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `group` is empty, nothing will be generated.
    *
    * @param name   The name of the section, e.g. "Traits". This name will also be the id of the section.
    * @param group  The list of items in the section, in the order that they should appear.
    * @param getDoc A function returning the documentation comment of an item.
    */
  private def docSummarySection[T <: Item](name: String, group: List[T], getDoc: T => Doc)(implicit sb: StringBuilder): Unit = {
    if (group.isEmpty) {
      return
    }

    sb.append(s"<section id='${name.replace(' ', '-')}'>")
    sb.append(s"<h2>$name</h2>")
    sb.append("<table class='summary-table'>")
    for (e <- group) {
      sb.append("<tr>")
      sb.append(s"<td><a class='name' href='${escUrl(e.fileName)}'>${esc(e.name)}</a></td>")
      sb.append(s"<td>${esc(summaryText(getDoc(e)))}</td>")
      sb.append("</tr>")
    }
    sb.append("</table>")
    sb.append("</section>")
  }

  /**
    * Documents a subsection, (Signatures, Instances, etc.), containing a `group` of items.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `group` is empty, nothing will be generated.
    *
    * @param name   The name of the subsection, e.g. "Signatures".
    * @param group  The list of items in the section, in the order that they should appear.
    * @param docElt A function taking a single item from `group` and generating the corresponding HTML string.
    */
  private def docSubSection[T](name: String, group: List[T], docElt: T => Unit)(implicit sb: StringBuilder): Unit = {
    if (group.isEmpty) {
      return
    }

    sb.append(s"<section class='subsection'>")
    sb.append(s"<h2>${esc(name)}</h2>")
    for (e <- group) {
      docElt(e)
    }
    sb.append("</section>")
  }

  /**
    * Documents the given `TypeAlias`, `ta`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docTypeAlias(ta: TypedAst.TypeAlias)(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append(s"<div class='box' id='ta-${esc(ta.sym.name)}'>")
    sb.append("<div class='decl'>")
    sb.append("<code>")
    docRichText(Pretty.typeAliasDecl(ta))
    sb.append("</code>")
    docActions(Some(s"ta-${ta.sym.name}"), ta.loc)
    sb.append("</div>")
    docDoc(ta.doc)
    sb.append("</div>")
  }

  /**
    * Documents the given `Def`, `defn`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docDef(defn: TypedAst.Def)(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append(s"<div class='box' id='def-${esc(defn.sym.name)}'>")
    docSpec(defn.sym, defn.spec, defn.loc, Some(s"def-${defn.sym.name}"))
    sb.append("</div>")
  }

  /**
    * Documents the given `Sig`, `sig`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docSignature(sig: TypedAst.Sig)(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append(s"<div class='box' id='sig-${esc(sig.sym.name)}'>")
    docSpec(sig.sym, sig.spec, sig.loc, Some(s"sig-${sig.sym.name}"))
    sb.append("</div>")
  }

  /**
    * Documents the given `Op`, `op`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docOp(op: TypedAst.Op)(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append(s"<div class='box' id='op-${esc(op.sym.name)}'>")
    docSpec(op.sym, op.spec, op.loc, Some(s"op-${op.sym.name}"))
    sb.append("</div>")
  }

  /**
    * Documents the given `Spec`, `spec`, of the def, sig or op `sym`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docSpec(sym: QualifiedSym, spec: TypedAst.Spec, loc: SourceLocation, linkId: Option[String])(implicit links: Links, sb: StringBuilder): Unit = {
    val sc = spec.declaredScheme
    docAnnotations(spec.ann)
    sb.append("<div class='decl'>")
    sb.append(s"<code>")
    sb.append("<span class='head'>")
    docRichText(Pretty.specHead(sym, spec))
    sb.append("</span>")
    docClause("with", Pretty.withClause(sc.tconstrs))
    docClause("where", Pretty.whereClause(sc.econstrs))
    sb.append("</code>")
    docActions(linkId, loc)
    sb.append("</div>")
    docDoc(spec.doc)
  }

  /**
    * Documents the given `with` or `where` clause `clause` of a declaration, if there is one, after
    * a space.
    *
    * The clause is an element of its own, with the class `clause` and the class `cls` that tells
    * which clause it is: `with` or `where`. The stylesheet decides, per clause, where a declaration
    * that is too long for one line breaks.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docClause(cls: String, clause: Option[RichText])(implicit links: Links, sb: StringBuilder): Unit = clause.foreach { c =>
    sb.append(s" <span class='clause $cls'>")
    docRichText(c)
    sb.append("</span>")
  }

  /**
    * Documents the given associated type of a trait.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docAssoc(assoc: TypedAst.AssocTypeSig)(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append("<div>")
    sb.append("<div class='decl'>")
    sb.append("<code>")
    sb.append("<span class='kw'>type</span> ")
    sb.append(s"<span class='name'>${esc(assoc.sym.name)}</span>")
    sb.append(": ")
    docKind(assoc.kind)
    assoc.tpe.foreach { t =>
      sb.append(" = ")
      docType(t)
    }
    sb.append("</code>")
    docActions(None, assoc.loc)
    sb.append("</div>")
    docDoc(assoc.doc)
    sb.append("</div>")
  }

  /**
    * Documents the given `subTraits` of a trait, i.e. the traits that extend it directly, as one
    * comma-separated line under the heading "Sub-traits", e.g. `Applicative, Filterable,
    * Traversable` for `Functor`. Each trait links to its page.
    *
    * A sub-trait without documentation, e.g. a private trait, is left out, see [[Links]].
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If no sub-trait is documented, nothing will be generated.
    */
  private def docSubTraits(subTraits: List[Symbol.TraitSym])(implicit links: Links, sb: StringBuilder): Unit = {
    val documented = subTraits.filter(sym => links.link(sym).isDefined)
    if (documented.isEmpty) {
      return
    }

    sb.append("<section class='subsection sub-traits'>")
    sb.append("<h2>Sub-traits</h2>")
    sb.append("<p><code>")
    docList(documented.sortBy(_.name))(docTraitName)
    sb.append("</code></p>")
    sb.append("</section>")
  }

  /**
    * Documents the given `instances` of a trait by their types, under the heading "Instances", in
    * two groups: the "Primitives", i.e. the built-in types, see [[docPrimitiveInstances]], and the
    * "Non-primitives", i.e. the enums and structs, each a link to its page, in alphabetical order.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * A group with no types is left out. If `instances` is empty, nothing will be generated.
    */
  private def docInstanceTypes(instances: List[TypedAst.Instance])(implicit links: Links, sb: StringBuilder): Unit = {
    if (instances.isEmpty) {
      return
    }

    val (primitives, nonPrimitives) = instances.partition(i => isPrimitiveType(i.tpe))
    sb.append("<section class='subsection instances'>")
    sb.append("<h2>Instances</h2>")
    sb.append("<dl>")
    docPrimitiveInstances(primitives)
    if (nonPrimitives.nonEmpty) {
      sb.append("<dt>Non-primitives</dt>")
      sb.append("<dd><code>")
      docList(nonPrimitives.sortBy(i => Pretty.tpe(i.tpe).plain))(i => docInstanceType(i.tpe))
      sb.append("</code></dd>")
    }
    sb.append("</dl>")
    sb.append("</section>")
  }

  /**
    * Documents the given `instances` of a trait for built-in types as the "Primitives" group of the
    * instances of the trait: one comma-separated line, e.g. `Bool, Char, Int8, Int16, String,
    * Vector[a] and tuples of 2 to 15 elements`.
    *
    * The types follow [[BuiltinTypes]]. The tuple instances, one per arity, are summed up in
    * words at the end, since fifteen of them, from `(a1, a2)` to `(a1, ..., a15)`, would swamp the
    * line. They are listed as types only if their arities have a gap, which the words could not tell.
    *
    * The result will be appended to the given `StringBuilder`, `sb`, as a term and its description.
    *
    * If `instances` is empty, nothing will be generated.
    */
  private def docPrimitiveInstances(instances: List[TypedAst.Instance])(implicit links: Links, sb: StringBuilder): Unit = {
    if (instances.isEmpty) {
      return
    }

    val (tuples, others) = instances.partition(i => tupleArity(i.tpe).isDefined)
    val arities = tuples.flatMap(i => tupleArity(i.tpe)).sorted
    val summarized = arities.length > 1 && arities == (arities.head to arities.last).toList
    val listed = if (summarized) others else instances

    sb.append("<dt>Primitives</dt>")
    sb.append("<dd>")
    if (listed.nonEmpty) {
      sb.append("<code>")
      docList(listed.sortBy(i => (primitiveRank(i.tpe), Pretty.tpe(i.tpe).plain)))(i => docInstanceType(i.tpe))
      sb.append("</code>")
    }
    if (summarized) {
      val tuplesInWords = s"tuples of ${arities.head} to ${arities.last} elements"
      sb.append(if (listed.isEmpty) tuplesInWords else s" and $tuplesInWords")
    }
    sb.append("</dd>")
  }

  /**
    * Documents the given `instances` of a type by their traits, as one comma-separated line under
    * the heading "Instances", e.g. `Eq, Order, ToString`. Each trait links to its page, if it has one.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `instances` is empty, nothing will be generated.
    */
  private def docInstanceTraits(instances: List[TypedAst.Instance])(implicit links: Links, sb: StringBuilder): Unit = {
    if (instances.isEmpty) {
      return
    }

    sb.append("<section class='subsection instances'>")
    sb.append("<h2>Instances</h2>")
    sb.append("<p><code>")
    docList(instances.sortBy(_.trt.sym.name))(i => docTraitName(i.trt.sym))
    sb.append("</code></p>")
    sb.append("</section>")
  }

  /**
    * Documents the given `instances` of the built-in type that a module is the module of, see
    * [[builtinTypeOf]], by their traits, see [[docInstanceTraits]].
    *
    * A module has no declaration to head a box, so the instances are a box of their own, which
    * sets them as they are set on the page of an enum or a struct.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `instances` is empty, nothing will be generated.
    */
  private def docModuleInstances(instances: List[TypedAst.Instance])(implicit links: Links, sb: StringBuilder): Unit = {
    if (instances.isEmpty) {
      return
    }

    sb.append("<div class='box' id='main-box'>")
    docInstanceTraits(instances)
    sb.append("</div>")
  }

  /**
    * Documents the type `tpe` of an instance, see [[docType]]. A type headed by an enum or a struct
    * has the qualified name as its title, since two types of different modules may share a name,
    * e.g. `Chain.ViewLeft` and `Nec.ViewLeft`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docInstanceType(tpe: Type)(implicit links: Links, sb: StringBuilder): Unit = {
    val title = typeHead(tpe) match {
      case Some(TypeConstructor.Enum(sym, _)) => Some(s"enum ${enumQualifiedName(sym)}")
      case Some(TypeConstructor.Struct(sym, _)) => Some(s"struct ${structQualifiedName(sym)}")
      case _ => None
    }
    title match {
      case Some(t) =>
        sb.append(s"<span title='${esc(t)}'>")
        docType(tpe)
        sb.append("</span>")
      case None => docType(tpe)
    }
  }

  /**
    * Documents the given list of `TraitConstraint`s, `tconsts`.
    * E.g. "with Functor[m]".
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `tconsts` is empty, nothing will be generated.
    */
  private def docTraitConstraints(tconsts: List[TraitConstraint])(implicit links: Links, sb: StringBuilder): Unit = {
    docClause("with", Pretty.withClause(tconsts.sortBy(_.loc)))
  }

  /**
    * Document the name of the given trait symbol, with a link to the trait's documentation if it has
    * any, see [[Links]]. A trait of the standard library has none in the documentation of a package.
    */
  private def docTraitName(sym: Symbol.TraitSym)(implicit links: Links, sb: StringBuilder): Unit = {
    val title = s"trait ${esc(traitName(sym))}"
    links.link(sym) match {
      case Some(url) => sb.append(s"<a class='tr' href='$url' title='$title'>${esc(sym.name)}</a>")
      case None => sb.append(s"<span class='tr' title='$title'>${esc(sym.name)}</span>")
    }
  }

  /**
    * Documents the given `Derivations`s, `derives`.
    * E.g. "with ToString".
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `derives` contains no elements, nothing will be generated.
    */
  private def docDerivations(derives: Derivations)(implicit links: Links, sb: StringBuilder): Unit = {
    if (derives.traits.isEmpty) {
      return
    }

    sb.append(" <span class='clause with'><span class='kw'>with</span> ")
    docList(derives.traits.sortBy(_.loc)) { t =>
      docTraitName(t.sym)
    }
    sb.append("</span>")
  }

  /**
    * Documents the given list of `Case`s of an enum.
    *
    * Each case gets the id `case-<name>`, so it can be linked to, and its doc comment, if any,
    * is rendered below it.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docCases(cases: List[TypedAst.Case])(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append("<div class='cases'>")
    for (c <- cases.sortBy(_.loc)) {
      sb.append(s"<div class='case' id='case-${esc(c.sym.name)}'>")
      sb.append("<code>")
      docRichText(Pretty.caseDecl(c))
      sb.append("</code>")
      docDoc(c.doc)
      sb.append("</div>")
    }
    sb.append("</div>")
  }

  /**
    * Documents the given list of `StructField`s of a struct.
    *
    * Each field gets the id `field-<name>`, so it can be linked to, and its doc comment, if any,
    * is rendered below it.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * If `fields` is empty, nothing will be generated.
    */
  private def docFields(fields: List[TypedAst.StructField])(implicit links: Links, sb: StringBuilder): Unit = {
    if (fields.isEmpty) {
      return
    }

    sb.append("<div class='fields'>")
    for (f <- fields.sortBy(_.loc)) {
      sb.append(s"<div class='field' id='field-${esc(f.sym.name)}'>")
      sb.append("<code>")
      docRichText(Pretty.structField(f))
      sb.append("</code>")
      docDoc(f.doc)
      sb.append("</div>")
    }
    sb.append("</div>")
  }

  /**
    * Documents the given list of `TypeParam`s wrapped in `[]`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docTypeParams(tparams: List[TypedAst.TypeParam])(implicit links: Links, sb: StringBuilder): Unit = {
    docRichText(Pretty.tparams(tparams.sortBy(_.loc)))
  }

  /**
    * Document the given `Annotations`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docAnnotations(anns: Annotations)(implicit sb: StringBuilder): Unit = {
    val visible = anns.annotations.filter(isPublicAnnotation)
    if (visible.isEmpty) {
      return
    }

    sb.append("<code class='annotations'>")
    for (a <- visible) {
      sb.append(s"<span class='annotation'>${esc(a.toString)}</span> ")
    }
    sb.append("</code>")
  }

  /**
    * Returns `true` if `ann` is meaningful to a caller of the API and should be documented.
    *
    * Annotations that only describe compiler-internal bookkeeping (e.g. lowering targets or
    * test-framework wiring) are hidden.
    */
  private def isPublicAnnotation(ann: Annotation): Boolean = ann match {
    case Annotation.Deprecated(_) => true
    case Annotation.Experimental(_) => true
    case Annotation.Parallel(_) => true
    case Annotation.ParallelWhenPure(_) => true
    case Annotation.Lazy(_) => true
    case Annotation.LazyWhenPure(_) => true
    case Annotation.Terminates(_) => true
    case Annotation.DefaultHandler(_) => true
    case Annotation.Inline(_) => true
    case Annotation.DontInline(_) => true
    case Annotation.TailRecursive(_) => true
    case Annotation.Unhandleable(_) => true

    case Annotation.CompileTest(_) => false
    case Annotation.LoweringTargetChannel(_) => false
    case Annotation.LoweringTargetDatalog(_) => false
    case Annotation.MaxEffVars(_, _) => false
    case Annotation.NoSubEff(_) => false
    case Annotation.Skip(_) => false
    case Annotation.Test(_) => false
    case Annotation.Unused(_) => false
    case Annotation.Error(_, _) => false
  }

  /**
    * Appends a 'copy link' button the the given `StringBuilder`.
    * This creates a link to the given ID on the current URL.
    *
    * The button is marked by a section sign rather than an inlined SVG icon. There is one of these
    * buttons per documented element, so an inlined icon would dominate the size of the page.
    */
  private def docLink(id: String)(implicit sb: StringBuilder): Unit = {
    sb.append(s"<a href='#${escUrl(id)}' class='copy-link'>&sect;</a> ")
  }

  /**
    * Document the given `SourceLocation`, `loc`, in the form of a link, if it has one.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docSourceLocation(loc: SourceLocation)(implicit sb: StringBuilder): Unit = {
    createLink(loc).foreach(link => sb.append(s"<a class='source' href='$link'>Source</a>"))
  }

  /**
    * Document the right hand actions.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    *
    * @param linkId An optional ID in the document, that the 'copy link' button will refer to.
    *               If `None`, the button will not be included.
    * @param loc    The source location that the 'source' button will refer to.
    */
  private def docActions(linkId: Option[String], loc: SourceLocation)(implicit sb: StringBuilder): Unit = {
    sb.append("<span class='actions'>")
    linkId.foreach(docLink)
    docSourceLocation(loc)
    sb.append("</span>")
  }

  /**
    * Documents the default handler of an effect, `handler`, if it has one, as a
    * "Default Handler" subsection that links to the definition.
    *
    * A default handler is public and declared in the companion module of its effect,
    * so the link points at the definition on the effect's own page.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docDefaultHandler(handler: Option[Symbol.DefnSym])(implicit sb: StringBuilder): Unit = {
    handler.foreach { sym =>
      val page = moduleFileName(Symbol.mkModuleSym(sym.namespace))
      sb.append("<section class='subsection default-handler'>")
      sb.append("<h2>Default Handler</h2>")
      sb.append(s"<div><code><a href='${escUrl(page)}#def-${escUrl(sym.name)}'>${esc(sym.name)}</a></code></div>")
      sb.append("</section>")
    }
  }

  /**
    * Document the the given `doc`, while parsing any markdown.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docDoc(doc: Doc)(implicit sb: StringBuilder): Unit = {
    renderDoc(doc, "doc")
  }

  /**
    * Renders a module-level [[Doc]] using the `mod-doc` CSS class.
    *
    * Module-level documentation uses its own class so it can carry distinct
    * typography from item-level docs (e.g. larger font, different family).
    */
  private def modDoc(doc: Doc)(implicit sb: StringBuilder): Unit = {
    renderDoc(doc, "mod-doc")
  }

  /**
    * Renders the README of the package, the Markdown `text`, using the `readme` CSS class.
    *
    * Its headings are moved one level down, so that the `h1` of the page stays the only one.
    */
  private def docReadme(text: String)(implicit sb: StringBuilder): Unit = {
    renderMarkdown(text, "readme", headingOffset = 1)
  }

  private def renderDoc(doc: Doc, cls: String)(implicit sb: StringBuilder): Unit = {
    renderMarkdown(doc.text, cls, headingOffset = 0)
  }

  private def renderMarkdown(text: String, cls: String, headingOffset: Int)(implicit sb: StringBuilder): Unit = {
    if (text.isBlank) {
      return
    }

    val extensions = java.util.List.of(TablesExtension.create())
    val parser = Parser.builder().extensions(extensions).build()
    val node = parser.parse(text)
    if (headingOffset > 0) {
      node.accept(new AbstractVisitor {
        override def visit(heading: Heading): Unit = {
          heading.setLevel(Math.min(heading.getLevel + headingOffset, 6))
          visitChildren(heading)
        }
      })
    }
    val renderer = HtmlRenderer.builder()
      .extensions(extensions)
      .escapeHtml(true)
      .attributeProviderFactory(_ => TableCellAlignment)
      .build()
    val html = renderer.render(node)

    sb.append(s"<div class='$cls'>")
    sb.append(html)
    sb.append("</div>")
  }

  /**
    * Returns the first paragraph of the given `doc`, as plain text (i.e. any markdown syntax is
    * not rendered, only stripped of its surrounding paragraph/line structure), collapsed onto a
    * single line.
    *
    * This is intended for use in short summaries, mirroring how e.g. rustdoc and Javadoc derive
    * a summary from a doc comment.
    *
    * If `doc` is empty, the empty string is returned.
    */
  private def summaryText(doc: Doc): String = {
    val text = doc.text
    if (text.isBlank) {
      return ""
    }

    // Markdown paragraphs are separated by a blank line; only the first paragraph is relevant.
    val firstParagraph = text.split("\r?\n\\s*\r?\n", 2).head

    // Collapse the paragraph's (possibly soft-wrapped) lines into a single line.
    firstParagraph.linesIterator.map(_.trim).filter(_.nonEmpty).mkString(" ")
  }

  /**
    * Replaces the obsolete `align` attribute that the tables extension puts on table cells with an
    * `align-left`, `align-center`, or `align-right` class, which the stylesheet maps to `text-align`.
    */
  private object TableCellAlignment extends AttributeProvider {
    override def setAttributes(node: Node, tagName: String, attributes: java.util.Map[String, String]): Unit = node match {
      case _: TableCell =>
        val align = attributes.remove("align")
        if (align != null) {
          attributes.put("class", s"align-$align")
        }
      case _ => ()
    }
  }

  /**
    * Document the the given `Type`, `tpe`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docType(tpe: Type)(implicit links: Links, sb: StringBuilder): Unit = {
    docRichText(Pretty.tpe(tpe))
  }

  /**
    * Documents the given printed syntax `f`: a link per declaration that has a page or an anchor
    * and per built-in type that has a page, see [[Links]], and a class per token, see [[docClass]].
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docRichText(f: RichText)(implicit links: Links, sb: StringBuilder): Unit = {
    sb.append(f.html(links.link, links.builtinLink, docClass))
  }

  /**
    * Returns the CSS class of a token of the type `tpe`, if it has one: that of the source
    * highlighter, except that the case of an enum is set in italics.
    */
  private def docClass(tpe: SemanticTokenType): Option[String] = tpe match {
    case SemanticTokenType.EnumMember => Some("case-tag")
    case _ => HtmlHighlighter.cssClass(tpe)
  }

  /**
    * Document the the given `Kind`, `kind`.
    *
    * The result will be appended to the given `StringBuilder`, `sb`.
    */
  private def docKind(kind: Kind)(implicit links: Links, sb: StringBuilder): Unit = {
    docRichText(Pretty.kind(kind))
  }

  /**
    * Runs the given `docElt` on each element of `list`, separated by the string: ", " (comma + space)
    */
  private def docList[T](list: List[T])(docElt: T => Unit)(implicit sb: StringBuilder): Unit = {
    for ((e, i) <- list.zipWithIndex) {
      docElt(e)
      if (i < list.length - 1) {
        sb.append(", ")
      }
    }
  }

  /**
    * Make a copy of the static assets into the output directory.
    */
  private def writeAssets(outputDir: Path): Unit = {
    val stylesheet = readResourceString(Stylesheet) + mkIconStyles()
    writeFile("styles.css", stylesheet.getBytes, outputDir)

    val favicon = readResource(FavIcon)
    writeFile("favicon.png", favicon, outputDir)

    val script = readResource(Script)
    writeFile("index.js", script, outputDir)
  }

  /**
    * Append the icon with the given CSS class, `cls`, to the given `StringBuilder`.
    *
    * The element is empty: its artwork is applied by the stylesheet, see [[mkIconStyles]].
    */
  private def docIcon(cls: String)(implicit sb: StringBuilder): Unit = {
    sb.append(s"<span class='$cls icon'></span>")
  }

  /**
    * Returns the CSS rules that give each icon of [[IconClasses]] its artwork, as a mask.
    *
    * The icons are put in the stylesheet, rather than inlined into the HTML, since each page would
    * otherwise carry a copy of every icon it uses. Masking, rather than embedding the SVG as an
    * image, keeps the icons able to inherit the `color` of their parent.
    *
    * The attribution comments of each icon are stripped, since they carry no meaning in the output.
    * They are kept in the SVG files themselves, along with `icons/LICENSE.md`.
    */
  private def mkIconStyles(): String = {
    val rules = IconClasses.map {
      case (cls, name) =>
        val svg = readResourceString(s"$Icons/$name.svg")
        val stripped = CommentPattern.matcher(svg).replaceAll("").trim
        s".$cls.icon { --icon: url(\"data:image/svg+xml,${escDataUri(stripped)}\") }"
    }
    rules.mkString("\n", "\n", "\n")
  }

  /**
    * Write the documentation output string into the output directory with the given `name`.
    */
  private def writeDocFile(name: String, output: String, outputDir: Path): Unit = {
    writeFile(s"$name", output.getBytes, outputDir)
  }

  /**
    * Write the file to the output directory with the given file name.
    */
  private def writeFile(name: String, output: Array[Byte], outputDir: Path): Unit = {
    val path = outputDir.resolve(name)
    try {
      Files.createDirectories(outputDir)
      Files.write(path, output)
    } catch {
      case ex: IOException => throw new RuntimeException(s"Unable to write to path '$path'.", ex)
    }
  }

  /**
    * Reads the given resource as an array of bytes.
    *
    * @param path The path of the resource, relative to the resources folder.
    */
  private def readResource(path: String): Array[Byte] = {
    val is = LocalResource.getInputStream(path)
    LazyList.continually(is.read).takeWhile(_ != -1).map(_.toByte).toArray
  }

  /**
    * Reads the given resource as a string.
    *
    * @param path The path of the resource, relative to the resources folder.
    */
  private def readResourceString(path: String): String = LocalResource.get(path)

  /**
    * Create a raw link to the given `SourceLocation`, if it has one.
    *
    * The link is to the lines of `loc` on the page of its source, see [[HtmlHighlighter]].
    *
    * The URL is already escaped.
    */
  private def createLink(loc: SourceLocation): Option[String] = HtmlHighlighter.link(loc)

  /**
    * Escape any HTML in the string.
    */
  private def esc(s: String): String = xml.Utility.escape(s)

  /**
    * Transform the string into a valid URL.
    */
  private def escUrl(s: String): String = URLEncoder.encode(s, "UTF-8")

  /**
    * Escape the string for inclusion in a `data:` URI.
    *
    * Unlike in a query string, a `+` denotes itself in a `data:` URI, so spaces must be escaped.
    */
  private def escDataUri(s: String): String = escUrl(s).replace("+", "%20")

  /**
    * An item is a unit that is typically output to its own HTML file.
    */
  sealed trait Item {
    /** The shortest name of the item, e.g. 'StdOut' */
    def name: String

    /** The fully qualified name of the item, e.g. 'System.StdOut' */
    def qualifiedName: String

    /** The file name of the item, e.g. 'System.StdOut.html' */
    def fileName: String
  }

  /**
    * A representation of a module that's easier to work with while generating documentation.
    *
    * The `instances` are those of the built-in type that the module is the module of, e.g. of
    * `Int32` for the module `Int32`. Every other module has none.
    */
  case class Module(sym: Symbol.ModuleSym,
                    doc: Doc,
                    instances: List[TypedAst.Instance],
                    parent: Option[Symbol.ModuleSym],
                    submodules: List[Module],
                    traits: List[Trait],
                    effects: List[Effect],
                    enums: List[Enum],
                    structs: List[Struct],
                    typeAliases: List[TypedAst.TypeAlias],
                    defs: List[TypedAst.Def]) extends Item {
    override def name: String = moduleName(this.sym)

    override def qualifiedName: String = moduleQualifiedName(this.sym)

    override def fileName: String = moduleFileName(this.sym)
  }

  /**
    * A representation of a trait that's easier to work with while generating documentation.
    *
    * The `subTraits` are the traits that extend the trait directly, documented or not.
    */
  case class Trait(decl: TypedAst.Trait,
                   signatures: List[TypedAst.Sig],
                   defs: List[TypedAst.Sig],
                   instances: List[TypedAst.Instance],
                   subTraits: List[Symbol.TraitSym],
                   parent: Symbol.ModuleSym,
                   companionMod: Option[Module]) extends Item {
    override def name: String = traitName(this.decl.sym)

    override def qualifiedName: String = traitQualifiedName(this.decl.sym)

    override def fileName: String = traitFileName(this.decl.sym)
  }

  /**
    * A representation of an effect that's easier to work with while generating documentation.
    */
  case class Effect(decl: TypedAst.Effect,
                    defaultHandler: Option[Symbol.DefnSym],
                    parent: Symbol.ModuleSym,
                    companionMod: Option[Module]) extends Item {
    override def name: String = effectName(this.decl.sym)

    override def qualifiedName: String = effectQualifiedName(this.decl.sym)

    override def fileName: String = effectFileName(this.decl.sym)
  }

  /**
    * A representation of an enum that's easier to work with while generating documentation.
    */
  case class Enum(decl: TypedAst.Enum,
                  instances: List[TypedAst.Instance],
                  parent: Symbol.ModuleSym,
                  companionMod: Option[Module]) extends Item {
    override def name: String = enumName(this.decl.sym)

    override def qualifiedName: String = enumQualifiedName(this.decl.sym)

    override def fileName: String = enumFileName(this.decl.sym)
  }

  /**
    * A representation of a struct that's easier to work with while generating documentation.
    */
  case class Struct(decl: TypedAst.Struct,
                    instances: List[TypedAst.Instance],
                    parent: Symbol.ModuleSym,
                    companionMod: Option[Module]) extends Item {
    override def name: String = structName(this.decl.sym)

    override def qualifiedName: String = structQualifiedName(this.decl.sym)

    override def fileName: String = structFileName(this.decl.sym)
  }
}
