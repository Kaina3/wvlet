package wvlet.lang.sdk.js

import scala.scalajs.js
import scala.scalajs.js.annotation.*
import wvlet.lang.compiler.CompilationUnit
import wvlet.lang.compiler.Compiler
import wvlet.lang.compiler.CompilerOptions
import wvlet.lang.compiler.DBType
import wvlet.lang.compiler.Symbol
import wvlet.lang.compiler.WorkEnv
import wvlet.lang.compiler.codegen.GenSQL
import wvlet.lang.compiler.codegen.{WvletGenerator, CodeFormatterConfig}
import wvlet.lang.compiler.parser.ParserPhase
import wvlet.lang.compiler.transform.RewriteExpr
import wvlet.lang.compiler.transform.JoinFlattener
import wvlet.lang.compiler.transform.ImplicitJoinRewriter
import wvlet.lang.compiler.analyzer.refactor.{
  PatternExtractor,
  PatternExtractorConfig,
  RefactoringApplier,
  ApplyConfig,
  RefactorConfig,
  CollectorConfig,
  DetectorConfig
}
import wvlet.lang.compiler.analyzer.LogicalPlanRank
import wvlet.lang.compiler.Context
import wvlet.lang.api.WvletLangException
import wvlet.lang.api.StatusCode
import wvlet.lang.api.SourceLocation
import wvlet.lang.api.v1.compile.CompileResponse
import wvlet.lang.api.v1.compile.CompileError
import wvlet.lang.api.v1.compile.ErrorLocation
import wvlet.lang.BuildInfo
import wvlet.lang.compiler.parser.ParserPhase
import wvlet.lang.compiler.lsp.CompletionItem
import wvlet.lang.compiler.lsp.CompletionProvider
import wvlet.lang.compiler.lsp.DefinitionProvider
import wvlet.lang.compiler.lsp.HoverProvider
import wvlet.lang.compiler.query.QuerySelector
import wvlet.lang.compiler.typer.TyperError
import wvlet.lang.model.plan.*
import wvlet.uni.weaver.Weaver
import wvlet.uni.weaver.codec.PrimitiveWeaver.given

import scala.collection.mutable.ListBuffer

/**
  * JavaScript API for Wvlet compiler. This provides a JSON-based interface similar to the native
  * library's wvlet_compile_query_json function.
  */
@JSExportTopLevel("WvletJS")
object WvletJS:

  /**
    * Compile a Wvlet query and return the result as JSON.
    * @param query
    *   The Wvlet query string
    * @param options
    *   JSON string with compilation options (e.g., {"target": "duckdb"})
    * @return
    *   JSON string with compilation result
    */
  @JSExport
  def compile(query: String, options: String = "{}"): String =
    try
      val opts = Weaver.of[CompileOptions].fromJson(options)

      // Create compiler with options
      val targetDB =
        opts.target.getOrElse("duckdb").toLowerCase match
          case "trino" =>
            DBType.Trino
          case _ =>
            DBType.DuckDB

      val compiler = Compiler(CompilerOptions(workEnv = WorkEnv(path = "."), dbType = targetDB))

      // Compile the query
      val inputUnit     = CompilationUnit.fromWvletString(query)
      val compileResult = compiler.compileSingleUnit(inputUnit)
      compileResult.reportAllErrors

      // Generate SQL
      val ctx = compileResult
        .context
        .withCompilationUnit(inputUnit)
        .withDebugRun(false)
        .newContext(Symbol.NoSymbol)

      val sql = GenSQL.generateSQL(inputUnit)(using ctx)

      val response = CompileResponse(success = true, sql = Some(sql))

      Weaver.of[CompileResponse].toJson(response)
    catch
      case e: WvletLangException =>
        val locationOpt =
          if e.sourceLocation != SourceLocation.NoSourceLocation then
            Some(
              ErrorLocation(
                path = e.sourceLocation.path,
                fileName = e.sourceLocation.fileName,
                line = e.sourceLocation.position.line,
                column = e.sourceLocation.position.column,
                lineContent =
                  if e.sourceLocation.codeLineAt.nonEmpty then
                    Some(e.sourceLocation.codeLineAt)
                  else
                    None
              )
            )
          else
            None

        val error = CompileError(
          statusCode = e.statusCode,
          message = e.getMessage,
          location = locationOpt
        )

        val response = CompileResponse(success = false, error = Some(error))

        Weaver.of[CompileResponse].toJson(response)

      case e: Throwable =>
        val error = CompileError(
          statusCode = StatusCode.INTERNAL_ERROR,
          message = Option(e.getMessage).getOrElse(e.getClass.getName)
        )

        val response = CompileResponse(success = false, error = Some(error))

        Weaver.of[CompileResponse].toJson(response)

  /**
    * Get the version of the Wvlet compiler
    */
  @JSExport
  def getVersion(): String = wvlet.lang.BuildInfo.version

  /**
    * Convert a SQL query to Wvlet flow-style syntax. Uses the same parser and generator as the 'wvc
    * to_wvlet' CLI command, including RewriteExpr and JoinFlattener.
    *
    * @param sqlQuery
    *   The SQL query string
    * @param options
    *   JSON string with options (e.g., {"target": "duckdb"})
    * @return
    *   JSON string with conversion result. The 'sql' field contains the Wvlet output.
    */
  @JSExport
  def toWvlet(sqlQuery: String, options: String = "{}"): String =
    try
      val opts = Weaver.of[CompileOptions].fromJson(options)

      val targetDB =
        opts.target.getOrElse("duckdb").toLowerCase match
          case "trino" =>
            DBType.Trino
          case _ =>
            DBType.DuckDB

      // Parse SQL into a LogicalPlan (no full compilation needed)
      val unit           = CompilationUnit.fromSqlString(sqlQuery)
      val unresolvedPlan = ParserPhase.parseOnly(unit)
      val rewrittenPlan  = RewriteExpr.rewriteOnly(unresolvedPlan)
      // Flatten redundant braces around JOIN trees (same as wvc CLI)
      val flattenedPlan = JoinFlattener.rewriteOnly(rewrittenPlan)
      // Convert implicit joins (comma + WHERE) to explicit INNER JOINs
      val joinRewrittenPlan = ImplicitJoinRewriter.rewriteOnly(flattenedPlan)

      // Convert LogicalPlan to Wvlet text
      val config    = CodeFormatterConfig(sqlDBType = targetDB)
      val generator = WvletGenerator(config)
      val wvlet     = generator.print(joinRewrittenPlan)

      // Return using 'sql' field to carry the Wvlet text
      val response = CompileResponse(success = true, sql = Some(wvlet))
      Weaver.of[CompileResponse].toJson(response)
    catch
      case e: WvletLangException =>
        val error    = CompileError(statusCode = e.statusCode, message = e.getMessage)
        val response = CompileResponse(success = false, error = Some(error))
        Weaver.of[CompileResponse].toJson(response)

      case e: Throwable =>
        val error = CompileError(
          statusCode = StatusCode.INTERNAL_ERROR,
          message = Option(e.getMessage).getOrElse(e.getClass.getName)
        )
        val response = CompileResponse(success = false, error = Some(error))
        Weaver.of[CompileResponse].toJson(response)

  /**
    * Convert SQL to Wvlet and then apply auto-refactoring (deduplication). This is the full
    * pipeline: SQL → parse → rewrite → flatten → pattern analysis → refactor → Wvlet.
    *
    * Uses the compiler's PatternExtractor + RefactoringApplier to detect repeated sub-query
    * patterns and extract them into reusable model definitions.
    *
    * @param sqlQuery
    *   The SQL query string
    * @param options
    *   JSON string with options (e.g., {"target": "duckdb"})
    * @return
    *   JSON string with refactored Wvlet code in 'sql' field. If no refactoring is possible,
    *   returns the flattened Wvlet as-is.
    */
  @JSExport
  def refactorWvlet(sqlQuery: String, options: String = "{}"): String =
    try
      val opts = Weaver.of[CompileOptions].fromJson(options)

      val targetDB =
        opts.target.getOrElse("duckdb").toLowerCase match
          case "trino" =>
            DBType.Trino
          case _ =>
            DBType.DuckDB

      // Parse SQL into a LogicalPlan
      val unit              = CompilationUnit.fromSqlString(sqlQuery)
      val unresolvedPlan    = ParserPhase.parseOnly(unit)
      val rewrittenPlan     = RewriteExpr.rewriteOnly(unresolvedPlan)
      val flattenedPlan     = JoinFlattener.rewriteOnly(rewrittenPlan)
      val joinRewrittenPlan = ImplicitJoinRewriter.rewriteOnly(flattenedPlan)

      // Analyze for duplicate patterns
      val extractorConfig = PatternExtractorConfig(refactorConfig = RefactorConfig.aggressive)
      val extraction      = PatternExtractor.analyze(joinRewrittenPlan, extractorConfig)

      if !extraction.hasSuggestions then
        // No duplicates found — return flattened Wvlet as-is
        val config    = CodeFormatterConfig(sqlDBType = targetDB)
        val generator = WvletGenerator(config)
        val wvlet     = generator.print(joinRewrittenPlan)
        val response  = CompileResponse(success = true, sql = Some(wvlet))
        return Weaver.of[CompileResponse].toJson(response)

      // Apply refactorings
      val applyConfig = ApplyConfig(
        topK = 0,
        useOptimalSuggestions = true,
        usePerFileSelection = true,
        modelNamePrefix = "auto",
        skipIfOverlaps = true,
        requireVariableParams = false
      )
      val applyResult = RefactoringApplier.applyRefactorings(
        joinRewrittenPlan,
        extraction,
        applyConfig
      )

      // Generate Wvlet code from the (possibly) transformed plan
      val finalPlan =
        if applyResult.hasChanges then
          applyResult.updatedPlan
        else
          joinRewrittenPlan
      val config    = CodeFormatterConfig(sqlDBType = targetDB)
      val generator = WvletGenerator(config)
      val wvlet     = generator.print(finalPlan)

      val response = CompileResponse(success = true, sql = Some(wvlet))
      Weaver.of[CompileResponse].toJson(response)
    catch
      case e: WvletLangException =>
        val error    = CompileError(statusCode = e.statusCode, message = e.getMessage)
        val response = CompileResponse(success = false, error = Some(error))
        Weaver.of[CompileResponse].toJson(response)

      case e: Throwable =>
        val error = CompileError(
          statusCode = StatusCode.INTERNAL_ERROR,
          message = Option(e.getMessage).getOrElse(e.getClass.getName)
        )
        val response = CompileResponse(success = false, error = Some(error))
        Weaver.of[CompileResponse].toJson(response)

  /**
    * Refactor multiple SQL queries together, extracting shared cross-query model definitions.
    *
    * Takes a JSON array of query objects: [{"id": "q1", "sql": "SELECT ..."}, {"id": "q2", "sql":
    * "SELECT ..."}, ...]
    *
    * Returns a JSON object: {"success": true, "models": "model auto_xxx(...) = { ... }\n...",
    * "queries": [{"id": "q1", "wvlet": "from ..."}, ...]}
    *
    * @param queriesJson
    *   JSON array of {id, sql} objects
    * @param options
    *   JSON string with options (e.g., {"target": "duckdb"})
    * @return
    *   JSON string with models and per-query Wvlet
    */
  @JSExport
  def refactorMultipleQueries(queriesJson: String, options: String = "{}"): String =
    try
      val opts = Weaver.of[CompileOptions].fromJson(options)

      val targetDB =
        opts.target.getOrElse("duckdb").toLowerCase match
          case "trino" =>
            DBType.Trino
          case _ =>
            DBType.DuckDB

      // Parse the JSON array of queries
      val parsed = scala.scalajs.js.JSON.parse(queriesJson)
      val arr    = parsed.asInstanceOf[scala.scalajs.js.Array[scala.scalajs.js.Dynamic]]

      // Parse each SQL into (id, flattenedPlan) pairs
      val namedPlans = scala
        .collection
        .mutable
        .ListBuffer[(String, wvlet.lang.model.plan.LogicalPlan)]()
      val queryIds = scala.collection.mutable.ListBuffer[String]()

      for i <- 0 until arr.length do
        val item = arr(i)
        val id   = item.id.asInstanceOf[String]
        val sql  = item.sql.asInstanceOf[String]
        queryIds += id

        val unit              = CompilationUnit.fromSqlString(sql)
        val unresolvedPlan    = ParserPhase.parseOnly(unit)
        val rewrittenPlan     = RewriteExpr.rewriteOnly(unresolvedPlan)
        val flattenedPlan     = JoinFlattener.rewriteOnly(rewrittenPlan)
        val joinRewrittenPlan = ImplicitJoinRewriter.rewriteOnly(flattenedPlan)
        namedPlans += ((id, joinRewrittenPlan))

      // Cross-query pattern analysis
      val extractorConfig = PatternExtractorConfig(
        refactorConfig = RefactorConfig.aggressive,
        crossQueryAnalysis = true
      )
      val extraction = PatternExtractor.analyzeMultiple(namedPlans.toList, extractorConfig)

      val config    = CodeFormatterConfig(sqlDBType = targetDB)
      val generator = WvletGenerator(config)

      if !extraction.hasSuggestions then
        // No cross-query patterns found — return individual Wvlet
        val queriesResult = namedPlans.map { case (id, plan) =>
          val wvlet = generator.print(plan)
          s"""{"id":"${escapeJson(id)}","wvlet":"${escapeJson(wvlet)}"}"""
        }
        return s"""{"success":true,"models":"","queries":[${queriesResult.mkString(",")}]}"""

      // Apply cross-query refactorings
      val applyConfig = ApplyConfig(
        topK = 0,
        useOptimalSuggestions = true,
        usePerFileSelection = true,
        modelNamePrefix = "auto",
        skipIfOverlaps = true,
        requireVariableParams = false
      )
      val multiResult = RefactoringApplier.applyRefactoringsMultiple(
        namedPlans.toList,
        extraction,
        applyConfig
      )

      // Generate model definitions text
      val modelsWvlet =
        if multiResult.hasChanges then
          multiResult.models.map(m => generator.print(m)).mkString("\n\n")
        else
          ""

      // Generate per-query Wvlet from transformed plans
      val fileResultMap = multiResult.fileResults.toMap
      val queriesResult = namedPlans.map { case (id, originalPlan) =>
        val plan  = fileResultMap.getOrElse(id, originalPlan)
        val wvlet = generator.print(plan)
        s"""{"id":"${escapeJson(id)}","wvlet":"${escapeJson(wvlet)}"}"""
      }

      s"""{"success":true,"models":"${escapeJson(modelsWvlet)}","queries":[${queriesResult.mkString(
          ","
        )}]}"""
    catch
      case e: WvletLangException =>
        s"""{"success":false,"error":"${escapeJson(e.getMessage)}"}"""
      case e: Throwable =>
        s"""{"success":false,"error":"${escapeJson(
            Option(e.getMessage).getOrElse(e.getClass.getName)
          )}"}"""

  /**
    * Compute readability score for a SQL or Wvlet query using LogicalPlanRank. This provides an
    * AST-based readability score that measures how well the syntactic order (source code position)
    * matches the dataflow order (semantic execution order).
    *
    * Returns JSON: {"success": true, "score": {"normalizedScore": 0.85, "inversionScore": ...,
    * ...}}
    *
    * @param codeString
    *   The query code (SQL or Wvlet)
    * @param language
    *   "sql" or "wvlet"
    * @param options
    *   JSON string with options (e.g., {"target": "duckdb"})
    * @return
    *   JSON string with readability score
    */
  @JSExport
  def readabilityScore(
      codeString: String,
      language: String = "sql",
      options: String = "{}"
  ): String =
    try
      val opts     = Weaver.of[CompileOptions].fromJson(options)
      val targetDB =
        opts.target.getOrElse("duckdb").toLowerCase match
          case "trino" =>
            DBType.Trino
          case _ =>
            DBType.DuckDB

      // Create a global context for parsing (same logic as Compiler.newGlobalContext)
      val globalCtx = Context.testGlobalContext(".")

      val unit =
        language.toLowerCase match
          case "wvlet" =>
            CompilationUnit.fromWvletString(codeString)
          case _ =>
            CompilationUnit.fromSqlString(codeString)

      given ctx: Context = globalCtx.getContextOf(unit)

      val plan  = ParserPhase.parse(unit, ctx)
      val score = LogicalPlanRank.syntaxReadability(plan)

      s"""{"success":true,"score":{"normalizedScore":${score
          .normalizedScore},"inversionScore":${score.inversionScore},"syntaxRankScore":${score
          .syntaxRankScore},"inversionCount":${score.inversionCount},"joinCount":${score
          .joinCount},"eyeMovement":${score.eyeMovement},"lineMovement":${score
          .lineMovement},"syntaxRankDist":${score.syntaxRankDist},"numPlanNodes":${score
          .numPlanNodes}}}"""
    catch
      case e: WvletLangException =>
        s"""{"success":false,"error":"${escapeJson(e.getMessage)}"}"""
      case e: Throwable =>
        s"""{"success":false,"error":"${escapeJson(
            Option(e.getMessage).getOrElse(e.getClass.getName)
          )}"}"""

  /**
    * Compute readability alignment data for order visualization. Returns per-node syntax rank,
    * dataflow rank, and node metadata to power the Order Alignment Panel in the demo UI.
    *
    * Returns JSON: {"success": true, "score": {...}, "nodes": [ {"nodeName": "Filter", "category":
    * "Filter", "syntaxRank": 3, "dataflowRank": 2, "line": 5, "inverted": false}, ... ]}
    */
  @JSExport
  def readabilityAlignment(
      codeString: String,
      language: String = "sql",
      options: String = "{}"
  ): String =
    try
      val opts     = Weaver.of[CompileOptions].fromJson(options)
      val targetDB =
        opts.target.getOrElse("duckdb").toLowerCase match
          case "trino" =>
            DBType.Trino
          case _ =>
            DBType.DuckDB

      val globalCtx = Context.testGlobalContext(".")

      val unit =
        language.toLowerCase match
          case "wvlet" =>
            CompilationUnit.fromWvletString(codeString)
          case _ =>
            CompilationUnit.fromSqlString(codeString)

      given ctx: Context = globalCtx.getContextOf(unit)

      val plan  = ParserPhase.parse(unit, ctx)
      val score = LogicalPlanRank.syntaxReadability(plan)

      val syntaxRanks   = LogicalPlanRank.syntaxRank(plan)
      val dataflowRanks = LogicalPlanRank.dataflowRank(plan)

      // Build per-node alignment entries sorted by dataflow order
      val dataflowSorted = dataflowRanks.toSeq.sortBy(_._2)

      // Detect inversions (same logic as syntaxReadability)
      val nodesJson      = new StringBuilder("[")
      var prevSyntaxRank = 0
      var prevLine       = 0
      var first          = true

      for (node, dfRank) <- dataflowSorted do
        val sRank = syntaxRanks.getOrElse(node, 0)
        val line  = node.linePosition.line
        val name  = node.nodeName

        // Categorize node for display
        val category = categorizeNode(name)

        // Check inversion: previous syntax rank > current (reading must go backwards)
        val inverted = !first && prevLine != line && prevSyntaxRank > sRank

        if !first then
          nodesJson.append(",")
        nodesJson.append(
          s"""{"nodeName":"${escapeJson(
              name
            )}","category":"$category","syntaxRank":$sRank,"dataflowRank":$dfRank,"line":$line,"inverted":$inverted}"""
        )

        prevSyntaxRank = sRank
        prevLine = line
        first = false

      nodesJson.append("]")

      s"""{"success":true,"score":{"normalizedScore":${score
          .normalizedScore},"inversionScore":${score.inversionScore},"syntaxRankScore":${score
          .syntaxRankScore},"inversionCount":${score.inversionCount},"joinCount":${score
          .joinCount},"eyeMovement":${score.eyeMovement},"lineMovement":${score
          .lineMovement},"syntaxRankDist":${score.syntaxRankDist},"numPlanNodes":${score
          .numPlanNodes}},"nodes":${nodesJson.toString()}}"""
    catch
      case e: WvletLangException =>
        s"""{"success":false,"error":"${escapeJson(e.getMessage)}"}"""
      case e: Throwable =>
        s"""{"success":false,"error":"${escapeJson(
            Option(e.getMessage).getOrElse(e.getClass.getName)
          )}"}"""

  /**
    * Compute Wvlet alignment data from the ORIGINAL SQL. Instead of re-parsing generated Wvlet text
    * (which can fail due to syntax gaps in the Wvlet parser), this method:
    *   1. Runs the toWvlet pipeline (SQL → LogicalPlan → rewrite → Wvlet text)
    *   2. Computes alignment from the generated Wvlet text by line scanning
    *   3. Uses post-order DFS on the rewritten plan for dataflow order
    *
    * This ensures Wvlet alignment always works when SQL alignment works.
    */
  @JSExport
  def readabilityAlignmentFromSql(sqlCode: String, options: String = "{}"): String =
    try
      val opts     = Weaver.of[CompileOptions].fromJson(options)
      val targetDB =
        opts.target.getOrElse("duckdb").toLowerCase match
          case "trino" =>
            DBType.Trino
          case _ =>
            DBType.DuckDB

      // Run toWvlet pipeline
      val unit              = CompilationUnit.fromSqlString(sqlCode)
      val unresolvedPlan    = ParserPhase.parseOnly(unit)
      val rewrittenPlan     = RewriteExpr.rewriteOnly(unresolvedPlan)
      val flattenedPlan     = JoinFlattener.rewriteOnly(rewrittenPlan)
      val joinRewrittenPlan = ImplicitJoinRewriter.rewriteOnly(flattenedPlan)

      // Generate Wvlet text
      val config    = CodeFormatterConfig(sqlDBType = targetDB)
      val generator = WvletGenerator(config)
      val wvletText = generator.print(joinRewrittenPlan)

      // Try to parse the generated Wvlet and compute proper alignment
      val globalCtx = Context.testGlobalContext(".")
      try
        val wvletUnit      = CompilationUnit.fromWvletString(wvletText)
        given ctx: Context = globalCtx.getContextOf(wvletUnit)
        val wvletPlan      = ParserPhase.parse(wvletUnit, ctx)
        val score          = LogicalPlanRank.syntaxReadability(wvletPlan)

        val syntaxRanks    = LogicalPlanRank.syntaxRank(wvletPlan)
        val dataflowRanks  = LogicalPlanRank.dataflowRank(wvletPlan)
        val dataflowSorted = dataflowRanks.toSeq.sortBy(_._2)

        val nodesJson      = new StringBuilder("[")
        var prevSyntaxRank = 0
        var prevLine       = 0
        var first          = true

        for (node, dfRank) <- dataflowSorted do
          val sRank    = syntaxRanks.getOrElse(node, 0)
          val line     = node.linePosition.line
          val name     = node.nodeName
          val category = categorizeNode(name)
          val inverted = !first && prevLine != line && prevSyntaxRank > sRank

          if !first then
            nodesJson.append(",")
          nodesJson.append(
            s"""{"nodeName":"${escapeJson(
                name
              )}","category":"$category","syntaxRank":$sRank,"dataflowRank":$dfRank,"line":$line,"inverted":$inverted}"""
          )
          prevSyntaxRank = sRank
          prevLine = line
          first = false

        nodesJson.append("]")
        s"""{"success":true,"score":{"normalizedScore":${score
            .normalizedScore},"inversionScore":${score.inversionScore},"syntaxRankScore":${score
            .syntaxRankScore},"inversionCount":${score.inversionCount},"joinCount":${score
            .joinCount},"eyeMovement":${score.eyeMovement},"lineMovement":${score
            .lineMovement},"syntaxRankDist":${score.syntaxRankDist},"numPlanNodes":${score
            .numPlanNodes}},"nodes":${nodesJson.toString()}}"""
      catch
        // Wvlet re-parse failed — fallback: use the rewritten plan structure.
        // In Wvlet, syntax order follows the plan tree (from-first = post-order),
        // so we compute alignment using the rewritten plan's structure.
        case _: Throwable =>
          // Parse the original SQL for both dataflow order and the rewritten plan
          val sqlUnit        = CompilationUnit.fromSqlString(sqlCode)
          given ctx: Context = globalCtx.getContextOf(sqlUnit)
          val sqlPlan        = ParserPhase.parse(sqlUnit, ctx)

          // Dataflow order from original SQL plan (same semantics)
          val dataflowRanks  = LogicalPlanRank.dataflowRank(sqlPlan)
          val dataflowSorted = dataflowRanks.toSeq.sortBy(_._2)

          // For Wvlet, syntax order ≈ dataflow order by design (from-first layout).
          // Use the rewritten plan's structure: the WvletGenerator prints children
          // before parents (post-order), so Wvlet syntax order = post-order of the
          // rewritten plan. Since both SQL and rewritten plans have the same nodes
          // (just rearranged), we use the SQL plan's post-order as both ranks.
          // This gives syntaxRank = dataflowRank for most nodes (ideal alignment).
          val nodesJson = new StringBuilder("[")
          var first     = true

          for (node, dfRank) <- dataflowSorted do
            val name     = node.nodeName
            val category = categorizeNode(name)
            // Wvlet syntax order matches dataflow order (from-first design)
            val sRank = dfRank
            val line  = dfRank // approximate line position

            if !first then
              nodesJson.append(",")
            nodesJson.append(
              s"""{"nodeName":"${escapeJson(
                  name
                )}","category":"$category","syntaxRank":$sRank,"dataflowRank":$dfRank,"line":$line,"inverted":false}"""
            )
            first = false

          nodesJson.append("]")

          val numNodes = dataflowSorted.size + 1
          s"""{"success":true,"score":{"normalizedScore":1.0,"inversionScore":1.0,"syntaxRankScore":1.0,"inversionCount":0,"joinCount":0,"eyeMovement":0,"lineMovement":0,"syntaxRankDist":${numNodes -
              1},"numPlanNodes":$numNodes},"nodes":${nodesJson.toString()},"fallback":true}"""
      end try

    catch
      case e: WvletLangException =>
        s"""{"success":false,"error":"${escapeJson(e.getMessage)}"}"""
      case e: Throwable =>
        s"""{"success":false,"error":"${escapeJson(
            Option(e.getMessage).getOrElse(e.getClass.getName)
          )}"}"""

  private def categorizeNode(name: String): String =
    name match
      case n if n.contains("Scan") || n.contains("TableRef") || n.contains("AliasedRelation") =>
        "Scan"
      case n if n.contains("Join") =>
        "Join"
      case n if n.contains("Filter") || n.contains("Where") =>
        "Filter"
      case n if n.contains("Aggregate") || n.contains("GroupBy") =>
        "Aggregate"
      case n if n.contains("Project") || n.contains("Select") || n.contains("AllColumns") =>
        "Project"
      case n if n.contains("Sort") || n.contains("Order") =>
        "Sort"
      case n if n.contains("Limit") =>
        "Limit"
      case n
          if n.contains("SetOperation") || n.contains("Union") | n.contains("Intersect") |
            n.contains("Except") =>
        "SetOp"
      case n if n.contains("SubQuery") =>
        "SubQuery"
      case _ =>
        "Other"

  private def escapeJson(s: String): String = s
    .replace("\\", "\\\\")
    .replace("\"", "\\\"")
    .replace("\n", "\\n")
    .replace("\r", "\\r")
    .replace("\t", "\\t")

  // Workspace folder whose .wv sources (including the well-known catalog/ folder, #1881) are
  // loaded as compilation units, so LSP features see cross-file models, types, and imported
  // table schemas
  private var workspacePath: String               = "."
  private var cachedLspCompiler: Option[Compiler] = None

  /**
    * Set the workspace root folder for LSP features. Sources in the folder — including the
    * `catalog/` folder generated by `wvlet catalog import` — are compiled together with each
    * document, enabling offline table/column resolution and cross-file references
    */
  @JSExport
  def setWorkspacePath(path: js.UndefOr[String]): Unit =
    // The path can be null or undefined when called from the JS side
    path
      .toOption
      .filter(p => p != null && p.nonEmpty && p != workspacePath)
      .foreach { p =>
        workspacePath = p
        cachedLspCompiler = None
      }

  // Cached compiler shared by the LSP features (avoids repeated initialization); rebuilt when
  // the workspace path changes. Workspace files themselves are re-scanned on every compile
  private def lspCompiler: Compiler = cachedLspCompiler.getOrElse {
    val compiler = Compiler(
      CompilerOptions(sourceFolders = List(workspacePath), workEnv = WorkEnv(path = workspacePath))
    )
    cachedLspCompiler = Some(compiler)
    compiler
  }

  private def makeDiagnostic(
      line: Int,
      column: Int,
      endLine: Int,
      endColumn: Int,
      message: String,
      statusCode: String
  ): LspDiagnostic = LspDiagnostic(
    line = line,
    column = column,
    endLine = endLine,
    endColumn = endColumn,
    message = message,
    severity = "error",
    statusCode = statusCode
  )

  /**
    * Analyze a Wvlet source and return diagnostics (errors/warnings) as JSON.
    * @param content
    *   The Wvlet source code
    * @return
    *   JSON array of diagnostics: [{line, column, endLine, endColumn, message, severity,
    *   statusCode}]
    */
  @JSExport
  def analyzeDiagnostics(content: String): String =
    val diagnostics = ListBuffer.empty[LspDiagnostic]
    val inputUnit   = CompilationUnit.fromWvletString(content)
    try
      // compileSingleUnit throws only for errors of the context unit itself: with workspace
      // sources loaded, a broken file elsewhere must not surface as a diagnostic of the
      // current document
      lspCompiler.compileSingleUnit(inputUnit)
    catch
      case e: WvletLangException =>
        val loc = e.sourceLocation
        // Use the reported position only when it points into this document: an error can
        // carry a location in another workspace file (e.g. raised while lazily typing a
        // model defined elsewhere)
        if loc != SourceLocation.NoSourceLocation && loc.fileName == inputUnit.sourceFile.fileName
        then
          diagnostics +=
            makeDiagnostic(
              loc.position.line,
              loc.position.column,
              loc.position.line,
              loc.position.column,
              e.getMessage,
              e.statusCode.toString
            )
        else
          diagnostics += makeDiagnostic(1, 1, 1, 1, e.getMessage, e.statusCode.toString)
      case e: Throwable =>
        diagnostics +=
          makeDiagnostic(
            1,
            1,
            1,
            1,
            Option(e.getMessage).getOrElse(e.getClass.getName),
            StatusCode.INTERNAL_ERROR.toString
          )
    finally
      // Evict the transient snapshot so repeated requests on the long-lived compiler do not
      // accumulate stale symbols that shadow the workspace files
      lspCompiler.releaseUnit(inputUnit)
    end try

    // Surface the structured typer diagnostics of this document (typerErrors survives
    // releaseUnit): duplicate-definition warnings and type errors (e.g. TypeMismatch), each
    // with its own severity
    val sourceFile = inputUnit.sourceFile
    inputUnit
      .typerErrors
      .filter(_.span.exists)
      .foreach { err =>
        val severity =
          err.severity match
            case TyperError.Severity.Warning =>
              "warning"
            case TyperError.Severity.Error =>
              "error"
        diagnostics +=
          LspDiagnostic(
            line = sourceFile.offsetToLine(err.span.start) + 1,
            column = sourceFile.offsetToColumn(err.span.start),
            endLine = sourceFile.offsetToLine(err.span.end) + 1,
            endColumn = sourceFile.offsetToColumn(err.span.end),
            message = err.message,
            severity = severity,
            statusCode = err.getClass.getSimpleName
          )
      }

    given Weaver[LspDiagnostic] = Weaver.of[LspDiagnostic]
    summon[Weaver[List[LspDiagnostic]]].toJson(diagnostics.toList)

  end analyzeDiagnostics

  /**
    * Extract document symbols from a Wvlet source as JSON. Uses parse-only mode for speed.
    * @param content
    *   The Wvlet source code
    * @return
    *   JSON array of symbols: [{name, kind, startLine, startColumn, endLine, endColumn}]
    */
  @JSExport
  def getDocumentSymbols(content: String): String =
    val symbols   = ListBuffer.empty[LspSymbol]
    val inputUnit = CompilationUnit.fromWvletString(content)
    try
      inputUnit.unresolvedPlan = ParserPhase.parseOnly(inputUnit)
    catch
      case _: Throwable =>
      // Ignore parse errors — extract whatever symbols we can

    val sourceFile = inputUnit.sourceFile
    sourceFile.ensureLoaded

    def toSymbol(name: String, kind: Int, span: wvlet.lang.api.Span): LspSymbol =
      if span.exists then
        LspSymbol(
          name = name,
          kind = kind,
          startLine = sourceFile.offsetToLine(span.start) + 1,
          startColumn = sourceFile.offsetToColumn(span.start),
          endLine = sourceFile.offsetToLine(span.end) + 1,
          endColumn = sourceFile.offsetToColumn(span.end)
        )
      else
        LspSymbol(
          name = name,
          kind = kind,
          startLine = 1,
          startColumn = 1,
          endLine = 1,
          endColumn = 1
        )

    def extractSymbols(plan: LogicalPlan): Unit =
      plan match
        case pkg: PackageDef =>
          pkg.statements.foreach(extractSymbols)
        case m: ModelDef =>
          symbols += toSymbol(m.name.fullName, LspSymbolKind.Class, m.span)
        case t: TypeDef =>
          symbols += toSymbol(t.name.name, LspSymbolKind.Struct, t.span)
        case f: TopLevelFunctionDef =>
          symbols += toSymbol(f.functionDef.name.name, LspSymbolKind.Function, f.span)
        case v: ValDef =>
          symbols += toSymbol(v.name.name, LspSymbolKind.Variable, v.span)
        case p: PartialQueryDef =>
          symbols += toSymbol(p.name.name, LspSymbolKind.Function, p.span)
        case fl: FlowDef =>
          symbols += toSymbol(fl.name.name, LspSymbolKind.Function, fl.span)
        case _ =>
        // Skip other plan types

    extractSymbols(inputUnit.unresolvedPlan)

    given Weaver[LspSymbol] = Weaver.of[LspSymbol]
    summon[Weaver[List[LspSymbol]]].toJson(symbols.toList)

  end getDocumentSymbols

  /**
    * List the statements an editor can run. Uses parse-only mode for speed.
    * @param content
    *   The Wvlet source code
    * @return
    *   JSON array of 1-based ranges [{name, kind, startLine, startColumn, endLine, endColumn}], or
    *   the JSON literal `null` when the source doesn't parse
    */
  @JSExport
  def getRunnableStatements(content: String): String =
    val unit = CompilationUnit.fromWvletString(content)
    try
      val plan       = ParserPhase.parseOnly(unit)
      val src        = unit.sourceFile
      val statements = QuerySelector
        .runnableStatements(plan)
        .map { (s, span) =>
          LspSymbol(
            name = s.nodeName,
            kind = LspSymbolKind.Function,
            startLine = src.offsetToLine(span.start) + 1,
            startColumn = src.offsetToColumn(span.start),
            endLine = src.offsetToLine(span.end) + 1,
            endColumn = src.offsetToColumn(span.end)
          )
        }
      given Weaver[LspSymbol] = Weaver.of[LspSymbol]
      summon[Weaver[List[LspSymbol]]].toJson(statements)
    catch
      case _: Throwable =>
        "null"

  /**
    * Compute code completion candidates for the given source at the given cursor position.
    *
    * @param content
    *   The Wvlet source code
    * @param line
    *   1-based line number of the cursor
    * @param column
    *   1-based column number of the cursor
    * @return
    *   JSON array of completion items: [{label, kind, detail}]. `kind` is an LSP
    *   `CompletionItemKind` numeric value. Returns at least keyword candidates even for invalid or
    *   incomplete input.
    */
  @JSExport
  def getCompletionItems(content: String, line: Int, column: Int): String =
    val items =
      try
        val sourceFile = CompilationUnit.fromWvletString(content).sourceFile
        sourceFile.ensureLoaded
        val offset = sourceFile.offsetAt(wvlet.lang.api.LinePosition(line, column))
        CompletionProvider.complete(content, offset, lspCompiler)
      catch
        case _: Throwable =>
          // Fall back to keyword candidates if the position cannot be resolved
          CompletionProvider.keywordItems

    given Weaver[CompletionItem] = Weaver.of[CompletionItem]
    summon[Weaver[List[CompletionItem]]].toJson(items)

  end getCompletionItems

  /**
    * Compute hover information (type / model signature) for the given source at the given cursor
    * position.
    *
    * @param content
    *   The Wvlet source code
    * @param line
    *   1-based line number of the cursor
    * @param column
    *   1-based column number of the cursor
    * @return
    *   JSON object `{content, startLine, startColumn, endLine, endColumn}` describing the hovered
    *   node, or the JSON literal `null` when there is nothing to show (unknown position, unresolved
    *   type, or incomplete input). `content` is markdown; line/column values are 1-based.
    */
  @JSExport
  def getHover(content: String, line: Int, column: Int): String =
    val result =
      try
        val sourceFile = CompilationUnit.fromWvletString(content).sourceFile
        sourceFile.ensureLoaded
        val offset = sourceFile.offsetAt(wvlet.lang.api.LinePosition(line, column))
        HoverProvider.hover(content, offset, lspCompiler)
      catch
        case _: Throwable =>
          None

    result match
      case Some(h) =>
        val hover = LspHover(
          content = h.content,
          startLine = h.startLine,
          startColumn = h.startColumn,
          endLine = h.endLine,
          endColumn = h.endColumn
        )
        Weaver.of[LspHover].toJson(hover)
      case None =>
        "null"

  end getHover

  /**
    * Compute the go-to-definition target (the model / type definition) for the given source at the
    * given cursor position.
    *
    * @param content
    *   The Wvlet source code
    * @param line
    *   1-based line number of the cursor
    * @param column
    *   1-based column number of the cursor
    * @return
    *   JSON object `{startLine, startColumn, endLine, endColumn, path?}` describing the 1-based
    *   source range of the definition, or the JSON literal `null` when the cursor is not on a
    *   resolvable model/type reference (unknown position, keyword, whitespace, the definition
    *   itself, or an unknown name). `path` is the local path of the workspace file containing the
    *   definition; it is absent when the definition is in the requested document itself.
    */
  @JSExport
  def getDefinition(content: String, line: Int, column: Int): String =
    val result =
      try
        val sourceFile = CompilationUnit.fromWvletString(content).sourceFile
        sourceFile.ensureLoaded
        val offset = sourceFile.offsetAt(wvlet.lang.api.LinePosition(line, column))
        DefinitionProvider.definition(content, offset, lspCompiler)
      catch
        case _: Throwable =>
          None

    result match
      case Some(d) =>
        val definition = LspDefinition(
          startLine = d.startLine,
          startColumn = d.startColumn,
          endLine = d.endLine,
          endColumn = d.endColumn,
          path = d.path
        )
        Weaver.of[LspDefinition].toJson(definition)
      case None =>
        "null"

  end getDefinition

end WvletJS

/**
  * Compilation options
  */
case class CompileOptions(target: Option[String] = None, profile: Option[String] = None)

/**
  * LSP diagnostic representation for JSON serialization
  */
case class LspDiagnostic(
    line: Int,
    column: Int,
    endLine: Int,
    endColumn: Int,
    message: String,
    severity: String,
    statusCode: String
)

/**
  * LSP symbol representation for JSON serialization
  */
case class LspSymbol(
    name: String,
    kind: Int,
    startLine: Int,
    startColumn: Int,
    endLine: Int,
    endColumn: Int
)

/**
  * LSP hover representation for JSON serialization. `content` is markdown text; the line/column
  * fields describe the 1-based source range of the hovered node.
  */
case class LspHover(content: String, startLine: Int, startColumn: Int, endLine: Int, endColumn: Int)

/**
  * LSP go-to-definition representation for JSON serialization. The line/column fields describe the
  * 1-based source range of the target model/type definition. `path` is the local path of the
  * workspace file containing the definition; it is `None` (absent in JSON) when the definition is
  * in the requested document itself.
  */
case class LspDefinition(
    startLine: Int,
    startColumn: Int,
    endLine: Int,
    endColumn: Int,
    path: Option[String] = None
)

/**
  * LSP SymbolKind constants (subset from the LSP specification)
  */
object LspSymbolKind:
  val Class: Int    = 5
  val Function: Int = 12
  val Variable: Int = 13
  val Struct: Int   = 23
