/*
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package wvlet.lang.compiler.analyzer.refactor

import wvlet.lang.api.Span.NoSpan
import wvlet.lang.model.DataType
import wvlet.lang.model.plan.*
import wvlet.lang.model.expr.*
import wvlet.uni.log.LogSupport

import scala.collection.mutable
import java.util.concurrent.atomic.AtomicInteger

/**
  * What a parameter abstracts
  */
enum ParameterKind:
  /** A literal value (number, string, date, boolean, ...) */
  case Literal

  /** A list of literal values whose length may differ across instances (e.g. `x IN (...)`) */
  case LiteralList

  /** A column or other identifier */
  case Identifier

  /** A table name */
  case Table

  /** A whole expression whose structure differs across instances */
  case Expression

/**
  * Represents an extracted parameter from Anti-Unification
  *
  * @param id
  *   Unique parameter identifier (e.g., "$P1"). The pattern refers to it by [[name]] ("P1").
  * @param inferredType
  *   Inferred data type of the parameter
  * @param values
  *   The actual values from each instance ([[ParamValue]] for values extracted from the plans)
  * @param positions
  *   Descriptions of where this parameter appears in the pattern
  * @param kind
  *   What the parameter abstracts
  * @param usages
  *   How the parameter is used at each position, e.g. "eq", "lt", "between_lower", "in", "like",
  *   "limit". Useful for deciding how to materialize the pattern (equality vs. range parameters).
  */
case class ExtractedParameter(
    id: String,
    inferredType: DataType,
    values: List[Any],
    positions: List[String],
    kind: ParameterKind = ParameterKind.Literal,
    usages: List[String] = Nil
):
  /** The name used to refer to this parameter in the pattern and in generated models */
  def name: String = id.stripPrefix("$")

  /**
    * Number of distinct values
    */
  def distinctValueCount: Int = values.distinct.size

  /**
    * Whether all values are the same (no parameterization needed)
    */
  def isConstant: Boolean = distinctValueCount == 1

  /**
    * Whether values are string literals
    */
  def isStringType: Boolean = inferredType == DataType.StringType

  /**
    * Whether values are numeric
    */
  def isNumericType: Boolean =
    inferredType == DataType.IntType || inferredType == DataType.LongType ||
      inferredType == DataType.DoubleType

  /** Whether the parameter only abstracts data values (not names or structure) */
  def isValueParameter: Boolean = kind == ParameterKind.Literal || kind == ParameterKind.LiteralList

end ExtractedParameter

/**
  * Represents a substitution for a single instance
  *
  * @param instanceId
  *   Index of the instance in the original list
  * @param bindings
  *   Map from parameter ID to actual value
  * @param sourceId
  *   Optional source identifier
  */
case class Substitution(
    instanceId: Int,
    bindings: Map[String, Any],
    sourceId: Option[String] = None
)

/**
  * Result of Anti-Unification
  *
  * @param pattern
  *   The generalized pattern. Parameters are referred to by plain identifiers named
  *   [[ExtractedParameter.name]] (e.g. `P1`), which is how Wvlet model bodies refer to model
  *   arguments.
  * @param parameters
  *   List of extracted parameters
  * @param substitutions
  *   Substitutions for each original instance
  */
case class AntiUnifyResult(
    pattern: LogicalPlan,
    parameters: List[ExtractedParameter],
    substitutions: List[Substitution]
):
  /**
    * Number of original instances unified
    */
  def instanceCount: Int = substitutions.size

  /**
    * Total number of parameters extracted
    */
  def parameterCount: Int = parameters.size

  /**
    * Parameters that actually vary across instances
    */
  def variableParameters: List[ExtractedParameter] = parameters.filterNot(_.isConstant)

  /**
    * Check if the pattern is useful (has varying parameters)
    */
  def isUseful: Boolean = variableParameters.nonEmpty

  /** Whether every parameter abstracts only data values (a candidate for a parameterized MV) */
  def isValueOnly: Boolean = parameters.forall(_.isValueParameter)

  /**
    * Whether the pattern can be emitted as a Wvlet model with one argument per parameter. A list
    * parameter (IN lists of different lengths) cannot be passed as a single model argument.
    */
  def isModelExpressible: Boolean = parameters.forall(_.kind != ParameterKind.LiteralList)

  /**
    * Parameter bindings of an instance, keyed by parameter name (e.g. "P1")
    */
  def bindingsByName(instanceId: Int): Map[String, Any] = substitutions
    .lift(instanceId)
    .map(_.bindings.map((k, v) => k.stripPrefix("$") -> v))
    .getOrElse(Map.empty)

  /**
    * Summary string
    */
  def summary: String =
    s"""AntiUnifyResult:
       |  Instances: $instanceCount
       |  Parameters: $parameterCount (${variableParameters.size} variable)
       |  Parameters: ${parameters
        .map(p => s"${p.id}: ${p.inferredType} [${p.kind}; ${p.usages.distinct.mkString(",")}]")
        .mkString(", ")}
       |""".stripMargin

end AntiUnifyResult

/**
  * Configuration of anti-unification
  *
  * @param allowIdentifierParameters
  *   Abstract differing column names (and other identifiers) into parameters
  * @param allowTableParameters
  *   Abstract differing table names into parameters
  * @param allowExpressionParameters
  *   Abstract structurally different expressions into a single parameter
  * @param allowListParameters
  *   Abstract IN lists of different lengths into a single list parameter
  * @param verify
  *   Check that substituting each instance's bindings into the pattern reproduces the instance
  * @param hashConfig
  *   Structural hash used to align operands of commutative operators. Use the same configuration as
  *   the one used for grouping.
  */
case class AntiUnifyConfig(
    allowIdentifierParameters: Boolean = true,
    allowTableParameters: Boolean = true,
    allowExpressionParameters: Boolean = true,
    allowListParameters: Boolean = false,
    verify: Boolean = true,
    hashConfig: HashConfig = HashConfig.default
)

object AntiUnifyConfig:
  /** For refactoring: any difference may become a model argument */
  val default: AntiUnifyConfig = AntiUnifyConfig()

  /**
    * For materialized-view candidates: only data values (literals and lists of literals) become
    * parameters. Patterns whose table names, column names or expression structure differ are not
    * unified, because such patterns cannot be answered from one materialized result.
    */
  val valueOnly: AntiUnifyConfig = AntiUnifyConfig(
    allowIdentifierParameters = false,
    allowTableParameters = false,
    allowExpressionParameters = false,
    allowListParameters = true,
    hashConfig = HashConfig.valueOnly
  )

/**
  * A unified partition of a group of plans: the indexes of the plans (in the input list) and their
  * anti-unification result. `result.substitutions(i)` corresponds to `indexes(i)`.
  */
case class UnifiedPartition(indexes: List[Int], result: AntiUnifyResult)

/**
  * Exception thrown when Anti-Unification is not possible
  */
class CannotUnifyException(message: String) extends Exception(message)

/**
  * Anti-Unification (Least General Generalization) for LogicalPlan trees.
  *
  * Given multiple structurally similar trees, extracts the common pattern and identifies differing
  * parts as parameters. A pair of positions that always hold the same values across all instances
  * share one parameter, as in the least general generalization.
  */
object AntiUnifier extends LogSupport:

  private val paramCounter = new AtomicInteger(0)

  /**
    * Reset parameter counter (for testing)
    */
  def resetCounter(): Unit = paramCounter.set(0)

  /**
    * Anti-unify a group of duplicate plans
    *
    * @param group
    *   A DuplicateGroup containing structurally similar plans
    * @return
    *   AntiUnifyResult if successful
    */
  def unify(group: DuplicateGroup): Option[AntiUnifyResult] = unify(
    group.plans,
    group.subtrees.flatMap(_.sourceId)
  )

  def unify(group: DuplicateGroup, config: AntiUnifyConfig): Option[AntiUnifyResult] = unify(
    group.plans,
    group.subtrees.flatMap(_.sourceId),
    config
  )

  /**
    * Anti-unify a list of LogicalPlans
    *
    * @param plans
    *   List of structurally similar plans
    * @param sourceIds
    *   Optional source identifiers for each plan
    * @return
    *   AntiUnifyResult if successful
    */
  def unify(
      plans: List[LogicalPlan],
      sourceIds: List[String] = Nil,
      config: AntiUnifyConfig = AntiUnifyConfig.default
  ): Option[AntiUnifyResult] = unifyOrError(plans, sourceIds, config).toOption

  /**
    * Anti-unify a list of LogicalPlans, returning the reason on failure
    */
  def unifyOrError(
      plans: List[LogicalPlan],
      sourceIds: List[String] = Nil,
      config: AntiUnifyConfig = AntiUnifyConfig.default
  ): Either[String, AntiUnifyResult] =
    if plans.size < 2 then
      return Left("Cannot unify fewer than 2 plans")

    try
      val context                     = new UnificationContext(plans.size, sourceIds, config)
      val pattern                     = unifyPlans(plans, context, atRoot = true)
      val (parameters, substitutions) = context.build()
      val result                      = AntiUnifyResult(pattern, parameters, substitutions)
      if config.verify then
        verify(result, plans) match
          case Some(error) =>
            debug(s"Anti-unification verification failed: ${error}")
            Left(error)
          case None =>
            Right(result)
      else
        Right(result)
    catch
      case e: CannotUnifyException =>
        debug(s"Cannot unify: ${e.getMessage}")
        Left(e.getMessage)

  /**
    * Split plans into partitions that can each be anti-unified, and unify each partition.
    *
    * Plans are first partitioned by their exact shape (canonical text with literal values masked,
    * and identifiers/tables masked only when they may become parameters). Partitions with fewer
    * than `minSize` plans are dropped. Useful when a structural-hash group mixes plans that cannot
    * be generalized together (or on hash collisions).
    */
  def unifyPartitioned(
      plans: List[LogicalPlan],
      sourceIds: List[String] = Nil,
      config: AntiUnifyConfig = AntiUnifyConfig.valueOnly,
      minSize: Int = 2
  ): List[UnifiedPartition] =
    val indexed = plans.zipWithIndex
    val parts   = indexed
      .groupBy { case (p, _) =>
        shapeKey(p, config)
      }
      .values
      .filter(_.size >= minSize)
      .toList
      .sortBy(-_.size)

    parts.flatMap { part =>
      val idx  = part.map(_._2).sorted
      val ps   = idx.map(plans(_))
      val sids =
        if sourceIds.size == plans.size then
          idx.map(sourceIds(_))
        else
          Nil
      unify(ps, sids, config).map(r => UnifiedPartition(idx, r))
    }

  /**
    * Shape of a plan for partitioning: the canonical text with differences that may become
    * parameters masked.
    */
  def shapeKey(plan: LogicalPlan, config: AntiUnifyConfig = AntiUnifyConfig.valueOnly): String =
    def isLiteralList(l: List[Expression]): Boolean = l.forall(_.isInstanceOf[Literal])
    PlanCanonicalizer.masked(
      plan,
      {
        case _: Literal =>
          "?lit"
        case i: In if config.allowListParameters && isLiteralList(i.list) =>
          s"In(${PlanCanonicalizer.key(i.a)},?list)"
        case i: NotIn if config.allowListParameters && isLiteralList(i.list) =>
          s"NotIn(${PlanCanonicalizer.key(i.a)},?list)"
        case _: QualifiedName if config.allowIdentifierParameters =>
          "?id"
      }
    )

  /**
    * Check that substituting each instance's bindings into the pattern reproduces the instance.
    *
    * @return
    *   None if all instances are reproduced, otherwise a description of the first mismatch
    */
  def verify(result: AntiUnifyResult, plans: List[LogicalPlan]): Option[String] = plans
    .zipWithIndex
    .collectFirst {
      Function.unlift { case (plan, i) =>
        val expected = PlanCanonicalizer.key(stripRootWrappers(plan))
        val actual   = PlanCanonicalizer.canon(
          stripRootWrappers(result.pattern),
          result.bindingsByName(i)
        )
        if expected == actual then
          None
        else
          Some(s"Pattern does not reproduce instance ${i}")
      }
    }

  /**
    * Remove occurrence-local wrappers at the root (alias and query wrapper). Model generation
    * strips them as well.
    */
  private def stripRootWrappers(p: LogicalPlan): LogicalPlan =
    p match
      case a: AliasedRelation =>
        stripRootWrappers(a.child)
      case q: Query =>
        stripRootWrappers(q.child)
      case other =>
        other

  /**
    * Context for tracking parameters and substitutions during unification
    */
  private class UnificationContext(
      instanceCount: Int,
      sourceIds: List[String],
      val config: AntiUnifyConfig
  ):
    private val parameters = mutable.ListBuffer[ExtractedParameter]()
    // (kind, value keys) -> parameter index, to share a parameter between positions that always
    // hold the same values (least general generalization)
    private val parameterIndex = mutable.Map.empty[(ParameterKind, List[Any]), Int]

    private val bindingsBuilders = (0 until instanceCount)
      .map(_ => mutable.Map.empty[String, Any])
      .toArray

    /**
      * Create (or reuse) a parameter for the given values and return a reference to it
      */
    def parameter(
        values: List[Any],
        position: String,
        kind: ParameterKind,
        usage: String
    ): UnquotedIdentifier =
      val key = (kind, values)
      val id  =
        parameterIndex.get(key) match
          case Some(idx) =>
            val p = parameters(idx)
            parameters(idx) = p.copy(
              positions = p.positions :+ position,
              usages = p.usages :+ usage
            )
            p.id
          case None =>
            val paramId = s"$$P${paramCounter.incrementAndGet()}"
            parameters +=
              ExtractedParameter(
                id = paramId,
                inferredType = inferType(values),
                values = values,
                positions = List(position),
                kind = kind,
                usages = List(usage)
              )
            parameterIndex(key) = parameters.size - 1
            values
              .zipWithIndex
              .foreach { case (value, idx) =>
                bindingsBuilders(idx)(paramId) = value
              }
            paramId
      UnquotedIdentifier(id.stripPrefix("$"), NoSpan)

    end parameter

    def build(): (List[ExtractedParameter], List[Substitution]) =
      val subs = (0 until instanceCount).map { idx =>
        val sourceId =
          if idx < sourceIds.size then
            Some(sourceIds(idx))
          else
            None
        Substitution(idx, bindingsBuilders(idx).toMap, sourceId)
      }
      (parameters.toList, subs.toList)

  end UnificationContext

  private def key(x: Any): String = PlanCanonicalizer.key(x)

  private def allEqual(xs: List[Any]): Boolean = xs.map(key).distinct.size == 1

  /**
    * Unify a list of LogicalPlans
    */
  private def unifyPlans(
      plans: List[LogicalPlan],
      ctx: UnificationContext,
      atRoot: Boolean = false
  ): LogicalPlan =
    // Check all plans have the same type
    val nodeTypes = plans.map(_.getClass).distinct
    if nodeTypes.size != 1 then
      throw new CannotUnifyException(
        s"Different node types: ${nodeTypes.map(_.getSimpleName).mkString(", ")}"
      )

    plans.head match
      // === Unary relations ===
      case _: Filter =>
        val filters     = plans.map(_.asInstanceOf[Filter])
        val children    = unifyRelations(filters.map(_.child), ctx)
        val filterExprs = filters.map(_.filterExpr)
        val filterExpr  = unifyExprs(filterExprs, ctx, "filter_expr")
        Filter(children, filterExpr, NoSpan)

      case _: Project =>
        val projects = plans.map(_.asInstanceOf[Project])
        val children = unifyRelations(projects.map(_.child), ctx)
        val items    = unifySelectItems(projects.map(_.selectItems), ctx)
        Project(children, items, NoSpan)

      case _: GroupBy =>
        val groupBys = plans.map(_.asInstanceOf[GroupBy])
        val children = unifyRelations(groupBys.map(_.child), ctx)
        val keys     = unifyGroupingKeys(groupBys.map(_.groupingKeys), ctx)
        GroupBy(children, keys, NoSpan)

      case _: Agg =>
        val aggs     = plans.map(_.asInstanceOf[Agg])
        val children = unifyRelations(aggs.map(_.child), ctx)
        val keys     = unifySelectItems(aggs.map(_.keys), ctx)
        val aggExprs = unifySelectItems(aggs.map(_.aggExprs), ctx)
        Agg(children, keys, aggExprs, NoSpan)

      case _: Sort =>
        val sorts    = plans.map(_.asInstanceOf[Sort])
        val children = unifyRelations(sorts.map(_.child), ctx)
        val orderBy  = unifySortItems(sorts.map(_.orderBy), ctx)
        Sort(children, orderBy, NoSpan)

      case _: Limit =>
        val limits     = plans.map(_.asInstanceOf[Limit])
        val children   = unifyRelations(limits.map(_.child), ctx)
        val limitExprs = limits.map(_.limit)
        if allEqual(limitExprs) then
          Limit(children, limitExprs.head, NoSpan)
        else
          // A limit given by a model argument is an UnresolvedLimit, folded into Limit on expansion
          val ref = ctx.parameter(
            limitExprs.map(ParamValue(_)),
            "limit",
            ParameterKind.Literal,
            "limit"
          )
          UnresolvedLimit(children, ref, NoSpan)

      case _: Distinct =>
        val distincts = plans.map(_.asInstanceOf[Distinct])
        val children  = unifyProjections(distincts.map(_.child), ctx)
        Distinct(children, NoSpan)

      case _: Dedup =>
        val dedups   = plans.map(_.asInstanceOf[Dedup])
        val children = unifyRelations(dedups.map(_.child), ctx)
        Dedup(children, NoSpan)

      case _: Query =>
        val queries  = plans.map(_.asInstanceOf[Query])
        val children = unifyPlans(queries.map(_.child), ctx, atRoot).asInstanceOf[Relation]
        Query(children, NoSpan)

      case _: AliasedRelation =>
        val aliased = plans.map(_.asInstanceOf[AliasedRelation])
        // An alias inside the pattern is referred to by column references (e.g. o.amount), so it
        // must be the same in all instances. The root alias is occurrence-local and is dropped
        // when the pattern becomes a model.
        if !atRoot && !allEqual(aliased.map(a => (a.alias, a.columnNames))) then
          throw new CannotUnifyException(
            s"Different aliases: ${aliased.map(_.alias.fullName).distinct.mkString(", ")}"
          )
        val children = unifyPlans(aliased.map(_.child), ctx, atRoot).asInstanceOf[Relation]
        AliasedRelation(children, aliased.head.alias, aliased.head.columnNames, NoSpan)

      // === Binary relations ===
      case _: Join =>
        val joins = plans.map(_.asInstanceOf[Join])
        // Check join types are the same
        val joinTypes = joins.map(_.joinType).distinct
        if joinTypes.size != 1 then
          throw new CannotUnifyException(s"Different join types: ${joinTypes.mkString(", ")}")
        if joins.map(_.asof).distinct.size != 1 then
          throw new CannotUnifyException("Different asof join flags")
        val left  = unifyRelations(joins.map(_.left), ctx)
        val right = unifyRelations(joins.map(_.right), ctx)
        val cond  = unifyJoinCriteria(joins.map(_.cond), ctx)
        Join(joinTypes.head, left, right, cond, joins.head.asof, NoSpan)

      case _: Union =>
        val unions = plans.map(_.asInstanceOf[Union])
        requireSame(unions.map(_.isDistinct), "union distinct flags")
        val left  = unifyRelations(unions.map(_.left), ctx)
        val right = unifyRelations(unions.map(_.right), ctx)
        Union(left, right, unions.head.isDistinct, NoSpan)

      case _: Intersect =>
        val intersects = plans.map(_.asInstanceOf[Intersect])
        requireSame(intersects.map(_.isDistinct), "intersect distinct flags")
        val left  = unifyRelations(intersects.map(_.left), ctx)
        val right = unifyRelations(intersects.map(_.right), ctx)
        Intersect(left, right, intersects.head.isDistinct, NoSpan)

      case _: Except =>
        val excepts = plans.map(_.asInstanceOf[Except])
        requireSame(excepts.map(_.isDistinct), "except distinct flags")
        val left  = unifyRelations(excepts.map(_.left), ctx)
        val right = unifyRelations(excepts.map(_.right), ctx)
        Except(left, right, excepts.head.isDistinct, NoSpan)

      case _: Concat =>
        val concats = plans.map(_.asInstanceOf[Concat])
        val left    = unifyRelations(concats.map(_.left), ctx)
        val right   = unifyRelations(concats.map(_.right), ctx)
        Concat(left, right, NoSpan)

      // === Write operations ===
      case _: AppendTo =>
        val appends  = plans.map(_.asInstanceOf[AppendTo])
        val children = unifyRelations(appends.map(_.child), ctx)
        val targets  = appends.map(_.target)
        if allEqual(targets) then
          AppendTo(children, appends.head.target, appends.head.columns, NoSpan)
        else
          val ref = tableParameter(
            targets.map {
              case q: QualifiedName =>
                q
              case s: StringLiteral =>
                s
            },
            "append_target",
            ctx
          )
          AppendTo(children, ref, appends.head.columns, NoSpan)

      // === Leaf nodes ===
      case _: TableRef =>
        val refs = plans.map(_.asInstanceOf[TableRef])
        if allEqual(refs) then
          refs.head
        else if allEqual(refs.map(_.pin)) then
          // Different table names - create parameter
          TableRef(tableParameter(refs.map(_.name), "table_ref", ctx), NoSpan, refs.head.pin)
        else
          throw new CannotUnifyException("Different table pins")

      case _: TableScan =>
        val scans = plans.map(_.asInstanceOf[TableScan])
        if allEqual(scans) then
          scans.head
        else
          // TableScan carries resolved schema information that a parameterized name cannot keep
          throw new CannotUnifyException(
            s"Different table scans: ${scans.map(_.name.fullName).distinct.mkString(", ")}"
          )

      // === Other nodes - try to unify children recursively ===
      case other =>
        if allEqual(plans) then
          plans.head
        else
          debug(s"Unifying node type with generic handler: ${other.getClass.getSimpleName}")
          val children = plans.map(_.children)
          if children.map(_.size).distinct.size != 1 || children.head.isEmpty then
            throw new CannotUnifyException(
              s"Cannot unify ${other.getClass.getSimpleName} nodes with different contents"
            )
          // Non-child fields are taken from the first plan; verification rejects the pattern
          // if they differ across instances.
          val numChildren     = children.head.size
          val unifiedChildren = (0 until numChildren).map { i =>
            unifyPlans(children.map(_(i)), ctx)
          }
          var childIdx = 0
          plans
            .head
            .mapChildren { _ =>
              val unified = unifiedChildren(childIdx)
              childIdx += 1
              unified
            }
    end match

  end unifyPlans

  private def requireSame(values: List[Any], what: String): Unit =
    if values.distinct.size != 1 then
      throw new CannotUnifyException(s"Different ${what}")

  private def tableParameter(
      names: List[Expression],
      position: String,
      ctx: UnificationContext
  ): UnquotedIdentifier =
    if !ctx.config.allowTableParameters then
      throw new CannotUnifyException(
        s"Different tables: ${names.map(ParamValue(_)).distinct.mkString(", ")}"
      )
    ctx.parameter(names.map(ParamValue(_)), position, ParameterKind.Table, "table")

  /**
    * Unify a list of Relations (wrapper for type safety)
    */
  private def unifyRelations(relations: List[Relation], ctx: UnificationContext): Relation =
    unifyPlans(relations, ctx).asInstanceOf[Relation]

  /**
    * Unify a list of Project nodes (wrapper for Distinct)
    */
  private def unifyProjections(projects: List[Project], ctx: UnificationContext): Project =
    unifyPlans(projects, ctx).asInstanceOf[Project]

  /**
    * Unify JoinCriteria
    */
  private def unifyJoinCriteria(
      criteria: List[JoinCriteria],
      ctx: UnificationContext
  ): JoinCriteria =
    val criteriaTypes = criteria.map(_.getClass).distinct
    if criteriaTypes.size != 1 then
      throw new CannotUnifyException(
        s"Different join criteria types: ${criteriaTypes.map(_.getSimpleName).mkString(", ")}"
      )

    criteria.head match
      case _: JoinOn =>
        val joinOns = criteria.map(_.asInstanceOf[JoinOn])
        val exprs   = unifyExprs(joinOns.map(_.expr), ctx, "join_on")
        JoinOn(exprs, NoSpan)
      case _ if allEqual(criteria) =>
        criteria.head
      case other =>
        throw new CannotUnifyException(s"Different join criteria: ${other.getClass.getSimpleName}")

  /**
    * Unify grouping keys
    */
  private def unifyGroupingKeys(
      keyLists: List[List[GroupingKey]],
      ctx: UnificationContext
  ): List[GroupingKey] =
    if keyLists.isEmpty then
      return Nil
    val sizes = keyLists.map(_.size).distinct
    if sizes.size != 1 then
      throw new CannotUnifyException(s"Different grouping key counts: ${sizes.mkString(", ")}")

    keyLists
      .head
      .indices
      .map { i =>
        val keys = keyLists.map(_(i))
        keys.head match
          case k: UnresolvedGroupingKey if keys.forall(_.isInstanceOf[UnresolvedGroupingKey]) =>
            val unified = unifyExprs(keys.map(_.child), ctx, s"group_key_$i")
            UnresolvedGroupingKey(k.name, unified, NoSpan)
          case k if allEqual(keys) =>
            k
          case _ =>
            throw new CannotUnifyException("Different grouping keys")
      }
      .toList

  /**
    * Create a parameter for expressions that differ as a whole (e.g. `x = 1` vs. `x > 1`)
    */
  private def expressionParameter(
      exprs: List[Expression],
      ctx: UnificationContext,
      position: String,
      use: String
  ): Expression =
    if !ctx.config.allowExpressionParameters then
      throw new CannotUnifyException(
        s"Different expressions at ${position}: ${exprs
            .map(_.getClass.getSimpleName)
            .distinct
            .mkString(", ")}"
      )
    ctx.parameter(exprs.map(ParamValue(_)), position, ParameterKind.Expression, use)

  /**
    * Align operands of a commutative binary operator with those of the first instance. Hash
    * grouping normalizes operand order, so `a = 1` and `1 = a` can be in the same group.
    */
  private def alignOperands(
      pairs: List[(Expression, Expression)],
      ctx: UnificationContext
  ): List[(Expression, Expression)] =
    val (l0, r0)                                 = pairs.head
    def score(a: Expression, b: Expression): Int =
      if key(a) == key(b) then
        2
      else if StructuralHasher.hashExpr(a, ctx.config.hashConfig) ==
          StructuralHasher.hashExpr(b, ctx.config.hashConfig)
      then
        1
      else
        0
    pairs.head ::
      pairs
        .tail
        .map { case (l, r) =>
          val straight = score(l, l0) + score(r, r0)
          val swapped  = score(r, l0) + score(l, r0)
          if swapped > straight then
            (r, l)
          else
            (l, r)
        }

  private def unifyBinary(
      lefts: List[Expression],
      rights: List[Expression],
      ctx: UnificationContext,
      position: String,
      use: String,
      commutative: Boolean
  ): (Expression, Expression) =
    val pairs   = lefts.zip(rights)
    val aligned =
      if commutative then
        alignOperands(pairs, ctx)
      else
        pairs
    val left  = unifyExprs(aligned.map(_._1), ctx, s"${position}_left", use)
    val right = unifyExprs(aligned.map(_._2), ctx, s"${position}_right", use)
    (left, right)

  /**
    * Unify a list of Expressions
    *
    * @param use
    *   How a literal at this position is used (e.g. "eq", "lt", "between_lower"), recorded in the
    *   extracted parameter
    */
  private def unifyExprs(
      exprs: List[Expression],
      ctx: UnificationContext,
      position: String,
      use: String = "value"
  ): Expression =
    if allEqual(exprs) then
      return exprs.head

    val exprTypes = exprs.map(_.getClass).distinct
    if exprTypes.size != 1 then
      // Literals of different types (e.g. 10 and '10') are still values
      if exprs.forall(_.isInstanceOf[Literal]) then
        return ctx.parameter(exprs.map(ParamValue(_)), position, ParameterKind.Literal, use)
      // Identifiers of different syntax (e.g. x and t.x)
      if exprs.forall(_.isInstanceOf[QualifiedName]) then
        return identifierParameter(exprs, ctx, position, use)
      // Different expression types - cannot unify structurally, parameterize
      return expressionParameter(exprs, ctx, position, use)

    exprs.head match
      // === Literals ===
      case _: Literal =>
        ctx.parameter(exprs.map(ParamValue(_)), position, ParameterKind.Literal, use)

      // === Identifiers ===
      case _: QualifiedName =>
        identifierParameter(exprs, ctx, position, use)

      // === Comparison ===
      case _: Eq =>
        val eqs    = exprs.map(_.asInstanceOf[Eq])
        val (l, r) = unifyBinary(eqs.map(_.left), eqs.map(_.right), ctx, position, "eq", true)
        Eq(l, r, NoSpan)

      case _: NotEq =>
        val neqs   = exprs.map(_.asInstanceOf[NotEq])
        val (l, r) = unifyBinary(neqs.map(_.left), neqs.map(_.right), ctx, position, "neq", true)
        NotEq(l, r, NoSpan)

      case _: LessThan =>
        val lts    = exprs.map(_.asInstanceOf[LessThan])
        val (l, r) = unifyBinary(lts.map(_.left), lts.map(_.right), ctx, position, "lt", false)
        LessThan(l, r, NoSpan)

      case _: LessThanOrEq =>
        val ltes   = exprs.map(_.asInstanceOf[LessThanOrEq])
        val (l, r) = unifyBinary(ltes.map(_.left), ltes.map(_.right), ctx, position, "le", false)
        LessThanOrEq(l, r, NoSpan)

      case _: GreaterThan =>
        val gts    = exprs.map(_.asInstanceOf[GreaterThan])
        val (l, r) = unifyBinary(gts.map(_.left), gts.map(_.right), ctx, position, "gt", false)
        GreaterThan(l, r, NoSpan)

      case _: GreaterThanOrEq =>
        val gtes   = exprs.map(_.asInstanceOf[GreaterThanOrEq])
        val (l, r) = unifyBinary(gtes.map(_.left), gtes.map(_.right), ctx, position, "ge", false)
        GreaterThanOrEq(l, r, NoSpan)

      case _: Between =>
        val bs = exprs.map(_.asInstanceOf[Between])
        Between(
          unifyExprs(bs.map(_.e), ctx, s"${position}_target", use),
          unifyExprs(bs.map(_.a), ctx, s"${position}_lower", "between_lower"),
          unifyExprs(bs.map(_.b), ctx, s"${position}_upper", "between_upper"),
          NoSpan
        )

      case _: NotBetween =>
        val bs = exprs.map(_.asInstanceOf[NotBetween])
        NotBetween(
          unifyExprs(bs.map(_.e), ctx, s"${position}_target", use),
          unifyExprs(bs.map(_.a), ctx, s"${position}_lower", "not_between_lower"),
          unifyExprs(bs.map(_.b), ctx, s"${position}_upper", "not_between_upper"),
          NoSpan
        )

      case _: In =>
        val ins       = exprs.map(_.asInstanceOf[In])
        val (a, list) = unifyInList(ins.map(_.a), ins.map(_.list), ctx, position, "in")
        In(a, list, NoSpan)

      case _: NotIn =>
        val ins       = exprs.map(_.asInstanceOf[NotIn])
        val (a, list) = unifyInList(ins.map(_.a), ins.map(_.list), ctx, position, "not_in")
        NotIn(a, list, NoSpan)

      case _: Like =>
        val ls = exprs.map(_.asInstanceOf[Like])
        Like(
          unifyExprs(ls.map(_.left), ctx, s"${position}_left", use),
          unifyExprs(ls.map(_.right), ctx, s"${position}_pattern", "like"),
          unifyOptionExprs(ls.map(_.escape), ctx, s"${position}_escape"),
          NoSpan
        )

      case _: NotLike =>
        val ls = exprs.map(_.asInstanceOf[NotLike])
        NotLike(
          unifyExprs(ls.map(_.left), ctx, s"${position}_left", use),
          unifyExprs(ls.map(_.right), ctx, s"${position}_pattern", "not_like"),
          unifyOptionExprs(ls.map(_.escape), ctx, s"${position}_escape"),
          NoSpan
        )

      // === Logical ===
      case _: And =>
        val ands   = exprs.map(_.asInstanceOf[And])
        val (l, r) = unifyBinary(ands.map(_.left), ands.map(_.right), ctx, position, use, true)
        And(l, r, NoSpan)

      case _: Or =>
        val ors    = exprs.map(_.asInstanceOf[Or])
        val (l, r) = unifyBinary(ors.map(_.left), ors.map(_.right), ctx, position, use, true)
        Or(l, r, NoSpan)

      case _: ArithmeticBinaryExpr =>
        val ariths    = exprs.map(_.asInstanceOf[ArithmeticBinaryExpr])
        val exprTypes = ariths.map(_.exprType).distinct
        if exprTypes.size != 1 then
          return expressionParameter(exprs, ctx, position, use)
        val t           = exprTypes.head
        val commutative = t == BinaryExprType.Add || t == BinaryExprType.Multiply
        val (l, r)      = unifyBinary(
          ariths.map(_.left),
          ariths.map(_.right),
          ctx,
          position,
          use,
          commutative
        )
        ArithmeticBinaryExpr(t, l, r, NoSpan)

      // === Unary expressions ===
      case _: Not =>
        val nots = exprs.map(_.asInstanceOf[Not])
        Not(unifyExprs(nots.map(_.child), ctx, s"${position}_child", use), NoSpan)

      case _: IsNull =>
        val nulls = exprs.map(_.asInstanceOf[IsNull])
        IsNull(unifyExprs(nulls.map(_.child), ctx, s"${position}_child", use), NoSpan)

      case _: IsNotNull =>
        val notnulls = exprs.map(_.asInstanceOf[IsNotNull])
        IsNotNull(unifyExprs(notnulls.map(_.child), ctx, s"${position}_child", use), NoSpan)

      case _: ParenthesizedExpression =>
        val parens = exprs.map(_.asInstanceOf[ParenthesizedExpression])
        ParenthesizedExpression(
          unifyExprs(parens.map(_.child), ctx, s"${position}_child", use),
          NoSpan
        )

      case _: Cast =>
        val casts = exprs.map(_.asInstanceOf[Cast])
        if !allEqual(casts.map(c => (c.castType, c.tryCast))) then
          return expressionParameter(exprs, ctx, position, use)
        Cast(
          unifyExprs(casts.map(_.expr), ctx, s"${position}_child", use),
          casts.head.castType,
          casts.head.tryCast,
          NoSpan
        )

      case _: IfExpr =>
        val ifs = exprs.map(_.asInstanceOf[IfExpr])
        IfExpr(
          unifyExprs(ifs.map(_.cond), ctx, s"${position}_cond"),
          unifyExprs(ifs.map(_.onTrue), ctx, s"${position}_then"),
          unifyExprs(ifs.map(_.onFalse), ctx, s"${position}_else"),
          NoSpan
        )

      case _: CaseExpr =>
        val cases = exprs.map(_.asInstanceOf[CaseExpr])
        if cases.map(_.whenClauses.size).distinct.size != 1 ||
          cases.map(_.target.isDefined).distinct.size != 1 ||
          cases.map(_.elseClause.isDefined).distinct.size != 1
        then
          return expressionParameter(exprs, ctx, position, use)
        val target = unifyOptionExprs(cases.map(_.target), ctx, s"${position}_target")
        val whens  = cases
          .map(_.whenClauses)
          .transpose
          .zipWithIndex
          .map { case (ws, i) =>
            WhenClause(
              unifyExprs(ws.map(_.condition), ctx, s"${position}_when_$i"),
              unifyExprs(ws.map(_.result), ctx, s"${position}_then_$i"),
              NoSpan
            )
          }
        val elseClause = unifyOptionExprs(cases.map(_.elseClause), ctx, s"${position}_else")
        CaseExpr(target, whens, elseClause, NoSpan)

      // === Function calls ===
      case _: FunctionApply =>
        val calls = exprs.map(_.asInstanceOf[FunctionApply])
        // The function itself (name, window, filter, distinct/ordering of arguments) must match
        val signature = calls.map { c =>
          (
            c.base,
            c.window,
            c.filter,
            c.columnAliases,
            c.args.map(a => (a.name, a.isDistinct, a.orderBy, a.paramName))
          )
        }
        if !allEqual(signature) then
          return expressionParameter(exprs, ctx, position, use)
        val args = calls
          .map(_.args)
          .transpose
          .zipWithIndex
          .map { case (as, idx) =>
            val unified = unifyExprs(as.map(_.value), ctx, s"${position}_arg_$idx", use)
            as.head.copy(value = unified, span = NoSpan)
          }
        calls.head.copy(args = args, span = NoSpan)

      // === Other expressions ===
      case other =>
        // The expressions differ (checked above), but there is no structural rule for this type
        debug(s"No unification rule for expression type: ${other.getClass.getSimpleName}")
        expressionParameter(exprs, ctx, position, use)
    end match

  end unifyExprs

  private def identifierParameter(
      exprs: List[Expression],
      ctx: UnificationContext,
      position: String,
      use: String
  ): Expression =
    if !ctx.config.allowIdentifierParameters then
      throw new CannotUnifyException(
        s"Different identifiers at ${position}: ${exprs.map(ParamValue(_)).distinct.mkString(", ")}"
      )
    ctx.parameter(exprs.map(ParamValue(_)), position, ParameterKind.Identifier, use)

  /**
    * Unify `a IN (list)`. Lists of the same length are unified element-wise. Lists of literals with
    * different lengths become one list parameter if allowed.
    */
  private def unifyInList(
      targets: List[Expression],
      lists: List[List[Expression]],
      ctx: UnificationContext,
      position: String,
      use: String
  ): (Expression, List[Expression]) =
    val a = unifyExprs(targets, ctx, s"${position}_target", use)
    if lists.map(_.size).distinct.size == 1 && !(
        ctx.config.allowListParameters && lists.flatten.forall(_.isInstanceOf[Literal]) &&
          !allEqual(lists)
      )
    then
      val list = lists
        .transpose
        .zipWithIndex
        .map { case (es, i) =>
          unifyExprs(es, ctx, s"${position}_list_$i", use)
        }
      (a, list)
    else if ctx.config.allowListParameters && lists.flatten.forall(_.isInstanceOf[Literal]) then
      val ref = ctx.parameter(
        lists.map(l => ParamValue(ListExpr(l, NoSpan))),
        s"${position}_list",
        ParameterKind.LiteralList,
        s"${use}_list"
      )
      (a, List(ref))
    else
      throw new CannotUnifyException(
        s"Different IN list sizes: ${lists.map(_.size).distinct.mkString(", ")}"
      )

  end unifyInList

  /**
    * Unify optional expressions
    */
  private def unifyOptionExprs(
      exprs: List[Option[Expression]],
      ctx: UnificationContext,
      position: String
  ): Option[Expression] =
    if exprs.forall(_.isEmpty) then
      None
    else if exprs.forall(_.isDefined) then
      Some(unifyExprs(exprs.flatten, ctx, position))
    else
      throw new CannotUnifyException("Inconsistent optional expressions")

  /**
    * Unify select items (attributes)
    */
  private def unifySelectItems(
      items: List[List[Attribute]],
      ctx: UnificationContext
  ): List[Attribute] =
    val sizes = items.map(_.size).distinct
    if sizes.size != 1 then
      throw new CannotUnifyException(s"Different select item counts: ${sizes.mkString(", ")}")

    items
      .transpose
      .zipWithIndex
      .map { case (attrs, idx) =>
        unifyAttribute(attrs, ctx, s"select_$idx")
      }

  /**
    * Unify attributes
    */
  private def unifyAttribute(
      attrs: List[Attribute],
      ctx: UnificationContext,
      position: String
  ): Attribute =
    if allEqual(attrs) then
      return attrs.head
    attrs.head match
      case _: SingleColumn if attrs.forall(_.isInstanceOf[SingleColumn]) =>
        val cols = attrs.map(_.asInstanceOf[SingleColumn])
        // Output column names are visible to the consumers of the pattern
        if !allEqual(cols.map(_.nameExpr)) then
          throw new CannotUnifyException(
            s"Different output column names: ${cols
                .map(_.nameExpr.fullName)
                .distinct
                .mkString(", ")}"
          )
        val expr = unifyExprs(cols.map(_.expr), ctx, position)
        SingleColumn(cols.head.nameExpr, expr, NoSpan)
      case _: AllColumns =>
        throw new CannotUnifyException("Different * expansions")
      case _ =>
        unifyExprs(attrs, ctx, position) match
          case a: Attribute =>
            a
          case other =>
            throw new CannotUnifyException(
              s"Cannot use a parameter as a select item: ${other.getClass.getSimpleName}"
            )

  end unifyAttribute

  /**
    * Unify sort items
    */
  private def unifySortItems(items: List[List[SortItem]], ctx: UnificationContext): List[SortItem] =
    val sizes = items.map(_.size).distinct
    if sizes.size != 1 then
      throw new CannotUnifyException(s"Different sort item counts: ${sizes.mkString(", ")}")

    items
      .transpose
      .zipWithIndex
      .map { case (sortItems, idx) =>
        if !allEqual(sortItems.map(s => (s.ordering, s.nullOrdering))) then
          throw new CannotUnifyException("Different sort orderings")
        val keys = sortItems.map(_.sortKey)
        val key  = unifyExprs(keys, ctx, s"sort_key_$idx")
        SortItem(key, sortItems.head.ordering, sortItems.head.nullOrdering, NoSpan)
      }

  /**
    * Infer type from a list of values
    */
  private def inferType(values: List[Any]): DataType =
    val types = values.map {
      case ParamValue(l: Literal, _) =>
        l.dataType
      case ParamValue(ListExpr(elems, _), _) =>
        val ts =
          elems
            .collect { case l: Literal =>
              l.dataType
            }
            .distinct
        if ts.size == 1 then
          ts.head
        else
          DataType.AnyType
      case _: String =>
        DataType.StringType
      case _: Int =>
        DataType.IntType
      case _: Long =>
        DataType.LongType
      case _: Double =>
        DataType.DoubleType
      case _: Float =>
        DataType.FloatType
      case _: Boolean =>
        DataType.BooleanType
      case _ =>
        DataType.AnyType
    }
    val distinct = types.distinct
    if distinct.size == 1 then
      distinct.head
    else
      DataType.AnyType

  end inferType

end AntiUnifier
