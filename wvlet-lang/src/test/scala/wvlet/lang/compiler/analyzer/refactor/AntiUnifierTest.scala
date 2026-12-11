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

import wvlet.lang.compiler.CompilationUnit
import wvlet.lang.compiler.parser.SqlParser
import wvlet.lang.model.expr.*
import wvlet.lang.model.plan.*
import wvlet.uni.test.UniTest

class AntiUnifierTest extends UniTest:

  private def q(sql: String): Relation = SqlParser(CompilationUnit.fromSqlString(sql)).query()

  private def unify(config: AntiUnifyConfig, sqls: String*): Either[String, AntiUnifyResult] =
    AntiUnifier.unifyOrError(sqls.map(q).toList, Nil, config)

  private def values(r: AntiUnifyResult, p: ExtractedParameter): List[String] = p
    .values
    .map(_.toString)

  private val q1 =
    """select o.region, sum(o.amount) as total from orders o join customers c on o.cid = c.id
      |where o.order_date between '2025-01-01' and '2025-01-31' and c.segment in ('A', 'B')
      |group by o.region""".stripMargin

  private val q2 =
    """select o.region, sum(o.amount) as total from orders o join customers c on o.cid = c.id
      |where o.order_date between '2025-02-01' and '2025-02-28' and c.segment in ('C', 'D')
      |group by o.region""".stripMargin

  private val q3 =
    """select o.region, sum(o.amount) as total from orders o join customers c on o.cid = c.id
      |where o.order_date between '2025-03-01' and '2025-03-31' and c.segment in ('A', 'E', 'F')
      |group by o.region""".stripMargin

  test("BETWEEN and IN values become parameters instead of being dropped"):
    val r = unify(AntiUnifyConfig.default, q1, q2).toOption.get
    // lower, upper, and two IN elements
    r.variableParameters.size shouldBe 4
    r.parameters.map(_.kind).distinct shouldBe List(ParameterKind.Literal)
    r.parameters.flatMap(_.usages).toSet shouldBe Set("between_lower", "between_upper", "in")
    val lower = r.parameters.find(_.usages.contains("between_lower")).get
    values(r, lower) shouldBe List("'2025-01-01'", "'2025-02-01'")
    r.isValueOnly shouldBe true
    r.isModelExpressible shouldBe true

  test("IN lists of different lengths become one list parameter in valueOnly mode"):
    val r    = unify(AntiUnifyConfig.valueOnly, q1, q2, q3).toOption.get
    val list = r.parameters.find(_.kind == ParameterKind.LiteralList).get
    values(r, list) shouldBe List("('A', 'B')", "('C', 'D')", "('A', 'E', 'F')")
    list.usages shouldBe List("in_list")
    r.isModelExpressible shouldBe false

  test("IN lists of different lengths are not unified when list parameters are disabled"):
    unify(AntiUnifyConfig.default, q1, q3).isLeft shouldBe true

  test("positions that always hold the same values share one parameter"):
    val r =
      unify(
        AntiUnifyConfig.valueOnly,
        "select * from t where a >= 10 and b >= 10 and c = 'x'",
        "select * from t where a >= 20 and b >= 20 and c = 'y'"
      ).toOption.get
    // a and b share a parameter; c has its own
    r.parameters.size shouldBe 2
    r.parameters.map(_.positions.size).sorted shouldBe List(1, 2)

  test("operands of commutative operators are aligned"):
    val r =
      unify(
        AntiUnifyConfig.valueOnly,
        "select * from t where a = 1 and b = 2",
        "select * from t where 3 = a and b = 4"
      ).toOption.get
    r.parameters.map(_.kind).distinct shouldBe List(ParameterKind.Literal)
    r.parameters.size shouldBe 2

  test("valueOnly mode rejects different tables and columns"):
    unify(
      AntiUnifyConfig.valueOnly,
      "select * from orders where amount > 10",
      "select * from refunds where amount > 20"
    ).isLeft shouldBe true
    unify(
      AntiUnifyConfig.valueOnly,
      "select * from orders where amount > 10",
      "select * from orders where price > 20"
    ).isLeft shouldBe true

  test("default mode parameterizes tables and columns"):
    val r =
      unify(
        AntiUnifyConfig.default,
        "select * from orders where amount > 10",
        "select * from refunds where price > 20"
      ).toOption.get
    r.parameters.map(_.kind).toSet shouldBe
      Set(ParameterKind.Table, ParameterKind.Identifier, ParameterKind.Literal)
    r.isValueOnly shouldBe false

  test("LIMIT values become a parameter"):
    val r =
      unify(
        AntiUnifyConfig.valueOnly,
        "select * from t where a = 1 limit 10",
        "select * from t where a = 1 limit 20"
      ).toOption.get
    r.parameters.map(_.usages) shouldBe List(List("limit"))
    var found = false
    r.pattern
      .traverse { case _: UnresolvedLimit =>
        found = true
      }
    found shouldBe true

  test("LIKE, CAST and CASE values become parameters"):
    val r =
      unify(
        AntiUnifyConfig.valueOnly,
        "select case when a > 1 then 'hi' else 'lo' end as c from t where cast(b as varchar) like 'x%'",
        "select case when a > 5 then 'hi' else 'lo' end as c from t where cast(b as varchar) like 'y%'"
      ).toOption.get
    r.parameters.flatMap(_.usages).toSet shouldBe Set("gt", "like")

  test("structurally different expressions are never silently dropped"):
    val a = "select rank() over (partition by a) as r from t"
    val b = "select rank() over (partition by b) as r from t"
    // valueOnly: no rule for differing windows -> fail
    unify(AntiUnifyConfig.valueOnly, a, b).isLeft shouldBe true
    // default: the whole expression becomes a parameter
    val r = unify(AntiUnifyConfig.default, a, b).toOption.get
    r.parameters.map(_.kind) shouldBe List(ParameterKind.Expression)

  test("different output column names are not unified"):
    unify(
      AntiUnifyConfig.default,
      "select sum(x) as total from t where a = 1",
      "select sum(x) as amount from t where a = 2"
    ).isLeft shouldBe true

  test("different aliases inside the pattern are not unified"):
    unify(
      AntiUnifyConfig.default,
      "select o.x from orders o join c on o.id = c.id where o.a = 1",
      "select p.x from orders p join c on p.id = c.id where p.a = 2"
    ).isLeft shouldBe true

  test("the pattern reproduces every instance"):
    val plans = List(q1, q2, q3).map(q)
    val r     = AntiUnifier.unify(plans, Nil, AntiUnifyConfig.valueOnly).get
    AntiUnifier.verify(r, plans) shouldBe None
    // and the check detects a wrong binding
    val broken = r.copy(substitutions = r.substitutions.reverse)
    AntiUnifier.verify(broken, plans).isDefined shouldBe true

  test("unifyPartitioned splits a mixed group by shape"):
    val plans = List(
      q1,
      "select * from t where a = 1",
      q2,
      "select * from t where a = 2",
      "select * from t where a = 3",
      "select * from u where a = 3"
    ).map(q)
    val parts = AntiUnifier.unifyPartitioned(plans)
    parts.map(_.indexes) shouldBe List(List(1, 3, 4), List(0, 2))
    parts.forall(_.result.isValueOnly) shouldBe true

  test("valueOnly hash groups IN lists of any length but distinguishes columns"):
    def h(sql: String, c: HashConfig) = StructuralHasher.hash(q(sql), c)
    h(q1, HashConfig.valueOnly) shouldBe h(q3, HashConfig.valueOnly)
    (h(q1, HashConfig.default) == h(q3, HashConfig.default)) shouldBe false
    (
      h("select * from t where a = 1", HashConfig.valueOnly) ==
        h("select * from t where b = 1", HashConfig.valueOnly)
    ) shouldBe false

  test("hash of expressions without a dedicated rule includes their contents"):
    def h(sql: String) = StructuralHasher.hash(q(sql), HashConfig.valueOnly)
    (h("select * from t where (a = 1)") == h("select * from t where (b = 1)")) shouldBe false
    h("select * from t where (a = 1)") shouldBe h("select * from t where (a = 2)")

  test("the decider rejects groups that cannot be unified"):
    val plans = List(q1, q3).map(q)
    val group = DuplicateGroup(
      structuralHash = 0,
      subtrees = plans.map(p => CollectedSubtree(p, 3, 10, 0, Nil, None)),
      nodeCount = 10,
      depth = 3
    )
    val (decision, result) = RefactoringDecider.evaluate(group)
    decision.shouldRefactor shouldBe false
    result shouldBe None

  test("ParamValue compares values regardless of source position"):
    val a = ParamValue(SqlParser(CompilationUnit.fromSqlString("10")).expression())
    val b = ParamValue(SqlParser(CompilationUnit.fromSqlString("  10")).expression())
    a shouldBe b
    a.toString shouldBe "10"

end AntiUnifierTest
