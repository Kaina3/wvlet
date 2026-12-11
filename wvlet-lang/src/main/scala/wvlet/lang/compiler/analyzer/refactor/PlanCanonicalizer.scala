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

import wvlet.lang.api.Span
import wvlet.lang.model.expr.*
import wvlet.lang.model.plan.*

/**
  * Span-insensitive canonical text of plans and expressions.
  *
  * Used to compare trees for equality regardless of source positions, and to verify that a
  * generalized pattern reproduces each original instance once its parameters are substituted.
  *
  *   - Source positions (Span) are ignored.
  *   - Operands of commutative operators (AND, OR, =, !=, +, *) are ordered, so `a = b` and `b = a`
  *     have the same text.
  *   - An identifier whose name is bound in `bindings` is replaced by the bound value. A parameter
  *     referenced as the only element of an IN list and bound to a list is spliced into the list.
  *   - `UnresolvedLimit` with a bound row count has the same text as the corresponding `Limit`.
  */
object PlanCanonicalizer:

  /** Canonical text of a tree, without parameter substitution */
  def key(x: Any): String = canon(x, Map.empty)

  /**
    * Canonical text of a tree in which parameter references are replaced by bound values.
    *
    * @param bindings
    *   parameter name (without the leading '$') -> bound value
    */
  def canon(x: Any, bindings: Map[String, Any]): String =
    val sb = StringBuilder()
    write(x, bindings, sb)(using noMask)
    sb.result()

  /**
    * Canonical text in which nodes matched by `mask` are replaced by the returned placeholder text.
    * Used to compute the shape of a tree, ignoring values that may become parameters.
    */
  def masked(x: Any, mask: PartialFunction[Any, String]): String =
    val sb = StringBuilder()
    write(x, Map.empty, sb)(using Mask(mask))
    sb.result()

  private case class Mask(f: PartialFunction[Any, String])
  private val noMask: Mask = Mask(PartialFunction.empty)

  private def boundValue(e: Any, bindings: Map[String, Any]): Option[Any] =
    if bindings.isEmpty then
      None
    else
      e match
        case i: UnquotedIdentifier =>
          bindings.get(i.unquotedValue)
        case _ =>
          None

  private def write(x: Any, bindings: Map[String, Any], sb: StringBuilder)(using mask: Mask): Unit =
    if mask.f.isDefinedAt(x) then
      sb.append(mask.f(x))
      return

    boundValue(x, bindings) match
      case Some(v) =>
        write(v, Map.empty, sb)
        return
      case None =>
        ()

    x match
      case null =>
        sb.append("null")
      case _: Span =>
        ()
      case p: ParamValue =>
        write(p.expr, Map.empty, sb)
      case l: ListExpr =>
        writeSeq(l.exprs, bindings, sb)
      case u: UnresolvedLimit =>
        sb.append("Limit(")
        write(u.child, bindings, sb)
        sb.append(',')
        write(u.limit, bindings, sb)
        sb.append(')')
      case l: Limit =>
        sb.append("Limit(")
        write(l.child, bindings, sb)
        sb.append(',')
        write(l.limit, bindings, sb)
        sb.append(')')
      case e: Eq =>
        writeCommutative("Eq", e.left, e.right, bindings, sb)
      case e: NotEq =>
        writeCommutative("NotEq", e.left, e.right, bindings, sb)
      case e: And =>
        writeCommutative("And", e.left, e.right, bindings, sb)
      case e: Or =>
        writeCommutative("Or", e.left, e.right, bindings, sb)
      case e: ArithmeticBinaryExpr
          if e.exprType == BinaryExprType.Add || e.exprType == BinaryExprType.Multiply =>
        writeCommutative(s"Arith_${e.exprType}", e.left, e.right, bindings, sb)
      case s: Seq[?] =>
        writeSeq(s, bindings, sb)
      case o: Option[?] =>
        o match
          case Some(v) =>
            sb.append("Some(")
            write(v, bindings, sb)
            sb.append(')')
          case None =>
            sb.append("None")
      case p: Product
          if p.productArity > 0 || p.isInstanceOf[Expression] || p.isInstanceOf[LogicalPlan] =>
        sb.append(p.productPrefix)
        sb.append('(')
        var first = true
        p.productIterator
          .foreach { f =>
            f match
              case _: Span =>
                ()
              case other =>
                if !first then
                  sb.append(',')
                first = false
                write(other, bindings, sb)
          }
        sb.append(')')
      case other =>
        sb.append(other.toString)
    end match

  end write

  private def writeSeq(s: Seq[?], bindings: Map[String, Any], sb: StringBuilder)(using Mask): Unit =
    // Splice a list parameter: IN (<param>) where <param> is bound to a list of values
    val elems: Seq[Any] =
      s match
        case Seq(single) =>
          boundValue(single, bindings) match
            case Some(ParamValue(ListExpr(values, _), _)) =>
              values
            case _ =>
              s
        case _ =>
          s
    sb.append('[')
    var first = true
    elems.foreach { e =>
      if !first then
        sb.append(',')
      first = false
      write(e, bindings, sb)
    }
    sb.append(']')

  private def writeCommutative(
      name: String,
      left: Expression,
      right: Expression,
      bindings: Map[String, Any],
      sb: StringBuilder
  )(using mask: Mask): Unit =
    def text(e: Expression): String =
      val b = StringBuilder()
      write(e, bindings, b)
      b.result()
    val l = text(left)
    val r = text(right)
    sb.append(name)
    sb.append('(')
    if l <= r then
      sb.append(l).append(',').append(r)
    else
      sb.append(r).append(',').append(l)
    sb.append(')')

end PlanCanonicalizer

/**
  * A parameter value extracted by anti-unification.
  *
  * Wraps the original expression (a literal, a list of literals, an identifier, a table name, or
  * any expression) and compares by its span-insensitive canonical text, so that the same value
  * appearing at different source positions is equal.
  */
final class ParamValue private (val expr: Expression, val key: String):
  override def equals(other: Any): Boolean =
    other match
      case p: ParamValue =>
        key == p.key
      case _ =>
        false

  override def hashCode: Int = key.hashCode

  /** Human-readable value, e.g. `2025-01-01`, `('A', 'B')` or `orders` */
  override def toString: String = ParamValue.display(expr)

object ParamValue:
  def apply(expr: Expression): ParamValue = new ParamValue(expr, PlanCanonicalizer.key(expr))

  def unapply(p: ParamValue): Some[(Expression, String)] = Some((p.expr, p.key))

  private def display(e: Expression): String =
    e match
      case l: Literal =>
        l.stringValue
      case l: ListExpr =>
        l.exprs.map(display).mkString("(", ", ", ")")
      case q: QualifiedName =>
        q.fullName
      case other =>
        other.toString
