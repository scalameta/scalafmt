package org.scalafmt.config

import org.scalafmt.util.ParamClauseParent

import java.util.regex.Pattern as jurPattern

import metaconfig.*

/** @param regex
  *   regexp for class name of scala.meta.Tree "owner".
  * @param parents
  *   optional regexp for class name of owner's parent.
  * @param fields
  *   optional map from the name of a field of the owner to `present` or
  *   `absent`. A field is absent if the owner lacks it. It is also absent if
  *   the field holds `None`, an empty list or a tree that does not cover a
  *   token, such as a missing `else`.
  */
case class TreePattern(
    regex: Option[String] = None,
    parents: Seq[String] = Seq.empty,
    fields: Map[String, TreePattern.Field] = Map.empty,
) {
  def isEmpty: Boolean = regex.isEmpty && parents.isEmpty
  def hasBoth: Boolean = regex.isDefined && parents.nonEmpty
  def getMatcher: TreePattern.Matcher =
    if (fields.isEmpty) new TreePattern.Matcher(this)
    else new TreePattern.FieldsMatcher(this)
}

object TreePattern {

  val default = TreePattern()
  implicit val surface: generic.Surface[TreePattern] = generic
    .deriveSurface[TreePattern]
  implicit val encoder: ConfEncoder[TreePattern] = generic.deriveEncoder
  implicit val decoder: ConfDecoderEx[TreePattern] = generic
    .deriveDecoderEx(default).flatMap(x =>
      if (x.isEmpty) Configured.error("tree pattern must set regex or parents")
      else Configured.Ok(x),
    )

  sealed abstract class Field
  object Field {
    case object present extends Field
    case object absent extends Field
    implicit val codec: ConfCodecEx[Field] = ConfCodecEx
      .oneOf[Field](present, absent)
  }

  private def pattern(value: String): jurPattern = value.r.pattern

  class Matcher(val owner: Option[jurPattern], val parents: Seq[jurPattern]) {
    def this(obj: TreePattern) =
      this(obj.regex.map(pattern), obj.parents.map(pattern))
    def matches(tree: meta.Tree): Boolean = owner.forall(check(tree)) &&
      (parents.isEmpty || tree.parent.exists(p =>
        checkParents(p) ||
          (p match {
            case ParamClauseParent(pp) => checkParents(pp)
            case _: meta.Member.SyntaxValuesClause => p.parent
                .exists(checkParents)
            case _ => false
          }),
      ))
    def isEmpty: Boolean = owner.isEmpty && parents.isEmpty

    private def checkParents(tree: meta.Tree): Boolean = parents
      .exists(check(tree))
  }

  private class FieldsMatcher(obj: TreePattern) extends Matcher(obj) {
    private val fields = obj.fields
    override def matches(tree: meta.Tree): Boolean = super.matches(tree) &&
      checkFields(tree)

    private def checkFields(tree: meta.Tree): Boolean = {
      val names = tree.productFields
      fields.forall { case (name, field) =>
        val idx = names.indexOf(name)
        val absent = idx < 0 || isAbsent(tree.productElement(idx))
        absent == (field eq Field.absent)
      }
    }
  }

  private def isAbsent(value: Any): Boolean = value match {
    case x: meta.Tree => x.origin.isEmpty
    case x: Option[?] => x.isEmpty
    case x: Iterable[?] => x.isEmpty
    case _ => false
  }

  @inline
  private def check(tree: meta.Tree)(pattern: jurPattern): Boolean = pattern
    .matcher(tree.productPrefix).find()

}
