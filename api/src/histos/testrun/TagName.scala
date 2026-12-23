package histos.testrun

import _root_.scala.annotation.publicInBinary
import _root_.scala.quoted.*

/** An exact ZIO Test tag. */
opaque type TagName = String

object TagName:
  given CanEqual[TagName, TagName] = CanEqual.derived

  inline def apply(inline raw: String): TagName = ${
    TagNameMacro.literal('raw)
  }

  def from(raw: String): Either[TagNameError, TagName] =
    if raw.isEmpty then Left(TagNameError.Empty)
    else if raw.exists(_.isWhitespace) then Left(TagNameError.Blank(raw))
    else if raw.startsWith("-") then Left(TagNameError.Flag(raw))
    else Right(trusted(raw))

  extension (name: TagName) def value: String = name

  @publicInBinary private[histos] def trusted(raw: String): TagName = raw
end TagName

enum TagNameError:
  case Empty
  case Blank(raw: String)
  case Flag(raw: String)

  def message: String = this match
    case Empty      => "a tag name is not empty"
    case Blank(raw) => s"'$raw' is not a tag name"
    case Flag(raw)  => s"'$raw' is not a tag name"
end TagNameError

private object TagNameMacro:
  def literal(raw: Expr[String])(using Quotes): Expr[TagName] =
    raw.value match
      case None =>
        quotes.reflect.report.errorAndAbort(
          "TagName(...) takes a literal. Use TagName.from at runtime.",
          raw,
        )
      case Some(value) =>
        TagName.from(value) match
          case Left(error) =>
            quotes.reflect.report.errorAndAbort(error.message, raw)
          case Right(_) => '{ TagName.trusted(${ Expr(value) }) }
