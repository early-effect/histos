package histos

/** One scalac flag. The compiler text is produced here, not accepted from the caller. */
enum ScalacFlag:
  case EncodingUtf8

  /** The default inline budget cannot derive the wire sums. */
  case MaxInlines
  case Deprecation
  case Feature
  case UnusedAll
  case FatalWarnings
  case ImplicitConversions

  /** Scala 2.13 only. Scala 3 already is the language this flag asks 2.13 to accept. */
  case Xsource3
end ScalacFlag

opaque type ScalacFlags = List[ScalacFlag]

object ScalacFlags:
  val empty: ScalacFlags = Nil

  /** One call replaces the module's list. It does not append. */
  def of(flag: ScalacFlag, flags: ScalacFlag*): ScalacFlags = flag :: flags.toList

  extension (flags: ScalacFlags)
    def canonical: String =
      flags
        .map:
          case ScalacFlag.EncodingUtf8        => "encoding-utf8"
          case ScalacFlag.MaxInlines          => "max-inlines"
          case ScalacFlag.Deprecation         => "deprecation"
          case ScalacFlag.Feature             => "feature"
          case ScalacFlag.UnusedAll           => "unused-all"
          case ScalacFlag.FatalWarnings       => "fatal-warnings"
          case ScalacFlag.ImplicitConversions => "implicit-conversions"
          case ScalacFlag.Xsource3            => "xsource-3"
        .mkString(",")

    def argv: List[String] = argv(None)

    def argv(version: Option[ScalaVersion]): List[String] =
      flags.flatMap:
        case ScalacFlag.EncodingUtf8        => List("-encoding", "UTF-8")
        case ScalacFlag.MaxInlines          => List("-Xmax-inlines:128")
        case ScalacFlag.Deprecation         => List("-deprecation")
        case ScalacFlag.Feature             => List("-feature")
        case ScalacFlag.UnusedAll           => List("-Wunused:all")
        case ScalacFlag.FatalWarnings       => List("-Werror")
        case ScalacFlag.ImplicitConversions => List("-language:implicitConversions")
        case ScalacFlag.Xsource3            =>
          version match
            case Some(found) if found.value.startsWith("2.13.") => List("-Xsource:3")
            case Some(_)                                        => Nil
            case None                                           => List("-Xsource:3")
  end extension
end ScalacFlags
