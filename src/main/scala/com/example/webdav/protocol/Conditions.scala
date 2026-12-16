package com.example.webdav.protocol

import com.example.webdav.storage.PathResolver

/** RFC 4918 §10.4 的 If 头：一个或多个 List，List 内条件是"与"，List 之间是"或"。 */
final case class IfHeader(lists: List[IfList]):

  /** 出现在 If 头里的锁令牌都算"已提交"，无论它所在的条件是否成立。 */
  def submittedTokens: Set[String] =
    lists.flatMap(_.conditions).collect { case IfCondition(_, IfConditionKind.LockToken(token)) => token }.toSet

  def evaluate(path: String, etag: Option[String], lockTokens: Set[String]): Boolean =
    lists.exists { list =>
      list.tag match
        case None => list.allMatch(etag, lockTokens)
        case Some(tag) =>
          if ResourceTags.matches(tag, path) then list.allMatch(etag, lockTokens)
          else list.allMatch(None, Set.empty) // 未映射的 URL：视为存在但没有该状态
    }

  /** COPY/MOVE 的目标不是 Request-URI，无标签的 List 不适用于它；全是无标签时视为不约束。 */
  def evaluateForDestination(path: String, etag: Option[String], lockTokens: Set[String]): Boolean =
    if lists.forall(_.tag.isEmpty) then true
    else
      lists.exists { list =>
        list.tag.exists(tag => ResourceTags.matches(tag, path)) && list.allMatch(etag, lockTokens)
      }

final case class IfList(tag: Option[String], conditions: List[IfCondition]):
  def allMatch(etag: Option[String], lockTokens: Set[String]): Boolean =
    conditions.forall { condition =>
      val matched = condition.condition match
        case IfConditionKind.LockToken(token) => lockTokens.contains(token)
        case IfConditionKind.EntityTag(tag)   => etag.exists(current => Etags.weakEquals(current, tag))
      if condition.negated then !matched else matched
    }

final case class IfCondition(negated: Boolean, condition: IfConditionKind)

enum IfConditionKind:
  case LockToken(token: String)
  case EntityTag(etag: String)

object IfHeader:

  def parse(raw: String): Either[String, IfHeader] =
    val parser = new Parser(raw)
    parser.parse()

  private final class Parser(input: String):

    private var pos = 0

    def parse(): Either[String, IfHeader] =
      val lists = List.newBuilder[IfList]
      var tag: Option[String] = None
      var error: Option[String] = None
      while pos < input.length && error.isEmpty do
        skipSpace()
        if pos < input.length then
          input.charAt(pos) match
            case '<' =>
              readUntil('>') match
                case Left(msg) => error = Some(msg)
                case Right(ref) =>
                  tag = Some(ref)
                  skipSpace()
                  if pos >= input.length || input.charAt(pos) != '(' then
                    error = Some(s"资源标签后必须紧跟列表: $input")
            case '(' =>
              parseList() match
                case Left(msg) => error = Some(msg)
                case Right(conditions) =>
                  lists += IfList(tag, conditions)
            case c => error = Some(s"If 头出现意外字符 '$c': $input")
      error.toLeft(IfHeader(lists.result()))

    private def parseList(): Either[String, List[IfCondition]] =
      pos += 1
      var conditions = List.empty[IfCondition]
      var closed = false
      var error: Option[String] = None
      while !closed && error.isEmpty do
        skipSpace()
        if pos >= input.length then error = Some(s"If 头列表未闭合: $input")
        else if input.charAt(pos) == ')' then
          pos += 1
          closed = true
        else
          readCondition() match
            case Left(msg) => error = Some(msg)
            case Right(cond) => conditions = conditions :+ cond
      if closed && conditions.isEmpty then error = Some(s"If 头列表不能为空: $input")
      error.toLeft(conditions)

    private def readCondition(): Either[String, IfCondition] =
      skipSpace()
      val negated =
        if input.regionMatches(true, pos, "Not", 0, 3) &&
          (pos + 3 >= input.length || !input.charAt(pos + 3).isLetterOrDigit)
        then
          pos += 3
          true
        else false
      skipSpace()
      if pos >= input.length then Left(s"If 头条件不完整: $input")
      else
        input.charAt(pos) match
          case '<' => readUntil('>').map(token => IfCondition(negated, IfConditionKind.LockToken(token)))
          case '[' => readUntil(']').map(etag => IfCondition(negated, IfConditionKind.EntityTag(etag)))
          case c   => Left(s"If 头条件出现意外字符 '$c': $input")

    private def readUntil(terminator: Char): Either[String, String] =
      val end = input.indexOf(terminator, pos)
      if end < 0 then Left(s"If 头缺少 '$terminator': $input")
      else
        val value = input.substring(pos + 1, end)
        pos = end + 1
        Right(value)

    private def skipSpace(): Unit =
      while pos < input.length && input.charAt(pos).isWhitespace do pos += 1

object ResourceTags:

  /** 资源标签可能是绝对 URL 或路径，可能带尾斜杠与百分号编码。 */
  def matches(tag: String, path: String): Boolean =
    val normalizedTag = normalize(extractPath(tag))
    val normalizedPath = normalize(path)
    normalizedTag == normalizedPath

  private def extractPath(tag: String): String =
    val withoutFragment = tag.split("#", 2)(0)
    val withoutQuery = withoutFragment.split("\\?", 2)(0)
    val schemeIdx = withoutQuery.indexOf("://")
    if schemeIdx < 0 then withoutQuery
    else
      val afterScheme = withoutQuery.substring(schemeIdx + 3)
      val slash = afterScheme.indexOf('/')
      if slash < 0 then "/" else afterScheme.substring(slash)

  private def normalize(raw: String): String =
    val decoded = PathResolver.decodeWebdavPath(raw).getOrElse(raw)
    if decoded.length > 1 && decoded.endsWith("/") then decoded.dropRight(1) else decoded

object Etags:

  /** 弱比较：忽略 W/ 前缀，只比较不透明标签内容。 */
  def weakEquals(a: String, b: String): Boolean = opaque(a) == opaque(b)

  private def opaque(tag: String): String =
    val trimmed = tag.trim
    val withoutWeak = if trimmed.startsWith("W/") then trimmed.substring(2) else trimmed
    withoutWeak.stripPrefix("\"").stripSuffix("\"")

object ConditionalHeaders:

  /** 解析 If-Match / If-None-Match；"*" 表示"任意实体"。 */
  def parseEntityTags(raw: String): Set[String] =
    raw.split(",").map(_.trim).filter(_.nonEmpty).toSet

  def ifMatchFails(header: Option[Set[String]], currentEtag: Option[String], exists: Boolean): Boolean =
    header match
      case None => false
      case Some(tags) =>
        if tags.contains("*") then !exists
        else !(exists && currentEtag.exists(current => tags.exists(tag => Etags.weakEquals(current, tag))))

  def ifNoneMatchFails(header: Option[Set[String]], currentEtag: Option[String], exists: Boolean): Boolean =
    header match
      case None => false
      case Some(tags) =>
        if tags.contains("*") then exists
        else exists && currentEtag.exists(current => tags.exists(tag => Etags.weakEquals(current, tag)))
