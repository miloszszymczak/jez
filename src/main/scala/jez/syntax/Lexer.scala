package jez.syntax

import scala.collection.mutable

import jez.syntax.TokenKind.*

private[syntax] object Lexer:

  val keywords: Set[String] = Set(
    "vl", "mt", "fn", "type", "record", "class", "trait", "enum", "object", "extension", "extends",
    "if", "else", "match", "case", "for", "yield", "while", "import",
    "private", "override", "infix", "weak", "this", "true", "false"
  )

  /** Longer symbols first, so that the longest one wins. */
  private val symbols: List[String] = List(
    ">>>",
    "==", "!=", "<=", ">=", "&&", "||", "<<", ">>", "::", "=>", "->", "+=", "-=", "*=", "/=", "%=",
    "+", "-", "*", "/", "%", "<", ">", "!", "&", "|", "^", "~", "=",
    "(", ")", "[", "]", "{", "}", ",", ".", ":", ";", "?", "@", "_"
  )

  /** Returns the tokens of a whole file, closed by an `End`. Spans count from `base`. */
  def tokens(source: String, base: Int): Vector[Token] = Lexer(source, base, None).untilEnd()

  /** The same for a file with errors, which `recovery` gets. A string with one has no content. */
  def tokens(source: String, base: Int, recovery: Recovery): Vector[Token] = Lexer(source, base, Some(recovery)).untilEnd()

private final class Lexer(source: String, base: Int, recovery: Option[Recovery]):
  private var offset = 0

  /** Where the current token starts, and whether that is on a new line. */
  private var tokenStart = 0
  private var tokenStartsLine = false

  /** The span between two offsets in `source`. */
  private def place(start: Int, end: Int): Span = Span(base + start, base + end)

  private def untilEnd(): Vector[Token] =
    val result = Vector.newBuilder[Token]
    var token = nextOrSkip()
    while token.kind != End do
      result += token
      token = nextOrSkip()
    (result += token).result()

  /** Goes on after an error if that is possible. */
  private def nextOrSkip(): Token =
    tokenStart = offset
    try next()
    catch
      case failure: SyntaxFailure if recovery.isDefined =>
        recovery.get.errors += failure.error
        val (start, startsLine) = (tokenStart, tokenStartsLine)
        if source.startsWith("/*", offset) || source.startsWith("/*", start) || source.startsWith("\"\"\"", start) then offset = source.length
        else if start < source.length && (source.charAt(start) == '"' || source.charAt(start) == '\'') then
          offset = source.indexOf('\n', start) match
            case -1  => source.length
            case end => end
        else offset = offset.max(start + 1).min(source.length)
        if offset == source.length && start == offset then Token(End, place(offset, offset), startsLine) else Token(Text(Nil), place(start, offset), startsLine)

  private def peek(ahead: Int = 0): Char =
    if offset + ahead < source.length then source.charAt(offset + ahead) else '\u0000'

  private def atEnd: Boolean = offset >= source.length

  /** Reads a token inside a string, which counts as a part of it. */
  private def inner(): Token =
    val outer = (tokenStart, tokenStartsLine)
    try next()
    finally
      tokenStart = outer._1
      tokenStartsLine = outer._2

  private def next(): Token =
    val startsLine = skipBlanks()
    val start = offset
    tokenStart = start
    tokenStartsLine = startsLine
    val kind =
      if atEnd then End
      else if isDecimal(peek()) then number()
      else if source.startsWith("\"\"\"", offset) then multiLineText()
      else if peek() == '"' then singleLineText()
      else if peek() == '\'' then character()
      else if startsName(offset) then name() match
        case "_"                              => Symbol("_")
        case word if Lexer.keywords(word)     => Keyword(word)
        case word                             => Identifier(word)
      else symbol()
    Token(kind, place(start, offset), startsLine)

  /** Skips spaces, line breaks and comments. Returns whether there was a line break. */
  private def skipBlanks(): Boolean =
    val start = offset
    var more = true
    while more do
      if !atEnd && peek().isWhitespace then offset += 1
      else if source.startsWith("//", offset) then
        while !atEnd && peek() != '\n' do offset += 1
      else if source.startsWith("/*", offset) then comment()
      else more = false
    source.substring(start, offset).contains('\n')

  /** Skips a block comment. They nest, as in Scala. */
  private def comment(): Unit =
    val start = offset
    var depth = 0
    while
      if atEnd then fail("this comment is never closed", place(start, start + 2))
      if source.startsWith("/*", offset) then
        depth += 1
        offset += 2
      else if source.startsWith("*/", offset) then
        depth -= 1
        offset += 2
      else offset += 1
      depth > 0
    do ()

  /** Reads a name such as `type` in backticks, which can also be a word of the language or have a `-` or a space in it. */
  private def quotedName(): TokenKind =
    val start = offset
    offset += 1
    while !atEnd && {
      val c = source.codePointAt(offset)
      c == '_' || c == '-' || c == ' ' || java.lang.Character.isLetterOrDigit(c)
    }
    do offset += java.lang.Character.charCount(source.codePointAt(offset))
    val name = source.substring(start + 1, offset)
    if atEnd || peek() == '\n' then fail("this name is never closed", place(start, start + 1))
    if peek() != '`' then fail("a name in backticks can only have letters, digits, '_', '-' and spaces", place(offset, offset + 1))
    if name.trim.isEmpty || name.trim != name then fail("a name can't be empty, and can't start or end with a space", place(start, offset + 1))
    offset += 1
    Identifier(name)

  /** Such as an accent of its own. The same name could be written with it and without, so names only have whole letters. */
  private def isMark(c: Int): Boolean =
    Set(java.lang.Character.NON_SPACING_MARK, java.lang.Character.COMBINING_SPACING_MARK, java.lang.Character.ENCLOSING_MARK)(java.lang.Character.getType(c).toByte)

  private def startsName(at: Int): Boolean =
    at < source.length && {
      val c = source.codePointAt(at)
      c == '_' || java.lang.Character.isLetter(c)
    }

  private def name(): String =
    val start = offset
    while !atEnd && {
      val c = source.codePointAt(offset)
      c == '_' || java.lang.Character.isLetterOrDigit(c)
    }
    do offset += java.lang.Character.charCount(source.codePointAt(offset))
    source.substring(start, offset)

  /** Reads digits, which may have one `_` between two of them. Only those of ASCII count. */
  private def digits(isDigit: Char => Boolean): String =
    val start = offset
    while isDigit(peek()) || offset > start && peek() == '_' do offset += 1
    if offset == start then fail("expected a digit from 0 to 9", place(start, start + 1))
    if source.charAt(offset - 1) == '_' then fail("a number can't end with '_'", place(offset - 1, offset))
    val twice = source.indexOf("__", start)
    if twice >= 0 && twice < offset then fail("a number can only have one '_' between two digits", place(twice, twice + 2))
    source.substring(start, offset).replace("_", "")

  private def isDecimal(c: Char): Boolean = c >= '0' && c <= '9'
  private def isHex(c: Char): Boolean = isDecimal(c) || c >= 'a' && c <= 'f' || c >= 'A' && c <= 'F'

  private def acceptLetter(lower: Char): Boolean =
    val found = peek().toLower == lower
    if found then offset += 1
    found

  private def number(): TokenKind =
    val start = offset
    val result = if peek() == '0' && peek(1).toLower == 'x' then hexNumber() else decimalNumber()
    if startsName(offset) then
      name(): Unit
      fail(s"'${source.substring(start, offset)}' is not a number", place(start, offset))
    result

  private def hexNumber(): TokenKind =
    offset += 2
    val value = BigInt(digits(isHex), 16)
    WholeNumber(value, hex = true, long = acceptLetter('l'))

  private def decimalNumber(): TokenKind =
    val start = offset
    val whole = digits(isDecimal)
    if whole.length > 1 && whole.startsWith("0") then
      fail("a number can't start with an extra 0", place(start, offset))
    val fraction =
      if peek() == '.' && isDecimal(peek(1)) then
        offset += 1
        "." + digits(isDecimal)
      else ""
    val signLength = if peek(1) == '+' || peek(1) == '-' then 1 else 0
    val exponent =
      if peek().toLower == 'e' && isDecimal(peek(1 + signLength)) then
        val sign = source.substring(offset + 1, offset + 1 + signLength)
        offset += 1 + signLength
        "e" + sign + digits(isDecimal)
      else ""
    val precision =
      if acceptLetter('f') then Some(Precision.Single)
      else if acceptLetter('d') then Some(Precision.Double)
      else None
    if fraction.isEmpty && exponent.isEmpty && precision.isEmpty then
      WholeNumber(BigInt(whole), hex = false, long = acceptLetter('l'))
    else
      try DecimalNumber(BigDecimal(whole + fraction + exponent), precision)
      catch case _: NumberFormatException => fail("this number is too large or too small", place(start, offset))

  private def symbol(): TokenKind =
    Lexer.symbols.find(source.startsWith(_, offset)) match
      case Some(text) =>
        offset += text.length
        Symbol(text)
      case None =>
        val here = place(offset, offset + 1)
        peek() match
          case '`' => quotedName()
          case _ if isMark(source.codePointAt(offset)) =>
            fail(f"a name can't have a mark that belongs to the letter before it (U+${source.codePointAt(offset)}%04X). Write both as one character, such as 'é'", here)
          case _   => fail(s"unexpected character '${java.lang.Character.toString(source.codePointAt(offset))}'", here)

  // Strings

  private type Piece = Char | TextPart.Code

  private def singleLineText(): TokenKind =
    val start = offset
    offset += 1
    val pieces = Vector.newBuilder[Piece]
    while peek() != '"' || atEnd do
      if atEnd || peek() == '\n' then fail("this string is never closed", place(start, start + 1))
      pieces += (if peek() == '\\' && peek(1) != '$' then escape() else piece())
    offset += 1
    val parts = join(pieces.result())
    val broken = parts.exists {
      case TextPart.Characters(value) => value.codePoints.anyMatch(isHalfCharacter(_))
      case _                          => false
    }
    if broken then fail("a '\\u' code in this string is only half of a character", place(start, offset))
    Text(parts)

  private def isHalfCharacter(codePoint: Int): Boolean =
    codePoint >= java.lang.Character.MIN_SURROGATE && codePoint <= java.lang.Character.MAX_SURROGATE

  private def character(): TokenKind =
    val start = offset
    offset += 1
    if atEnd || peek() == '\n' || peek() == '\'' then fail("expected a character after the quote", place(start, start + 1))
    val codePoint =
      if peek() == '\\' then escape().toInt
      else
        val c = source.codePointAt(offset)
        offset += java.lang.Character.charCount(c)
        c
    if peek() != '\'' then
      fail("expected one character and a closing single quote. Strings use double quotes", place(start, offset))
    offset += 1
    if isHalfCharacter(codePoint) then fail("this '\\u' code is only half of a character", place(start, offset))
    TokenKind.Character(codePoint)

  private def multiLineText(): TokenKind =
    val start = offset
    offset += 3
    val pieces = Vector.newBuilder[Piece]
    // Quotes directly before the closing ones belong to the text, as in Scala.
    while !source.startsWith("\"\"\"", offset) || peek(3) == '"' do
      if atEnd then fail("this string is never closed", place(start, start + 3))
      if peek() == '\r' && peek(1) == '\n' then offset += 1
      else pieces += piece()
    offset += 3
    Text(join(withoutLayout(pieces.result())))

  /** Reads one character or one inserted value. A backslash is special only before `$`. */
  private def piece(): Piece = peek() match
    case '$' => TextPart.Code(insertedCode())
    case '\\' if peek(1) == '$' =>
      offset += 2
      '$'
    case c =>
      offset += 1
      c

  /** Reads one of Scala's escapes, such as `\n`. */
  private def escape(): Char =
    val start = offset
    offset += 2
    source.lift(start + 1) match
      case Some('n')                     => '\n'
      case Some('t')                     => '\t'
      case Some('r')                     => '\r'
      case Some('b')                     => '\b'
      case Some('f')                     => '\f'
      case Some(c @ ('"' | '\'' | '\\')) => c
      case Some('u')                     =>
        while peek() == 'u' do offset += 1
        val code = source.slice(offset, offset + 4)
        if code.length < 4 || !code.forall(isHex) then
          fail("'\\u' needs four hexadecimal digits after it", place(start, offset))
        offset += 4
        Integer.parseInt(code, 16).toChar
      case _ =>
        val end = offset.min(source.length)
        fail(s"'${source.substring(start, end)}' has no meaning. For a backslash, write '\\\\'", place(start, end))

  private def insertedCode(): Vector[Token] =
    val start = offset
    offset += 1
    if peek() == '{' then
      offset += 1
      val result = Vector.newBuilder[Token]
      var depth = 1
      while depth > 0 do
        val token = inner()
        token.kind match
          case End         => fail("this '${' is never closed", place(start, start + 2))
          case Symbol("{") => depth += 1
          case Symbol("}") => depth -= 1
          case _           => ()
        result += (if depth == 0 then token.copy(kind = End) else token)
      result.result()
    else
      val token = if startsName(offset) then Some(inner()) else None
      token match
        case Some(t @ Token(Identifier(_), span, _)) =>
          Vector(t, Token(End, Span(span.end, span.end), false))
        case _ =>
          fail("'$' must be followed by a name or '{'. For a dollar sign, write '\\$'", place(start, start + 1))

  /** Drops the first and last line breaks and the indentation all lines share.
    * Blank lines and the line of the closing quotes do not count as sharing it.
    */
  private def withoutLayout(pieces: Vector[Piece]): Vector[Piece] =
    def isBlank(line: Vector[Piece]) = line.forall { case c: Char => c.isWhitespace; case _ => false }
    val lines = splitLines(pieces)
    if lines.length == 1 then pieces
    else
      val afterOpening = if isBlank(lines.head) then None else Some(lines.head)
      val rest = if isBlank(lines.last) then lines.tail.init else lines.tail
      val indents = rest.filterNot(isBlank).map(_.takeWhile { case c: Char => c == ' ' || c == '\t'; case _ => false })
      val shared = indents.reduceOption((a, b) => a.zip(b).takeWhile(_ == _).map(_._1)).fold(0)(_.length)
      val result = afterOpening.toVector ++ rest.map(_.drop(shared))
      result.flatMap('\n' +: _).drop(1)

  private def splitLines(pieces: Vector[Piece]): Vector[Vector[Piece]] =
    val lines = mutable.ArrayBuffer(Vector.newBuilder[Piece])
    pieces.foreach {
      case '\n'  => lines += Vector.newBuilder[Piece]
      case piece => lines.last += piece
    }
    lines.map(_.result()).toVector

  private def join(pieces: Vector[Piece]): List[TextPart] =
    val parts = List.newBuilder[TextPart]
    val characters = StringBuilder()
    def flush(): Unit =
      if characters.nonEmpty then parts += TextPart.Characters(characters.result())
      characters.clear()
    pieces.foreach {
      case c: Char => characters += c
      case code: TextPart.Code =>
        flush()
        parts += code
    }
    flush()
    parts.result()
