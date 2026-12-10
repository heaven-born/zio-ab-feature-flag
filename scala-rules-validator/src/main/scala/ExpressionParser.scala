package org.bvakulenko.abff.rules

/** Parses the text of a rule, e.g. `(age > 18 and name = "John") or country in ["DE", "AT"]`. Also:
  * `tags contains "vip"`, `email endsWith "@acme.com"` (startsWith, endsWith, matches), `version(app) >= "2.1"`,
  * `segment "beta"`. */
object ExpressionParser:

  //import RawExpr.*
  import Literal.*
  import CompareOp.*

  private case class Token(value: String)

  def parse(input: String): Either[String, RawExpr] =
    tokenize(input).flatMap { tokens =>
      val parser = new Parser(tokens)
      parser.parseExpression().flatMap { result =>
        if parser.isEnd then Right(result)
        else Left(s"Unexpected token: ${parser.current}")
      }
    }

  private def tokenize(input: String): Either[String, List[Token]] =
    val result = List.newBuilder[Token]
    var i = 0

    def isIdentifierStart(c: Char): Boolean =
      c.isLetter || c == '_'

    def isIdentifierPart(c: Char): Boolean =
      c.isLetterOrDigit || c == '_'

    while i < input.length do
      val c = input(i)

      if c.isWhitespace then
        i += 1

      else if c == '"' then
        i += 1
        val sb = new StringBuilder
        var closed = false

        while i < input.length && !closed do
          input(i) match
            case '"' =>
              closed = true
              i += 1

            case '\\' if i + 1 < input.length =>
              input(i + 1) match
                case 'n'  => sb.append('\n')
                case 't'  => sb.append('\t')
                case '"'  => sb.append('"')
                case '\\' => sb.append('\\')
                case other =>
                  return Left(s"Invalid escape: \\$other")
              i += 2

            case ch =>
              sb.append(ch)
              i += 1

        if !closed then
          return Left("Unterminated string")

        result += Token("\"" + sb.toString + "\"")

      else if isIdentifierStart(c) then
        val start = i
        i += 1

        // qualified names: user.name
        while i < input.length &&
          (isIdentifierPart(input(i)) ||
            (input(i) == '.' && i + 1 < input.length && isIdentifierStart(input(i + 1)))) do
          i += 1

        result += Token(input.substring(start, i))

      else if c.isDigit || (c == '-' && i + 1 < input.length && input(i + 1).isDigit) then
        val start = i
        i += 1

        while i < input.length && input(i).isDigit do
          i += 1

        if i < input.length && input(i) == '.' then
          i += 1

          if i >= input.length || !input(i).isDigit then
            return Left("Invalid floating point number")

          while i < input.length && input(i).isDigit do
            i += 1

        result += Token(input.substring(start, i))

      else if i + 1 < input.length &&
        Set(">=", "<=", "!=").contains(input.substring(i, i + 2)) then
        result += Token(input.substring(i, i + 2))
        i += 2

      else if Set('>', '<', '=', '(', ')', '[', ']', ',').contains(c) then
        result += Token(c.toString)
        i += 1

      else
        return Left(s"Unexpected character: $c")

    Right(result.result())

  private class Parser(tokens: List[Token]):

    private var position = 0

    def isEnd: Boolean =
      position >= tokens.size

    def current: String =
      if isEnd then "<EOF>"
      else tokens(position).value

    private def consume(): String =
      val value = current
      position += 1
      value

    private def accept(value: String): Boolean =
      if current.equalsIgnoreCase(value) then
        consume()
        true
      else false

    private def expect(value: String): Either[String, Unit] =
      if accept(value) then Right(())
      else Left(s"Expected '$value', got '$current'")

    def parseExpression(): Either[String, RawExpr] =
      parseOr()

    // or has the lowest precedence
    private def parseOr(): Either[String, RawExpr] =
      parseAnd().flatMap { first =>
        def loop(left: RawExpr): Either[String, RawExpr] =
          if accept("or") then
            parseAnd().flatMap(right =>
              loop(RawExpr.Or(left, right))
            )
          else Right(left)

        loop(first)
      }

    // and has higher precedence
    private def parseAnd(): Either[String, RawExpr] =
      parsePrimary().flatMap { first =>
        def loop(left: RawExpr): Either[String, RawExpr] =
          if accept("and") then
            parsePrimary().flatMap(right =>
              loop(RawExpr.And(left, right))
            )
          else Right(left)

        loop(first)
      }

    private def parsePrimary(): Either[String, RawExpr] =
      if accept("(") then
        for
          expr <- parseExpression()
          _    <- expect(")")
        yield expr
      else
        parsePredicate()

    private def parsePredicate(): Either[String, RawExpr] =
      val field = consume()

      if !field.headOption.exists(c => c.isLetter || c == '_') then
        return Left(s"Expected field name, got '$field'")

      // segment "beta"
      if field.equalsIgnoreCase("segment") && current.startsWith("\"") then
        return parseString().map(RawExpr.InSegment(_))

      // version(appVersion) >= "2.1"
      if field.equalsIgnoreCase("version") && current == "(" then
        return for
          _       <- expect("(")
          name    =  consume()
          _       <- expect(")")
          op      <- parseCompareOp()
          version <- parseString()
        yield RawExpr.VersionCompare(name, op, version)

      if accept("contains") then return parseValue().map(RawExpr.Contains(field, _))
      if accept("startsWith") then return parseString().map(RawExpr.StringMatch(field, StringOp.StartsWith, _))
      if accept("endsWith") then return parseString().map(RawExpr.StringMatch(field, StringOp.EndsWith, _))
      if accept("matches") then return parseString().map(RawExpr.StringMatch(field, StringOp.Matches, _))

      if accept("in") then
        for
          _      <- expect("[")
          values <- parseValues()
          _      <- expect("]")
        yield RawExpr.In(field, values)

      else
        for
          operator <- parseCompareOp()
          value    <- parseValue()
        yield RawExpr.Compare(field, operator, value)

    private def parseCompareOp(): Either[String, CompareOp] =
      val op = current match
        case "="  => Some(Eq)
        case "!=" => Some(NotEq)
        case ">"  => Some(Gt)
        case ">=" => Some(Gte)
        case "<"  => Some(Lt)
        case "<=" => Some(Lte)
        case _    => None
      op match
        case Some(operator) =>
          consume()
          Right(operator)
        case None =>
          Left(s"Expected an operator (= != > >= < <= in contains startsWith endsWith matches), got '$current'")

    private def parseString(): Either[String, String] =
      parseValue().flatMap {
        case StringValue(value) => Right(value)
        case other              => Left(s"Expected a string in double quotes, got $other")
      }

    private def parseValues(): Either[String, List[Literal]] =
      if accept("]") then
        position -= 1
        Right(Nil)
      else
        parseValue().flatMap { first =>

          def loop(
                    acc: List[Literal]
                  ): Either[String, List[Literal]] =
            if accept(",") then
              parseValue().flatMap(v => loop(acc :+ v))
            else Right(acc)

          loop(List(first))
        }

    private def parseValue(): Either[String, Literal] =
      val token = consume()

      if token.startsWith("\"") && token.endsWith("\"") then
        Right(StringValue(token.substring(1, token.length - 1)))

      else if token.contains(".") then
        token.toDoubleOption
          .map(DoubleValue.apply)
          .toRight(s"Invalid Double: $token")

      else
        token.toIntOption
          .map(IntValue.apply)
          .toRight(s"Invalid value: $token")