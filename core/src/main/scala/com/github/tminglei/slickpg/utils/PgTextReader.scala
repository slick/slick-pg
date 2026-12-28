package com.github.tminglei.slickpg.utils

/**
 * Reads one level of the text that Postgres prints for arrays and composites, giving None for NULL.
 * Nested arrays and composites are returned as text, to be read in turn.
 */
private[slickpg] object PgTextReader {
  def readArray(text: String): List[Option[String]] = {
    val reader = new PgTextReader(text)
    reader.toEnd(reader.array())
  }

  def readComposite(text: String): List[Option[String]] = {
    val reader = new PgTextReader(text)
    reader.toEnd(reader.composite())
  }
}

private class PgTextReader(text: String) {
  private var pos = 0

  // array = [ bounds ] "{" [ element { "," element } ] "}"
  def array(): List[Option[String]] = {
    skipBounds()
    within('{', '}') {
      if (peek == '}') Nil else commaSeparated(element())
    }
  }

  // bounds = "[" any "="                   (such as [0:1]=, printed when the first index isn't 1)
  private def skipBounds(): Unit = if (peek == '[') {
    while (peek != '=') pos += 1
    skip('=')
  }

  // element = quoted | array | bare        (bare NULL is null)
  private def element(): Option[String] = peek match {
    case '"' => Some(quoted())
    case '{' => Some(textOf(array()))
    case _   => Some(bare("\"\\{},")).filterNot(_.equalsIgnoreCase("NULL"))
  }

  // composite = "(" field { "," field } ")"
  def composite(): List[Option[String]] = within('(', ')') {
    commaSeparated(field())
  }

  // field = quoted | bare | nothing        (nothing is null)
  private def field(): Option[String] = peek match {
    case ',' | ')' => None
    case '"'       => Some(quoted())
    case _         => Some(bare("\"\\(),"))
  }

  // quoted = '"' { '\' any | '""' | other } '"'
  private def quoted(): String = {
    val value = new StringBuilder
    skip('"')
    while (peek != '"' || nextIs('"')) {
      if (peek == '\\' || peek == '"') pos += 1
      value += peek
      pos += 1
    }
    skip('"')
    value.toString
  }

  // bare = one or more characters other than those in `end`
  private def bare(end: String): String = {
    val value = textOf(while (end.indexOf(peek) < 0) pos += 1)
    if (value.isEmpty) fail("a value") else value
  }

  // ---- helpers ----

  def toEnd[A](read: => A): A = {
    val result = read
    if (pos < text.length) fail("the end") else result
  }

  private def within[A](open: Char, close: Char)(read: => A): A = {
    skip(open)
    val result = read
    skip(close)
    result
  }

  private def commaSeparated[A](read: => A): List[A] = {
    val items = List.newBuilder[A]
    items += read
    while (peek == ',') {
      pos += 1
      items += read
    }
    items.result()
  }

  private def textOf(read: => Any): String = {
    val start = pos
    read
    text.substring(start, pos)
  }

  private def peek: Char = if (pos < text.length) text.charAt(pos) else fail("more text")

  private def nextIs(char: Char): Boolean = pos + 1 < text.length && text.charAt(pos + 1) == char

  private def skip(char: Char): Unit = if (peek == char) pos += 1 else fail(s"'$char'")

  private def fail(expected: String): Nothing =
    throw new IllegalArgumentException(s"Expected $expected at position $pos: $text")
}
