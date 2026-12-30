/*
 * Copyright (c) 2021 Typelevel
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package fabric.io

import fabric.Json

import java.io.{BufferedReader, InputStream, InputStreamReader}
import java.nio.charset.StandardCharsets
import scala.annotation.tailrec
import scala.util.Try

/**
  * JSON Lines (one JSON value per line, UTF-8) read as it is iterated, holding one line at a time. A line that isn't
  * valid JSON is a Failure and the lines after it are still read. Blank lines are skipped. A failure to read the input
  * itself is thrown.
  *
  * It can be iterated once. The input is closed after the last line or by `close()`, if it was opened here.
  */
final class JsonLines private[io] (input: InputStream, closeInput: Boolean)
    extends Iterator[Try[Json]]
    with AutoCloseable {
  private val reader = new BufferedReader(new InputStreamReader(input, StandardCharsets.UTF_8))
  private var line: String = _
  private var closed = false

  @tailrec
  override def hasNext: Boolean =
    if (line != null) {
      true
    } else if (closed) {
      false
    } else {
      line = reader.readLine()
      if (line == null) close()
      else if (line.forall(_.isWhitespace)) line = null
      hasNext
    }

  override def next(): Try[Json] = {
    if (!hasNext) throw new NoSuchElementException("No more lines")
    val content = line
    line = null
    Try(JsonParser(content, Format.Json))
  }

  override def close(): Unit = if (!closed) {
    closed = true
    line = null
    if (closeInput) reader.close()
  }
}
