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

import fabric.{Arr, Bool, Json, Null, NumDec, NumInt, Obj, Str}

case class JsonFormatter(config: JsonFormatterConfig) extends Formatter {
  override def format: Format = Format.Json

  def apply(value: Json): String = {
    val b = new java.lang.StringBuilder
    write(value, 0, b)
    b.toString
  }

  // into one builder, where each level and each entry made a String of its own
  private def write(value: Json, depth: Int, b: java.lang.StringBuilder): Unit = {
    value match {
      case Arr(v, _) =>
        b.append('[')
        var first = true
        v.foreach { value =>
          b.append(if (first) "" else ",")
          first = false
          b.append(config.newLine()).append(config.indent(depth + 1))
          write(value, depth + 1, b)
        }
        b.append(config.newLine()).append(config.indent(depth)).append(']')
      case Bool(v, _) => b.append(v)
      case Null => b.append("null")
      case NumInt(n, _) => b.append(n)
      case NumDec(n, _) => b.append(n.toString())
      case Obj(map) =>
        b.append('{')
        var first = true
        map.foreach { case (key, value) =>
          b.append(if (first) "" else ",")
          first = false
          b.append(config.newLine())
            .append(config.indent(depth + 1))
            .append(config.encodeString(key))
            .append(config.keyValueSeparator())
          write(value, depth + 1, b)
        }
        b.append(config.newLine()).append(config.indent(depth)).append('}')
      case Str(s, _) => b.append(config.encodeString(s))
    }
    ()
  }
}

object JsonFormatter {
  lazy val Default: JsonFormatter = JsonFormatter(
    JsonFormatterConfig.Standard()
  )
  lazy val Compact: JsonFormatter = JsonFormatter(JsonFormatterConfig.Compact)
}
