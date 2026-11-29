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

package spec

import fabric._
import fabric.dsl._
import fabric.io._
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class NativeParsingSpec extends AnyWordSpec with Matchers {
  "Native Parsing" should {
    "parse basic Properties" in {
      val json = JsonParser("test.properties=yes", Format.Properties)
      json should be(obj("test" -> obj("properties" -> "yes")))
    }
    "parse JSON" in {
      JsonParser("""{"name": "fabric", "values": [1, 2.5, true, null]}""") should be(
        obj("name" -> "fabric", "values" -> arr(1, NumDec(BigDecimal("2.5")), true, Null))
      )
    }
    "parse a json literal" in {
      json"""{"name": "literal"}""" should be(obj("name" -> "literal"))
    }
    "refuse YAML, XML and HOCON, which it has no parser for" in {
      a[RuntimeException] should be thrownBy JsonParser("test: yes", Format.Yaml)
      a[RuntimeException] should be thrownBy JsonParser("<test>yes</test>", Format.XML)
      a[RuntimeException] should be thrownBy JsonParser("""test.hocon = "yes"""", Format.Hocon)
    }
    "write strings as the JVM does" in {
      JsonFormatter.Compact(obj("s" -> "a/b\u00e9\t\"\\")) should be("{\"s\":\"a\\/b\\u00E9\\t\\\"\\\\\"}")
      JsonFormatter.Compact(Str("\ud83d\ude00 \ud83d")) should be("\"\\uD83D\\uDE00 \\uFFFD\"")
    }
    "read back what it writes" in {
      val json = obj(
        "text" -> "line\nbreak \u0001 \u00e9 \ud83d\ude00",
        "big" -> NumDec(BigDecimal("123456789012345678901234567890.5")),
        "nested" -> arr(obj("a" -> 1), obj("b" -> false))
      )
      JsonParser(JsonFormatter.Compact(json)) should be(json)
      JsonParser(JsonFormatter.Default(json)) should be(json)
    }
    "parse a file and its lines" in {
      val path = Files.createTempFile("fabric-native", ".json")
      try {
        Files.write(path, "{\"a\": 1}\n{\"b\": \"\u00e9\"}".getBytes(StandardCharsets.UTF_8))
        JsonParser.lines(path) should be(List(obj("a" -> 1), obj("b" -> "\u00e9")))
        Files.write(path, "{\"c\": [1, 2]}".getBytes(StandardCharsets.UTF_8))
        JsonParser(path) should be(obj("c" -> arr(1, 2)))
        JsonParser(path.toFile, Format.Json) should be(obj("c" -> arr(1, 2)))
      } finally {
        Files.deleteIfExists(path)
        ()
      }
    }
  }
}
