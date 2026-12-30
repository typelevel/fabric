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

import java.io.{ByteArrayInputStream, IOException, InputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, NoSuchFileException, Path, Paths}
import scala.util.{Success, Try}

class JsonLinesSpec extends AnyWordSpec with Matchers {
  private class Input(content: String) extends ByteArrayInputStream(content.getBytes(StandardCharsets.UTF_8)) {
    var closed = false
    override def close(): Unit = closed = true
  }

  private def withFile[T](content: String)(f: Path => T): T = {
    val path = Files.createTempFile("fabric", ".jsonl")
    try {
      Files.write(path, content.getBytes(StandardCharsets.UTF_8))
      f(path)
    } finally Files.delete(path)
  }

  private val openFiles = Paths.get("/proc/self/fd")

  private def isOpen(path: Path): Boolean = openFiles.toFile.list().exists { fd =>
    Try(Files.readSymbolicLink(openFiles.resolve(fd))).toOption.contains(path)
  }

  "JsonParser.stream" should {
    "read a value per line from a path" in withFile("{\"a\": 1}\n{\"b\": \"\u00e9\"}\n") { path =>
      JsonParser.stream(path).toList should be(List(Success(obj("a" -> 1)), Success(obj("b" -> "\u00e9"))))
    }
    "read a last line without a newline, and Windows line ends" in {
      JsonParser.stream(new Input("1\r\n2\r\n3")).toList should be(List(Success(num(1)), Success(num(2)), Success(num(3))))
    }
    "give a bad line as a Failure and read on" in {
      val results = JsonParser.stream(new Input("{\"a\": 1}\n{\"a\": \nnot json\n{\"a\": 2}\n")).toList
      results.map(_.isSuccess) should be(List(true, false, false, true))
      results.last should be(Success(obj("a" -> 2)))
    }
    "skip blank lines" in {
      JsonParser.stream(new Input("\n1\n\n  \t\n2\n\n")).toList should be(List(Success(num(1)), Success(num(2))))
    }
    "read nothing from an empty input" in {
      val lines = JsonParser.stream(new Input(""))
      lines.hasNext should be(false)
      a[NoSuchElementException] should be thrownBy lines.next()
    }
    "read on without asking hasNext, and keep the line when it is asked twice" in {
      val lines = JsonParser.stream(new Input("1\n2\n"))
      lines.next() should be(Success(num(1)))
      lines.hasNext should be(true)
      lines.hasNext should be(true)
      lines.next() should be(Success(num(2)))
      lines.hasNext should be(false)
    }
    "read only as far as it is iterated" in {
      // Endless, so holding every line would never return
      val endless = new InputStream {
        private var i = 0
        override def read(): Int = {
          i += 1
          if (i % 2 == 0) '\n' else '7'
        }
      }
      JsonParser.stream(endless).take(3).toList should be(List.fill(3)(Success(num(7))))
    }
    "stop when closed and leave the caller's input open" in {
      val input = new Input("1\n2\n")
      val lines = JsonParser.stream(input)
      lines.next()
      lines.hasNext should be(true)
      lines.close()
      lines.hasNext should be(false)
      input.closed should be(false)
      JsonParser.stream(input).toList
      input.closed should be(false)
    }
    "close a file after its last line, or when closed before it" in withFile("1\n2\n") { path =>
      assume(Files.isDirectory(openFiles), "needs /proc")
      val read = JsonParser.stream(path)
      isOpen(path) should be(true)
      read.toList
      isOpen(path) should be(false)
      val stopped = JsonParser.stream(path)
      stopped.next()
      isOpen(path) should be(true)
      stopped.close()
      isOpen(path) should be(false)
      stopped.close()
    }
    "throw when the input can't be read" in {
      val broken = new InputStream {
        override def read(): Int = throw new IOException("broken")
      }
      an[IOException] should be thrownBy JsonParser.stream(broken).hasNext
      a[NoSuchFileException] should be thrownBy JsonParser.stream(Paths.get("no-such-file.jsonl"))
    }
  }
}
