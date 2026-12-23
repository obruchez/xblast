package org.bruchez.olivier.xblast.server

import java.security.SecureRandom

class PasswordsSuite extends munit.FunSuite:

  private val random = new SecureRandom
  private val cheap = Passwords.Cost(64, 1)

  test("a password is checked against its hash, and the hash does not say the password") {
    val kept = Passwords.hash("correct horse", random)
    assert(kept.startsWith("argon2id$19456$2$"), kept)
    assert(!kept.contains("correct"))
    assert(Passwords.verify("correct horse", kept))
    assert(!Passwords.verify("correct horsf", kept))
    assert(!Passwords.verify("", kept))
    // the same password twice: another salt, another hash
    val again = Passwords.hash("correct horse", random)
    assertNotEquals(again, kept)
    assert(Passwords.verify("correct horse", again))
  }

  test("letters of any language, and a hash with another cost") {
    val password = "p\u00e4ssw\u00f6rd \u5bc6\u7801"
    val kept = Passwords.hash(password, random, cheap)
    assert(kept.startsWith("argon2id$64$1$"))
    assert(Passwords.verify(password, kept))
    assert(!Passwords.verify("passw\u00f6rd \u5bc6\u7801", kept))
  }

  test("a text that is not a hash is never right, and never asks for much work") {
    val kept = Passwords.hash("correct horse", random, cheap)
    val parts = kept.split('$')
    val wrong = Seq(
      "",
      "correct horse",
      "argon2id",
      kept + "$x",
      kept.replace("argon2id", "argon2i"),
      parts.updated(1, "999999999").mkString("$"),
      parts.updated(1, "1").mkString("$"),
      parts.updated(1, "abc").mkString("$"),
      parts.updated(2, "1000").mkString("$"),
      parts.updated(2, "0").mkString("$"),
      parts.updated(3, "!!!").mkString("$"),
      parts.updated(3, "").mkString("$"),
      parts.updated(4, "!!!").mkString("$"),
      parts.updated(4, "").mkString("$"),
      parts.updated(4, parts(4).dropRight(2)).mkString("$")
    )
    val start = System.nanoTime
    for text <- wrong do assert(!Passwords.verify("correct horse", text), text)
    assert(System.nanoTime - start < 5e9)
  }

  test("the length of a new password") {
    assertEquals(Passwords.problem("1234567"), Some("the password must have 8 to 64 characters"))
    assertEquals(Passwords.problem("12345678"), None)
    assertEquals(Passwords.problem("x" * 64), None)
    assert(Passwords.problem("x" * 65).nonEmpty)
  }
