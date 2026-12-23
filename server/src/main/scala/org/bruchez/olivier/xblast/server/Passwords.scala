package org.bruchez.olivier.xblast.server

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.Base64

import org.bouncycastle.crypto.generators.Argon2BytesGenerator
import org.bouncycastle.crypto.params.Argon2Parameters

import org.bruchez.olivier.xblast.protocol.Protocol

/** The passwords of the accounts: only a hash of them is kept (argon2id, with a salt for each
  * password). The text that is kept says how the hash was made, so the cost can be raised later
  * without losing the old passwords:
  *
  * {{{
  * argon2id$MEMORY$ITERATIONS$SALT$HASH
  * }}}
  */
object Passwords:

  val MinLength: Int = Protocol.MinPassword
  val MaxLength: Int = Protocol.MaxPassword

  /** How much work a hash is.
    *
    * @param memory
    *   in kilobytes
    */
  final case class Cost(memory: Int, iterations: Int)

  /** 19 megabytes and 2 passes: what OWASP asks for at least. */
  val Default: Cost = Cost(19456, 2)

  private val SaltBytes = 16
  private val HashBytes = 32
  private val Name = "argon2id"

  /** What is wrong with a new password, if anything. */
  def problem(password: String): Option[String] =
    Option.when(password.length < MinLength || password.length > MaxLength)(
      s"the password must have $MinLength to $MaxLength characters"
    )

  private def argon(password: String, salt: Array[Byte], cost: Cost): Array[Byte] =
    val parameters = new Argon2Parameters.Builder(Argon2Parameters.ARGON2_id)
      .withVersion(Argon2Parameters.ARGON2_VERSION_13)
      .withMemoryAsKB(cost.memory)
      .withIterations(cost.iterations)
      .withParallelism(1)
      .withSalt(salt)
      .build()
    val generator = new Argon2BytesGenerator
    generator.init(parameters)
    val out = new Array[Byte](HashBytes)
    generator.generateBytes(password.getBytes(UTF_8), out)
    out

  /** The text to keep for a password. */
  def hash(password: String, random: SecureRandom, cost: Cost = Default): String =
    val salt = new Array[Byte](SaltBytes)
    random.nextBytes(salt)
    val encoder = Base64.getEncoder.withoutPadding
    val parts = Seq(
      Name,
      cost.memory.toString,
      cost.iterations.toString,
      encoder.encodeToString(salt),
      encoder.encodeToString(argon(password, salt, cost))
    )
    parts.mkString("$")

  /** True if this is the password that the text was made from. A text that is not right is never
    * the hash of a password.
    */
  def verify(password: String, kept: String): Boolean =
    kept.split('$') match
      case Array(Name, memory, iterations, salt, hashed) =>
        try
          val cost = Cost(memory.toInt, iterations.toInt)
          // a text that was changed must not ask for hours of work
          val sane = cost.memory >= 8 && cost.memory <= (1 << 20) &&
            cost.iterations >= 1 && cost.iterations <= 16
          val decoder = Base64.getDecoder
          val expected = decoder.decode(hashed)
          val seed = decoder.decode(salt)
          // the time does not depend on where the first difference is
          sane && seed.length >= 8 && expected.length == HashBytes &&
          MessageDigest.isEqual(argon(password, seed, cost), expected)
        catch case _: IllegalArgumentException => false
      case _ => false
