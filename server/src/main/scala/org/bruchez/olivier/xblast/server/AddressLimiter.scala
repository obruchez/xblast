package org.bruchez.olivier.xblast.server

import scala.collection.mutable

/** How many connections each address has, and how fast new ones come: one address cannot take the
  * whole server, or try passwords without end.
  *
  * Nothing about an address is written anywhere. It is forgotten when its connections are closed
  * and its minute is over.
  *
  * @param maxOpen
  *   the connections that one address can have at the same time
  * @param maxNewPerMinute
  *   the connections that one address can ask for in one minute
  * @param now
  *   milliseconds
  */
final class AddressLimiter(
    maxOpen: Int,
    maxNewPerMinute: Int,
    now: () => Long = () => System.currentTimeMillis
):
  import AddressLimiter.*

  private val open = mutable.Map.empty[String, Int]
  // for each address: when its minute started, and what it asked for since
  private val recent = mutable.Map.empty[String, (Long, Int)]

  /** A new connection is asked for: true if the address can have it. The question counts, also when
    * the answer is no.
    */
  def allow(address: String): Boolean = synchronized {
    val time = now()
    if recent.size >= MaxKnown then recent.filterInPlace((_, minute) => time - minute._1 < Minute)
    val (since, count) =
      recent.get(address).filter((s, _) => time - s < Minute).getOrElse((time, 0))
    // a table that is full of other addresses: nobody new for a moment
    if count == 0 && recent.size >= MaxKnown then false
    else
      recent(address) = (since, math.min(count + 1, maxNewPerMinute + 1))
      count < maxNewPerMinute && open.getOrElse(address, 0) < maxOpen
  }

  /** The connection is there: false if the address has too many now. Only a connection that got
    * true is counted, and must be given back with `closed`.
    */
  def opened(address: String): Boolean = synchronized {
    val count = open.getOrElse(address, 0)
    if count >= maxOpen then false
    else
      open(address) = count + 1
      true
  }

  def closed(address: String): Unit = synchronized {
    open.get(address).foreach { count =>
      if count <= 1 then open.remove(address) else open(address) = count - 1
    }
  }

  /** The addresses that the limiter knows now. */
  def known: Int = synchronized((open.keySet ++ recent.keySet).size)

object AddressLimiter:
  val Minute = 60000L

  /** the addresses that are remembered for their minute, at most */
  val MaxKnown = 20000
