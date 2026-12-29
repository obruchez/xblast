package org.bruchez.olivier.xblast.server

/** What the hub tells about the people and the matches, for the journal of the server. Names and
  * codes of rooms, never an address.
  */
enum Event:
  /** The server started. */
  case Started

  /** Somebody has a name on the server now: a guest, or a player with an account. */
  case Came(name: String, account: Boolean)

  /** Somebody is gone, after so many seconds with a connection. */
  case Went(name: String, seconds: Int)

  /** Somebody is in a room. */
  case Entered(name: String, room: String)

  /** A match started in a room: its human players, and how many bots. */
  case MatchStarted(room: String, players: Vector[String], bots: Int)

  /** The match of a room ended after so many seconds, in its level number `levels`: it is `over`
    * (somebody won), all its players `left`, or the server `stopped` it.
    */
  case MatchEnded(room: String, seconds: Int, levels: Int, how: String)
