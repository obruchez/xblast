package org.bruchez.olivier.xblast.server

import org.bruchez.olivier.xblast.protocol.Protocol

/** The ATP ranking of the XBlast players of the EPFL (made in 1994, used again by ATP-XBlast in
  * 2000), as "The XBlast Center" describes it:
  *
  *   - a new player gets 1000 points: the last 20 scores are set to 1000
  *   - every player who enters a game sets his points in play; when the game ends, all these points
  *     are given out again, in proportion to the number of levels that each player won
  *   - the ranking is the mean of the last 20 scores, with the weights 1/20, 3/20, 5/20, ...,
  *     39/20: the latest score counts most
  *   - the ranking is official after 10 games
  *
  * The points that a player sets in play are taken to be the ranking (for a new player it is the
  * same thing: 1000).
  *
  * The points are whole numbers of thousandths, so the result is the same everywhere, and no point
  * is lost or made when a game is settled.
  */
object Atp:

  /** how many scores count */
  val Slots = 20

  /** one point, in the unit of the scores */
  val Point = 1000

  /** the points of a new player */
  val Start: Int = 1000 * Point

  /** the games before a ranking is official */
  val OfficialGames: Int = Protocol.OfficialGames

  /** the largest score that is kept: no player can get near it in a real game */
  val MaxScore: Int = 1000000 * Point

  /** What the ranking of a player is made of.
    *
    * @param scores
    *   the last 20 scores, the oldest first, in thousandths of a point
    * @param games
    *   how many games were settled for this player
    */
  final case class Record(scores: Vector[Int], games: Int):
    require(scores.length == Slots && scores.forall(s => s >= 0 && s <= MaxScore) && games >= 0)

    /** The ranking, in thousandths of a point. */
    def ranking: Int =
      // the weights are 1, 3, ..., 39 twentieths, and their sum is 20
      val sum = scores.indices.foldLeft(0L)((acc, i) => acc + scores(i).toLong * (2 * i + 1))
      (sum / (Slots * Slots)).toInt

    /** The ranking in points, the way it is shown. */
    def points: Int = (ranking + Point / 2) / Point

    def official: Boolean = games >= OfficialGames

    /** The record after one more game. */
    def add(score: Int): Record = Record(scores.tail :+ math.min(score, MaxScore), games + 1)

  val New: Record = Record(Vector.fill(Slots)(Start), 0)

  /** The scores of a game: all the points in play, given out in proportion to the levels won.
    * Nothing if nobody won a level, or with less than two players: such a game does not count.
    *
    * @param stakes
    *   the points that each player sets in play
    * @param wins
    *   the levels that each player won
    */
  def scores(stakes: Vector[Int], wins: Vector[Int]): Option[Vector[Int]] =
    require(stakes.length == wins.length && stakes.forall(_ >= 0) && wins.forall(_ >= 0))
    val all = wins.foldLeft(0L)(_ + _)
    if stakes.length < 2 || all == 0 then None
    else
      val pool = stakes.foldLeft(0L)(_ + _)
      val parts = wins.map(w => pool * w / all)
      // what the divisions left over goes to those who were the nearest to one more
      val left = (pool - parts.sum).toInt
      val nearest = wins.indices.sortBy(i => (-(pool * wins(i) % all), i)).take(left).toSet
      Some(wins.indices.toVector.map(i => (parts(i) + (if nearest(i) then 1 else 0)).toInt))

  /** The records of the players after a game, or nothing if the game does not count. */
  def settle(records: Vector[Record], wins: Vector[Int]): Option[Vector[Record]] =
    scores(records.map(_.ranking), wins)
      .map(_.zip(records).map((score, record) => record.add(score)))
