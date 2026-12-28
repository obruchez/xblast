package org.bruchez.olivier.xblast.client

/** Names for the guests who did not choose one: two words, as "Brave Otter". Two visitors with the
  * same default name cannot both connect, so each browser gets a name of its own.
  */
object Nicknames:

  val First: Vector[String] = Vector(
    "Brave", "Quick", "Lucky", "Sly", "Calm", "Bold", "Wild", "Jolly", "Happy", "Sleepy",
    "Speedy", "Clever", "Mighty", "Tiny", "Giant", "Silent", "Loud", "Red", "Blue", "Green",
    "Golden", "Silver", "Fuzzy", "Dizzy", "Grumpy", "Merry", "Proud", "Swift", "Sneaky", "Shiny",
    "Crazy", "Fierce", "Gentle", "Hungry", "Icy", "Sunny", "Stormy", "Rusty", "Royal", "Cosmic"
  )

  val Second: Vector[String] = Vector(
    "Otter", "Badger", "Fox", "Wolf", "Bear", "Tiger", "Panda", "Koala", "Lynx", "Hawk",
    "Eagle", "Owl", "Raven", "Falcon", "Heron", "Shark", "Whale", "Dolphin", "Seal", "Crab",
    "Turtle", "Lizard", "Gecko", "Cobra", "Frog", "Toad", "Newt", "Mole", "Hedgehog", "Rabbit",
    "Hare", "Squirrel", "Beaver", "Moose", "Bison", "Yak", "Llama", "Camel", "Zebra", "Marmot"
  )

  /** All the names that can come out. */
  def all: Vector[String] = for a <- First; b <- Second yield s"$a $b"

  /** @param random
    *   a number from 0 to its argument, the argument not included
    */
  def pick(random: Int => Int): String =
    s"${First(random(First.length))} ${Second(random(Second.length))}"
