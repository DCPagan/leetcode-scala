// cf. https://leetcode.com/problems/count-mentions-per-user
package countmentionsperuser

import scala.util.matching.Regex

enum Mentions:
  case All
  case Here
  case Users(ids: List[Int])

import Mentions._

enum Event:
  case MessageEvent(timestamp: Int, mentions: Mentions)
  case OfflineEvent(timestamp: Int, user: Int)

import Event._

def isMessage(event: Event): Boolean =
  event match
    case MessageEvent(_, _) => true
    case OfflineEvent(_, _) => false

def isOffline(event: Event): Boolean =
  event match
    case MessageEvent(_, _) => false
    case OfflineEvent(_, _) => true

val userId: Regex = raw"id(\d+)".r

def scanUser(user: String): Option[Int] =
  user match
    case userId(id) =>
      try
        Some(Integer.parseInt(id))
      catch
        case e: NumberFormatException => None
    case _ => None

def scanUsers(s: String): Option[List[Int]] =
  val users: List[String] = s.split(" ").toList
  if users.forall(userId matches _)
  then Some(
    for
      user <- users
      id <- scanUser(user)
    yield id)
  else None

def scanInt(s: String): Option[Int] =
  try
    Some(Integer.parseInt(s))
  catch
    case e: NumberFormatException => None

def parseMentions(users: String): Option[Mentions] =
  users match
    case "ALL" => Some(All)
    case "HERE" => Some(Here)
    case _ =>
      for
        ids <- scanUsers(users)
      yield Users(ids)

def parseEvent(event: List[String]): Option[Event] =
  event match
    case Nil => None
    case List("MESSAGE", ts, ms) =>
      for
        timestamp <- scanInt(ts)
        mentions <- parseMentions(ms)
      yield MessageEvent(timestamp, mentions)
    case List("OFFLINE", ts, u) =>
      for
        timestamp <- scanInt(ts)
        user <- scanInt(u)
      yield OfflineEvent(timestamp, user)
    case _ => None

def parseEvents(events: List[List[String]]): List[Event] =
  for
    e <- events
    event <- parseEvent(e)
  yield event

def partitionEvents(events: List[Event]): (List[MessageEvent], List[OfflineEvent]) =
  events.foldRight((Nil, Nil))(
    (event: Event, ls: (List[MessageEvent], List[OfflineEvent])) =>
      val (messages: List[MessageEvent], offlines: List[OfflineEvent]) = ls
      event match
        case m @ MessageEvent(_, _) => (m :: messages, offlines)
        case o @ OfflineEvent(_, _) => (messages, o :: offlines))

def offlineTimes(userRange: Range, offlines: List[OfflineEvent]): Array[Set[Int]] =
  userRange
    .map(offlines
      .groupMap(_.user)(_.timestamp)
      .transform((_, timestamps) => timestamps.toSet)
      .withDefaultValue(Set.empty))
    .toArray

def processMentions(
  offlines: Array[Set[Int]],
  userMentions: Array[Int],
  timestamp: Int,
  mentions: Mentions)
  : Unit = mentions match
    case All => userMentions.mapInPlace(_ + 1):Unit
    case Here =>
      for
        (user, count) <- 0 until userMentions.size zip userMentions
        if offlines(user) forall (ts => !(ts until ts + 60 contains timestamp))
      do userMentions.update(user, count + 1)
    case Users(ids) =>
      for
        id <- ids
      do userMentions.update(id, userMentions(id) + 1)

object Solution:
  def countMentions(numberOfUsers: Int, es: List[List[String]]): Array[Int] =
    // Get each user's offline times.
    val events: List[Event] = parseEvents(es)
    val (messages: List[MessageEvent], offlines: List[OfflineEvent]) =
      partitionEvents(events)
    val userRange: Range = 0 until numberOfUsers
    val userOfflineTimes: Array[Set[Int]] = offlineTimes(userRange, offlines)
    val userMentions = Array.fill(numberOfUsers)(0)
    messages.foreach(m => processMentions(
      userOfflineTimes, userMentions, m.timestamp, m.mentions))
    userMentions
