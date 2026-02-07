package torab

import cats.effect.IO
import tyrian.Html.*
import tyrian.*
import tyrian.cmds.Logger
import tyrian.http.{Decoder, Http, Request}

import scala.scalajs.js
import scala.scalajs.js.annotation.*
import scala.util.Random
import concurrent.duration.DurationInt

val toasterDuration = 3000.0

@JSExportTopLevel("TyrianApp")
object minibeta extends TyrianIOApp[Msg, Model]:

  def router: Location => Msg =
    loc => Msg.NewHash(loc.locationDetails.hash.getOrElse("").drop(1))


  def init(flags: Map[String, String]): (Model, Cmd[IO, Msg]) =
    val choices = "ABCDEFG"
    (State(fromWords(Array(), choices), Array(), "", false, false, 0, new js.Date().valueOf(), Array()), HttpHelper.getWordList("svenska") |+| Logger.info(s"${flags}"))

  def update(m: Model): Msg => (Model, Cmd[IO, Msg]) =
    case Msg.NoOp => (m, Cmd.None)
    case Msg.Delete =>
      (
        m.copy(current =
          m.current.substring(0, Math.max(0, m.current.length - 1))
        ),
        Cmd.None
      )
    case Msg.Shuffle =>
      (
        m.copy(
          rules = m.rules.copy(choices =
            val shuffled = Random(m.seed)
              .shuffle(m.rules.choices.take(3) + m.rules.choices.drop(4))
              .mkString
            shuffled.take(3) + m.rules.choices.substring(3, 4) + shuffled.drop(3)
          ),
          seed = m.seed + 1
        ),
        Cmd.None
      )
    case Msg.Enter =>
      val newM = m.copy(current = "")
      (
        if m.current.length < 4 then
          toast("Ordet måste vara minst 4 bokstäver")(newM)
        else if !m.current.contains(m.rules.choices.charAt(3)) then
          toast("Mittenbokstaven måste användas")(newM)
        else if m.scores.contains(m.current) then
          toast("Redan hittat ord")(newM)
        else if m.rules.validWords.contains(m.current.toUpperCase) then
          toast(s"${m.current.length} poäng: ${m.current}")(newM.copy(scores = m.scores.appended(m.current)))
        else toast("Inte ett godkänt ord")(newM),
        Cmd.None
      )
    case Msg.AddLetter(c) =>
      (m.copy(current = m.current.appended(c)), Cmd.None)
    case Msg.ShowRankings => (m.copy(showRankings = true), Cmd.None)
    case Msg.HideRankings => (m.copy(showRankings = false), Cmd.None)
    case Msg.ShowWords    => (m.copy(showWords = true), Cmd.None)
    case Msg.HideWords    => (m.copy(showWords = false), Cmd.None)
    case Msg.Tick(newTime) => (m.copy(time = newTime, toasters =
      m.toasters.filter(_.showUntil >= newTime)), Cmd.None)
    case Msg.LoadError(msg) => (toast(s"Fel vid inladdning av ordlista: ${msg}")(m), Cmd.None)
    case Msg.NewWordList(words) => (toast("Laddade in ordlista")(m.copy(rules = fromWords(words, m.rules.choices))), Cmd.None)
    case Msg.NewHash(choices) => (m.copy(fromWords(m.rules.allWords,
      if choices.toSet.size == 7 then
        choices.toUpperCase
      else
        m.rules.choices
    )), Cmd.None)

  def view(m: Model): Html[Msg] =
    div(
      viewStatus(m),
      viewToasters(m),
      div(`class` := "spell-wrap")(
        div(`class` := "spell")(div(if m.current.nonEmpty then m.current else "-"))
      ),
      viewChoices(m.rules.choices),
      viewControls(),
    )

  def subscriptions(model: Model): Sub[IO, Msg] =
    Sub.every[IO](1.second, "clock-ticks").map(_.valueOf()).map(Msg.Tick.apply)


def toast(text: String): Model => Model =
  m => m.copy(toasters = m.toasters.appended(Toaster(text, m.time + toasterDuration)))

def viewChoices(cs: String): Html[Msg] =
  val choiceRows = List(cs.slice(0, 2), cs.slice(2, 5), cs.slice(5, 7))
  div(`class` := "choice-wrap")(
    div(`class` := "choice-grid")(
      choiceRows.map(r =>
        div(`class` := "choice-row")(
          r.map(c => div(`class` := "choice")(div(onClick(Msg.AddLetter(c)))(c.toString))).toList
        )
      )
    )
  )

def viewControls(): Html[Msg] =
  div(`class` := "control-wrap")(
    div(`class` := "control-row")(
      List(
        div(onClick(Msg.Delete))("Sudda"),
        div(onClick(Msg.Shuffle))("Blanda"),
        div(onClick(Msg.Enter))("Skicka")
      ).map(d => div(`class` := "control")(d))
    )
  )

def viewStatus(m: Model): Html[Msg] =
  div(`class` := "status-wrap")(
    div(`class` := "status-row")(
      div(s"Poäng: ${m.scores.map(_.length).sum()} (av ${m.rules.maxPoints}), Ord: ${m.scores.map(_.toLowerCase.capitalize).mkString(" ")}")
    )
  )


def viewToasters(m: Model): Html[Msg] =
  div(`class` := "toaster-wrap")(
    div(`class` := "status-row")(
      m.toasters.map(_.text).map(t => div()(t)).toList
    )
  )


case class Toaster(
    text: String,
    showUntil: Double,
)

case class Rules(
    allWords: Array[String],
    validWords: Set[String],
    choices: String,
    maxPoints: Int,
)

def fromWords(words: Array[String], choices: String): Rules =
  val validChars = choices.toSet
  assert(validChars.size == 7)
  val validWords = words.map(_.toUpperCase).filter(_.toUpperCase.toSet.subsetOf(validChars)).filter(_.length >= 4)
  val maxPoints = validWords.map(_.length).sum()
  Rules(words, validWords.toSet, choices, maxPoints)

case class State(
    rules: Rules,
    scores: Array[String],
    current: String,
    showRankings: Boolean,
    showWords: Boolean,
    seed: Int,
    time: Double,
    toasters: Array[Toaster],
)

type Model = State

enum Msg:
  case NoOp, Delete, Shuffle, Enter, ShowRankings, HideRankings, ShowWords,
    HideWords
  case AddLetter(c: Char)
  case Tick(newTime: Double)
  case LoadError(err: String)
  case NewWordList(word: Array[String])
  case NewHash(hash: String)


def msgFromHttpResponse: Decoder[Msg] =
  Decoder[Msg](res => Msg.NewWordList(res.body.split("\n")), e => Msg.LoadError(e.toString))

val ranks: List[(Int, String)] = List(
  (0, "Beginner"),
  (2, "Good start"),
  (5, "Moving up"),
  (8, "Good"),
  (15, "Solid"),
  (25, "Nice"),
  (40, "Great"),
  (50, "Amazing"),
  (70, "Genius"),
  (100, "Queen Bee"),
)

object HttpHelper:
  def getWordList(language: String): Cmd[IO, Msg] =
    val url =
      s"/static/assets/${language}.txt"
    Http.send(Request.get(url), msgFromHttpResponse)
