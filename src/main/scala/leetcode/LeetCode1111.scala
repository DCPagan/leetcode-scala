package maximum_nesting_depth_of_two_valid_parentheses_strings

import scala.math.max

// Fixed point of the list functor.
case class VPS(seq: List[VPS])

case class VPSBuilder(
  current: VPS,
  levels: List[VPS]
)

extension (vps: VPS)
  def show: String =
    val VPS(seq) = vps
    seq.foldLeft("")((str: String, x: VPS) => s"(${x.show})${str}")
  def ++(that: VPS) = 
    val VPS(s) = vps
    val VPS(t) = that
    VPS(s ++ t)

// F comonad of the list functor.
case class VPSF[A](a: A, seq: List[VPSF[A]])
case class VPSMetrics(depth: Int, length: Int, seq: List[VPSMetrics])

enum Paren:
  case L, R

import Paren._

def toParen(c: Char): Option[Paren] = c match
  case '(' => Some(L)
  case ')' => Some(R)
  case _ => None

def toParens(s: String): Option[List[Paren]] =
  s.toList.foldRight(Some(Nil))((c: Char, acc: Option[List[Paren]]) =>
    for
      l: List[Paren] <- acc
      p: Paren <- toParen(c)
    yield p :: l)

def fromParen(p: Paren): Char = p match
  case L => '('
  case R => ')'

def fromParens(l: Iterable[Paren]): String =
  l.map(fromParen).mkString

def buildVPS(builder: VPSBuilder): Option[VPS] =
  val VPSBuilder(current, levels) = builder
  levels match
    case Nil => Some(current)
    case _ => None

def uncons[A](l: List[A]): Option[(A, List[A])] = l match
  case Nil => None
  case h :: t => Some((h, t))

def toVPS(str: String): Option[VPS] =
  val emptyVPS = VPS(Nil)
  val emptyBuilder: VPSBuilder = VPSBuilder(emptyVPS, Nil)
  for
    seq: List[Paren] <- toParens(str)
    builder: VPSBuilder <- seq.foldRight(Some(emptyBuilder))(
      (c: Paren, builder: Option[VPSBuilder]) =>
        for
          VPSBuilder(current, levels) <- builder
          build: VPSBuilder <- c match
            case L =>
              for (VPS(seq), t) <- uncons(levels)
              yield VPSBuilder(VPS(current :: seq), t)
            case R => Some(VPSBuilder(emptyVPS, current :: levels))
        yield build)
    vps: VPS <- buildVPS(builder)
  yield vps

def unfixVPS(vps: VPS): List[VPS] =
  val VPS(seq) = vps
  seq

def cataVPS[A](alg: List[A] => A)(vps: VPS): A =
  def go(v: VPS): A =
    alg
      .compose((seq: List[VPS]) => seq.map(go))
      .compose(unfixVPS)(v)
  go(vps)

def paraVPS[A](alg: List[(VPS, A)] => A)(vps: VPS): A =
  def go(v: VPS): A =
    alg
      .compose((seq: List[VPS]) => seq.map((v: VPS) => (v, go(v))))
      .compose(unfixVPS)(v)
  go(vps)

def zygoVPS[A, B](f: List[A] => A, g: List[(A, B)] => B)(vps: VPS): B =
  cataVPS((l: List[(A, B)]) => (f(l.map(_._1)), g(l)))(vps)._2

def depth(vps: VPS): Int =
  def depthAlg(seq: List[Int]): Int =
    seq.foldLeft(0)((a: Int, b: Int) => max(a, b + 1))
  cataVPS(depthAlg)(vps)

def withMetrics(vps: VPS): VPSF[(Int, Int)] =
  def withMetricsAlg(seq: List[VPSF[(Int, Int)]]): VPSF[(Int, Int)] =
    val (depth, length) = seq
      .foldLeft((0, 0))((acc: (Int, Int), v: VPSF[(Int, Int)]) =>
        val (d, l) = acc
        val VPSF[(Int, Int)]((depth, length), seq) = v
        (max(d, depth + 1), length + l + 2))
    VPSF((depth, length), seq)
  cataVPS(withMetricsAlg)(vps)

def depthSplit(vps: VPSF[(Int, Int)]): (List[Int]) =
  val VPSF((depth, _), _): VPSF[(Int, Int)] = vps
  def splitGo(vps: VPSF[(Int, Int)]): List[Int] =
    val VPSF((d, l), seq): VPSF[(Int, Int)] = vps
    if d > depth / 2
    then seq.flatMap(0 +: splitGo(_) :+ 0)
    else List.fill(l)(1)
  splitGo(vps)

object Solution:
  def maxDepthAfterSplit(seq: String): Array[Int] =
    val Some(vps) = toVPS(seq): @unchecked
    depthSplit(withMetrics(vps)).toArray