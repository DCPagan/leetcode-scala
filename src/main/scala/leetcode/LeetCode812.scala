package largesttrianglearea

import scala.collection.immutable.SortedMap
import scala.math.abs
import scala.math.atan2
import scala.math.hypot

type Point = (Double, Double)

object Solution:
  def angle(origin: Point, point: Point): Double =
    val (oX: Double, oY: Double) = origin
    val (pX: Double, pY: Double) = point
    atan2(pY - oY, pX - oX)

  def distance(origin: Point, point: Point): Double =
    val (oX: Double, oY: Double) = origin
    val (pX: Double, pY: Double) = point
    hypot(pY - oY, pX - oX)

  // Polar coordinates relative to an origin
  def polar(origin: Point, point: Point): Point =
    (angle(origin, point), distance(origin, point))

  // Polar coordinates relative to an origin, negating distance for sorting.
  def polar_(origin: Point, point: Point): Point =
    (angle(origin, point), -distance(origin, point))

  // Displacement vector from x to y
  def displacement(x: Point, y: Point): Point =
    val (a, b) = x
    val (c, d) = y
    (c - a, d - b)

  // Cross product of 2D vectors
  def determinant(x: Point, y: Point): Double =
    val (a, b) = x
    val (c, d) = y
    a * d - b * c

  /**
   * Cross-product of displacement vectors.  If the sign is positive, the angle
   * turns widdershins.  If zero, the angle is zero.  If negative, the angle
   * turns deosil.
   */
  def angleProxy(a: Point, b: Point, c: Point): Double =
    determinant(displacement(a, b), displacement(b, c))

  /**
   * Convex hull algorithm
   * cf. CLRS 33.3
   */
  def grahamScan(points: Iterable[Point]): List[Point] =
    val bottom: Point = points.min
    SortedMap(
      points
        .filter(_ != bottom)
        .groupBy(angle.curried(bottom))
        .toSeq: _*
      )
      .values
      .map(_.maxBy(distance.curried(bottom)))
      .foldLeft(List(bottom))((hull: List[Point], point: Point) =>
        hull match
          case h @ a :: b :: rest =>
            if angleProxy(b, a, point) > 0
            then point :: h
            else point :: b :: rest
          case h => point :: h)

  // Calculate the area of a triangle from the given points.
  def triangleArea(
    a: Point,
    b: Point,
    c: Point): Double =
    val (ax: Double, ay: Double) = a
    val (bx: Double, by: Double) = b
    val (cx: Double, cy: Double) = c
    abs(ax * (by - cy) + bx * (cy - ay) + cx * (ay - by)) / 2

  def toPoint(arr: Array[Int]): Point =
    arr match
      case Array(a, b) => (a.toDouble, b.toDouble)
      case _ => throw IllegalArgumentException(
        "Points must have 2 components.")

  /**
   * Find the area of the largest triangle from the given points.  Optimize by
   * filtering for the convex hull.
   *
   * @param pointArrays An array of points represented by an array of
   *   coordinates.
   * @return The area of the largest triangle.
   */
  def largestTriangleArea(pointArrays: Array[Array[Int]]): Double =
    val points: List[Point] = pointArrays.map(toPoint).toList
    val convexPolygon: List[Point] = grahamScan(points)
    convexPolygon.combinations(3)
      .collect(_ match
        case List(a, b, c) => triangleArea(a, b, c))
      .maxOption
      .getOrElse(0)
