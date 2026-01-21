package coordinatewithmaximumnetworkquality

import scala.math.floor
import scala.math.hypot

type Point = (Int, Int)

case class Tower(location: Point, quality: Int)

def toTower(a: Array[Int]): Tower = a match
  case Array(x, y, q) => Tower((x, y), q)

def displacement(a: Point, b: Point): Point =
  val (x1, y1) = a
  val (x2, y2) = b
  (x2 - x1, y2 - y1)

def distance(a: Point, b: Point): Double =
  val (x, y) = displacement(a, b)
  hypot(x.toDouble, y.toDouble)

def isReachable(radius: Int, location: Point, tower: Tower): Boolean =
  val (x, y) = displacement(tower.location, location)
  hypot(x, y) <= radius

def signalQuality(location: Point, tower: Tower): Int =
  floor(
    tower.quality.toDouble /
    (1.toDouble + distance(tower.location, location))).toInt

def signalQualitySum(
  radius: Int,
  towers: Iterable[Tower],
  location: Point): Int =
  towers.filter(isReachable.curried(radius)(location))
    .map(signalQuality.curried(location))
    .sum

object Solution:
  def bestCoordinate(towerArray: Array[Array[Int]], radius: Int): Array[Int] =
    val origin: Point = (0, 0)
    val towers: Array[Tower] = towerArray
      .map(toTower)
      .filter(_.quality > 0)
    val towerLocations: Array[Point] = towers.map(_.location)
    val minX: Int = towerLocations.map(_._1).minOption.getOrElse(0)
    val maxX: Int = towerLocations.map(_._1).maxOption.getOrElse(0)
    val minY: Int = towerLocations.map(_._2).minOption.getOrElse(0)
    val maxY: Int = towerLocations.map(_._2).maxOption.getOrElse(0)
    val locations: Seq[Point] = for
      x <- minX to maxX
      y <- minY to maxY
    yield (x, y)
    locations
      .maxByOption(signalQualitySum.curried(radius)(towers))
      .getOrElse(origin)
      .match
        case (x, y) => Array(x, y)
      
