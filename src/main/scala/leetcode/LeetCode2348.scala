// cf. https://leetcode.com/problems/count-mentions-per-user
package numberofzerofilledsubarrays

object Solution:
  def zeroFilledSubarray(nums: Array[Int]): Long =
    nums
      .foldLeft((0L, 0L))((t: (Long, Long), i: Int) =>
        val (c: Long, total: Long) = t
        if i == 0
        then
          val count: Long = c + 1
          (count, total + count) 
        else (0L, total))
      ._2
