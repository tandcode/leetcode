import math
import unittest
from collections import deque
from typing import List
from parameterized import parameterized


class Solution:
    def rotate(self, nums: List[int], k: int) -> None:
        l = len(nums)
        kk = k % l
        if kk == 0:
            return
        iters = math.gcd(l, kk)
        end = l // iters
        r1 = range(iters)
        for j in r1:
            cache = nums[l - kk + j]
            r2 = range(end)
            for i in r2:
                p = i * kk % l + j
                cache, nums[p] = nums[p], cache


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[1, 2, 3, 4, 5, 6, 7], 3, [5, 6, 7, 1, 2, 3, 4]],
        [[-1, -100, 3, 99], 2, [3, 99, -1, -100]],
        [[1, 2, 3, 4, 5, 6], 4, [3, 4, 5, 6, 1, 2]],
    ])
    def test(self, nums, n, exp_nums):
        s = Solution()
        s.rotate(nums, n)
        self.assertEquals(exp_nums, nums)
