import unittest
from typing import List
from parameterized import parameterized


class Solution:
    def maxProfit(self, prices: List[int]) -> int:
        i = 0
        start = -1
        sum = 0
        l = len(prices) - 1
        if l == 0:
            return sum
        if prices[0] <= prices[1]:
            start = prices[0]
        while i < l:
            if prices[i] > prices[i + 1]:
                if start != -1:
                    sum += prices[i] - start
                start = prices[i + 1]
            i += 1
        if prices[l - 1] <= prices[l] and start != -1:
            sum += prices[i] - start
        return sum


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[7, 1, 5, 3, 6, 4], 7],
        [[1, 2, 3, 4, 5], 4],
        [[7, 6, 4, 3, 1], 0],
        [[2, 2, 5], 3],
        [[1, 9, 6, 9, 1, 7, 1, 1, 5, 9, 9, 9], 25],
    ])
    def test(self, nums, expected):
        s = Solution()
        act = s.maxProfit(nums)
        self.assertEqual(expected, act)
