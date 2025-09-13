import unittest
from typing import List
from parameterized import parameterized


class Solution:
    def maxProfit(self, prices: List[int]) -> int:
        a_min = prices[0]
        a_max = prices[-1]
        i = 0
        j = len(prices) - 1
        while i < j:
            if prices[i] < a_min:
                a_min = prices[i]
            if prices[j] > a_max:
                a_max = prices[j]
            if prices[i + 1] - a_min > a_max - prices[j - 1]:
                j -= 1
            else:
                i += 1
        return a_max - a_min if a_max > a_min else 0


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[7, 1, 5, 3, 6, 4], 5],
        [[7, 6, 4, 3, 1], 0],
        [[1], 0],
        [[1, 4, 2], 3],
        [[2, 1, 4], 3],
        [[2, 6, 1, 4], 4],
        [[3, 3, 5, 0, 0, 3, 1, 4], 4],
    ])
    def test(self, nums, expected):
        s = Solution()
        act = s.maxProfit(nums)
        self.assertEqual(expected, act)
