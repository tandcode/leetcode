import unittest
from statistics import mean
from typing import List

from parameterized import parameterized


class Solution:
    def hIndex(self, citations: List[int]) -> int:
        h_ind = len(citations)
        for c in sorted(citations):
            if c < h_ind:
                h_ind -= 1
        return h_ind


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[3, 0, 6, 1, 5], 3],
        [[0, 1, 3, 5, 6], 3],
        [[1, 3, 1], 1],
        [[0, 0], 0],
    ])
    def test(self, nums, expected):
        s = Solution()
        act = s.hIndex(nums)
        self.assertEqual(expected, act)
