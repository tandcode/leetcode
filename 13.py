import unittest
from typing import List

from parameterized import parameterized


class Solution:
    def romanToInt(self, s: str) -> int:
        nums = {
            'I' : 1,
            'V' : 5,
            'X' : 10,
            'L' : 50,
            'C' : 100,
            'D' : 500,
            'M' : 1000,
        }
        i = 0
        res = 0
        while (i < len(s)):
            let1 = s.split()


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[2, 1, 2], 1],
        [[2, 3, 1, 1, 4], 2],
        [[2, 3, 0, 1, 4], 2],
        [[0], 0],
    ])
    def test(self, nums, expected):
        s = Solution()
        act = s.jump(nums)
        self.assertEqual(expected, act)
