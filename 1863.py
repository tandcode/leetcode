import unittest
from logging.config import valid_ident
from typing import List

from parameterized import parameterized


class Solution:
    def subsetXORSum(self, nums: List[int]) -> int:
        res = 0
        curr = 0

        def backtrack(i):
            nonlocal curr, res
            if i == len(nums):
                return
            next_i = i + 1
            backtrack(next_i)
            tmp = curr
            curr ^= nums[i]
            backtrack(next_i)
            res += curr
            curr = tmp

        backtrack(0)

        return res


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[1, 3], 6],
        [[5, 1, 6], 28]
    ])
    def test(self, turned, expected):
        s = Solution()
        act = s.subsetXORSum(turned)
        self.assertEqual(expected, act)
