import unittest
from typing import List

from parameterized import parameterized


class Solution:
    def jump(self, nums: List[int]) -> int:

        def canReach(curr_i: int, prev_i: int) -> bool:
            return prev_i < 0 if prev_i < 0 else prev_i + nums[prev_i] >= curr_i

        def farthest_jump(i: int) -> int:
            a_min = i
            for prev_i in range(i-1, -1, -1):
                if canReach(i, prev_i):
                    a_min = prev_i
            return a_min

        total_jumps = 0
        prev_i = len(nums) - 1
        if prev_i <= 0: return 0
        while True:
            farthest_i = farthest_jump(prev_i)
            if farthest_i <= 0 or prev_i == farthest_i:
                if farthest_i <= 0:
                    total_jumps += 1
                break
            total_jumps += 1
            prev_i = farthest_i

        return total_jumps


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
