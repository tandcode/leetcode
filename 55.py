import unittest
from typing import List
from xmlrpc.client import Fault

from parameterized import parameterized


class Solution:
    def canJump(self, nums: List[int]) -> bool:

        def canReach(curr_i: int, prev_i: int) -> bool:
            return prev_i < 0 if prev_i < 0 else prev_i + nums[prev_i] >= curr_i

        def canReachRec(i: int, step: int) -> bool:
            if i <= 0:
                return True
            prev_i = i - step
            reach = canReach(i, prev_i)
            is_beginning = prev_i == 0
            if reach:
                if is_beginning:
                    return True
                else:
                    return canReachRec(prev_i, 1)
            else:
                if is_beginning:
                    return False
                else:
                    return canReachRec(i, step + 1)

        return canReachRec(len(nums) - 1, 1)


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[2, 3, 1, 1, 4], True],
        [[3, 2, 1, 0, 4], False],
    ])
    def test(self, nums, expected):
        s = Solution()
        act = s.canJump(nums)
        self.assertEqual(expected, act)
