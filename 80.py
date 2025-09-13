import unittest
from typing import List
from parameterized import parameterized


class Solution:
    def removeDuplicates(self, nums: List[int]) -> int:
        i = 1
        j = 1
        is_prev_pair_same = False
        nlen = len(nums)
        while i < nlen:
            is_this_pair_same = nums[i] == nums[j - 1]
            if is_prev_pair_same:
                if not is_this_pair_same:
                    is_prev_pair_same = False
                    nums[j] = nums[i]
                    j += 1
            else:
                if is_this_pair_same:
                    is_prev_pair_same = True
                if i != j:
                    nums[j] = nums[i]
                j += 1
            i += 1
        return j


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[1, 1, 1, 2, 2, 3], [1, 1, 2, 2, 3]],
        [[0, 0, 1, 1, 1, 1, 2, 3, 3], [0, 0, 1, 1, 2, 3, 3]],
        [[1, 2], [1, 2]],
        [[1, 2, 2], [1, 2, 2]],
    ])
    def test(self, nums1, exp_nums):
        s = Solution()
        act_n = s.removeDuplicates(nums1)
        exp_n = len(exp_nums)
        self.assertEquals(exp_n, act_n)
        act_nums = nums1[:exp_n]
        self.assertEquals(exp_nums, act_nums)
