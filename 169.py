import unittest
from typing import List
from parameterized import parameterized

class Solution:
    def majorityElement(self, nums: List[int]) -> int:
        n2 = len(nums) / 2
        entries = dict()
        res = None
        for num in nums:
            if num in entries:
                cur = entries[num]
                entries[num] = cur + 1
            else:
                entries[num] = 1
            if entries[num] > n2:
                res = num
                break
        return res


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[3, 2, 3], 3],
    ])
    def test(self, nums, expected):
        s = Solution()
        act = s.majorityElement(nums)
        self.assertEquals(expected, act)
