import unittest
from collections import deque
from typing import List
from parameterized import parameterized


class Solution:
    def merge(self, nums1: List[int], m: int, nums2: List[int], n: int) -> None:
        i = 0
        j = 0
        cache = deque()
        total = m + n
        while i < total and j < n:
            if i < m:
                if len(cache) != 0 and cache[0] < nums2[j] and cache[0] < nums1[i]:
                    cache.append(nums1[i])
                    nums1[i] = cache.popleft()
                elif nums1[i] > nums2[j]:
                    cache.append(nums1[i])
                    nums1[i] = nums2[j]
                    j += 1
            else:
                if len(cache) != 0 and cache[0] < nums2[j]:
                    nums1[i] = cache.popleft()
                else:
                    nums1[i] = nums2[j]
                    j += 1
            i += 1
        while len(cache) != 0:
            if i < m:
                cache.append(nums1[i])
            nums1[i] = cache.popleft()
            i += 1

    def merge_new(self, nums1: List[int], m: int, nums2: List[int], n: int) -> None:
        i = 0
        j = 0
        cache = deque()
        total = m + n
        while i < total:
            i_in_m_range = i < m
            j_in_n_range = j < n
            num1_gt_num2 = not j_in_n_range or nums1[i] > nums2[j]
            num1_gt_cache = len(cache) == 0 or cache[0] < nums1[i]
            num2_gt_cache = not j_in_n_range or len(cache) != 0 and cache[0] < nums2[j]
            store_cache = i_in_m_range and (j_in_n_range or len(cache) != 0) and (num1_gt_cache or num1_gt_num2)
            set_cache = (len(cache) != 0 and num2_gt_cache and (not i_in_m_range or num1_gt_cache))
            set_num2 = j_in_n_range and (not i_in_m_range or num1_gt_num2)
            if store_cache:
                cache.append(nums1[i])
            if set_cache:
                nums1[i] = cache.popleft()
            elif set_num2:
                nums1[i] = nums2[j]
                j += 1
            i += 1


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[1, 2, 3, 0, 0, 0], 3, [2, 5, 6], 3, [1, 2, 2, 3, 5, 6]],
        [[1], 1, [], 0, [1]],
        [[0], 0, [1], 1, [1]],
        [[1, 0], 1, [2], 1, [1, 2]],
        [[2, 0], 1, [1], 1, [1, 2]],
        [[1, 2, 3, 0, 0, 0], 3, [4, 5, 6], 3, [1, 2, 3, 4, 5, 6]],
        [[4, 5, 6, 0, 0, 0], 3, [1, 2, 3], 3, [1, 2, 3, 4, 5, 6]],
        [[4, 0, 0, 0, 0, 0], 1, [1, 2, 3, 5, 6], 5, [1, 2, 3, 4, 5, 6]],
        [[1, 2, 4, 5, 6, 0], 5, [3], 1, [1, 2, 3, 4, 5, 6]],
        [[0, 0, 3, 0, 0, 0, 0, 0, 0], 3, [-1, 1, 1, 1, 2, 3], 6, [-1, 0, 0, 1, 1, 1, 2, 3, 3]],
        [[1, 2, 3, 4, 5], 5, [], 0, [1, 2, 3, 4, 5]],
        [[-1, 0, 0, 3, 3, 3, 0, 0, 0], 6, [1, 2, 2], 3, [-1, 0, 0, 1, 2, 2, 3, 3, 3]],
    ])
    def test_merge(self, nums1, m, nums2, n, expected):
        ss = Solution()
        ss.merge(nums1, m, nums2, n)
        self.assertEquals(expected, nums1)
