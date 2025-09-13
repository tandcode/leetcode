import unittest
from logging.config import valid_ident
from typing import List

from parameterized import parameterized


class Solution:
    def maxSideLength(self, mat: List[List[int]], threshold: int) -> int:
        max_side = 0
        height = len(mat)
        width = len(mat[0])
        for y in range(height):
            for x in range(width):
                summary = 0
                side = 0
                while True:
                    for dx in range(side):
                        summary += mat[y + side - 1][x + dx]
                    for dy in range(side - 1):
                        summary += mat[y + dy][x + side - 1]
                    if summary > threshold or x + side == width or y + side == height:
                        maybe_new_max = side - 1 if summary > threshold else side
                        if maybe_new_max > max_side:
                            max_side = maybe_new_max
                        break
                    side += 1
                if max_side == height or max_side == width:
                    return max_side

        return max_side


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[[1, 1, 3, 2, 4, 3, 2], [1, 1, 3, 2, 4, 3, 2], [1, 1, 3, 2, 4, 3, 2]], 4, 2],
        [[[2, 2, 2, 2, 2], [2, 2, 2, 2, 2], [2, 2, 2, 2, 2], [2, 2, 2, 2, 2], [2, 2, 2, 2, 2]], 1, 0],
        [[[18,70],[61,1],[25,85],[14,40],[11,96],[97,96],[63,45]], 40184, 2]
    ])
    def test(self, matrix, threshhold, expected):
        s = Solution()
        act = s.maxSideLength(matrix, threshhold)
        self.assertEqual(expected, act)
