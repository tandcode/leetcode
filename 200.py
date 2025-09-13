import unittest
from typing import List

from parameterized import parameterized

class Solution:

    def numIslands(self, grid: List[List[str]]) -> int:
        visited = set()
        islands = 0
        for rowi in range(len(grid)):
            for coli in range(len(grid[rowi])):

                if self.traverse(grid, visited, rowi, coli):
                    islands += 1
        return islands

    def traverse(self, grid, visited, rowi, coli):
        if 0 <= rowi < len(grid) and 0 <= coli < len(grid[0]):
            val = grid[rowi][coli]
            index = (rowi, coli)
            if val == '1' and index not in visited:
                visited.add(index)
                self.traverse(grid, visited, rowi + 1, coli)
                self.traverse(grid, visited, rowi - 1, coli)
                self.traverse(grid, visited, rowi, coli + 1)
                self.traverse(grid, visited, rowi, coli - 1)
                return True
            return False


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[["1", "1", "1", "1", "0"],
          ["1", "1", "0", "1", "0"],
          ["1", "1", "0", "0", "0"],
          ["0", "0", "0", "0", "0"]], 1],
        [[["1", "1", "0", "0", "0"],
          ["1", "1", "0", "0", "0"],
          ["0", "0", "1", "0", "0"],
          ["0", "0", "0", "1", "1"]], 3]
    ])
    def test(self, array, expected):
        s = Solution()
        act = s.numIslands(array)
        self.assertEqual(expected, act)
