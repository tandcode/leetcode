import unittest
from typing import List

from parameterized import parameterized

class Solution:

    def solve(self, board: List[List[str]]) -> None:
        not_surrounded = set()
        rowi = 0
        for coli in range(len(board[rowi])):
            self.traverse(board, not_surrounded, rowi, coli)
        rowi = len(board) - 1
        for coli in range(len(board[rowi])):
            self.traverse(board, not_surrounded, rowi, coli)
        coli = 0
        for rowi in range(1, len(board) - 1):
            self.traverse(board, not_surrounded, rowi, coli)
        coli = len(board[0]) - 1
        for rowi in range(1, len(board) - 1):
            self.traverse(board, not_surrounded, rowi, coli)

        for rowi in range(len(board)):
            for coli in range(len(board[rowi])):
                if (rowi, coli) not in not_surrounded:
                    board[rowi][coli] = 'X'

    def traverse(self, board, not_surrounded, rowi, coli):
        if 0 <= rowi < len(board) and 0 <= coli < len(board[0]):
            val = board[rowi][coli]
            index = (rowi, coli)
            if val == 'O' and index not in not_surrounded:
                not_surrounded.add(index)
                self.traverse(board, not_surrounded, rowi + 1, coli)
                self.traverse(board, not_surrounded, rowi - 1, coli)
                self.traverse(board, not_surrounded, rowi, coli + 1)
                self.traverse(board, not_surrounded, rowi, coli - 1)


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[["X","X","X","X"],["X","O","O","X"],["X","X","O","X"],["X","O","X","X"]], [["X","X","X","X"],["X","X","X","X"],["X","X","X","X"],["X","O","X","X"]]],
        [[["X","O","X"],["O","X","O"],["X","O","X"]], [["X","O","X"],["O","X","O"],["X","O","X"]]]
    ])
    def test(self, array, expected):
        s = Solution()
        s.solve(array)
        self.assertEqual(expected, array)
