import unittest
from typing import List
from parameterized import parameterized


class Solution:
    def canCompleteCircuit(self, gas: List[int], cost: List[int]) -> int:
        length = len(gas)
        gas_at = []
        total_gas = 0

        for i in range(length):
            gas_pos = gas[i] - cost[i]
            gas_at.append((i, gas_pos))
            total_gas += gas_pos

        if total_gas < 0:
            return -1

        gas_sorted = sorted(gas_at.copy(), key=lambda ga: ga[1], reverse=True)

        for i in range(length):
            (ii, gass) = gas_sorted[i]
            if self.can_finish(gas_at, ii):
                return ii
        return -1

    def can_finish(self, gas_at: list[tuple[int,int]], start_i: int) -> bool:
        def next_i(i, length):
            return i + 1 if i != length - 1 else 0

        i = next_i(start_i, len(gas_at))
        sum = gas_at[start_i][1]
        while i != start_i:
            sum += gas_at[i][1]
            if sum < 0:
                return False
            i = next_i(i, len(gas_at))
        return True

class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[1, 2, 3, 4, 5], [3, 4, 5, 1, 2], 3],
        [[2, 3, 4], [3, 4, 3], -1],
        [[3, 3, 3, 3, 3, 3, 3, 3], [5, 1, 4, 4, 4, 2, 2, 2], 5],
    ])
    def test(self, gas, cost, expected):
        s = Solution()
        act = s.canCompleteCircuit(gas, cost)
        self.assertEqual(expected, act)
