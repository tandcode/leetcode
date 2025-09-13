import unittest
from logging.config import valid_ident
from typing import List

from parameterized import parameterized

class Solution:
    def calcEquation(self, equations: List[List[str]], values: List[float], queries: List[List[str]]) -> List[
        float]:
        nodes: dict[str,Node] = {}
        for i in range(len(equations)):
            eq = equations[i]
            val = values[i]
            a_node = nodes.setdefault(eq[0], Node(eq[0]))
            b_node = nodes.setdefault(eq[1], Node(eq[1]))
            a_node.divisors[eq[1]] = val
            b_node.divisors[eq[0]] = 1.0 / val

        answers = []
        for q in queries:
            start = q[0]
            end = q[1]
            if start not in nodes or end not in nodes:
                answers.append(-1.0)
            elif start == end:
                answers.append(1.0)
            else:
                node = nodes[start]
                total = 1
                value = self.repeat(answers, end, node, total, nodes, set())
                answers.append(value)

        return answers

    def repeat(self, answers, end, node, total, nodes, visited):
        for divisor, value in node.divisors.items():
            if divisor not in visited:
                visited.add(divisor)
                next_total = total * value
                if divisor == end:
                    return next_total
                next_node = nodes[divisor]
                res = self.repeat(answers, end, next_node, next_total, nodes, visited)
                if res != -1.0:
                    return res
        return -1.0

class Node:
    def __init__(self, value):
        self.value = value
        self.divisors: dict[str,float] = {}


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [[["a","b"],["b","c"]], [2.0,3.0], [["a","c"],["b","a"],["a","e"],["a","a"],["x","x"]], [6.0,0.5,-1.0,1.0,-1.0]],
        [[["a","b"],["c","d"]],[1.0,1.0],[["a","c"],["b","d"],["b","a"],["d","c"]],[-1.00000,-1.00000,1.00000,1.00000]],
        [[["a","aa"]],[9.0],[["aa","a"],["aa","aa"]],[0.1111111111111111,1.00000]],
        [[["a","b"],["b","c"],["bc","cd"]], [1.5,2.5,5.0], [["a","c"],["c","b"],["bc","cd"],["cd","bc"]], [3.75000,0.40000,5.00000,0.20000]],
    ])
    def test(self, equations, values, queries, expected):
        s = Solution()
        act = s.calcEquation(equations, values, queries)
        self.assertEqual(expected, act)
