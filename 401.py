import unittest
from logging.config import valid_ident
from typing import List

from parameterized import parameterized


class Solution:
    def readBinaryWatch(self, turnedOn: int) -> List[str]:
        if turnedOn > 8:
            return []
        res = set()
        tmp = set()
        bits = [*range(0, 10)]
        visited = set()

        def backtrack(ls):
            result = 0
            for i in tmp:
                result = result + (1 << i)
            # if result in visited:
            #     return
            # visited.add(result)
            hours = result & 0xf
            minutes = (result >> 4)
            if hours > 11 or minutes > 59:
                return
            if len(tmp) == turnedOn:
                string = f'{hours}:{minutes:02}'
                res.add(string)
            else:
                for b in ls:
                    tmp.add(b)
                    # tmp_str = f'{ls}:{tmp}'
                    # if tmp_str not in visited:
                    #     visited.add(tmp_str)
                    backtrack(ls[1:])
                    if b in tmp:
                        tmp.remove(b)

        backtrack(bits)

        return sorted(list(res))


class SolutionTest(unittest.TestCase):
    @parameterized.expand([
        [1, ["0:01", "0:02", "0:04", "0:08", "0:16", "0:32", "1:00", "2:00", "4:00", "8:00"]],
        [2, ["0:03", "0:05", "0:06", "0:09", "0:10", "0:12", "0:17", "0:18", "0:20", "0:24", "0:33", "0:34", "0:36",
             "0:40", "0:48", "1:01", "1:02", "1:04", "1:08", "1:16", "1:32", "2:01", "2:02", "2:04", "2:08", "2:16",
             "2:32", "3:00", "4:01", "4:02", "4:04", "4:08", "4:16", "4:32", "5:00", "6:00", "8:01", "8:02", "8:04",
             "8:08", "8:16", "8:32", "9:00", "10:00"]],
        [6, ["1:31", "1:47", "1:55", "1:59", "2:31", "2:47", "2:55", "2:59", "3:15", "3:23", "3:27", "3:29", "3:30",
             "3:39", "3:43", "3:45", "3:46", "3:51", "3:53", "3:54", "3:57", "3:58", "4:31", "4:47", "4:55", "4:59",
             "5:15", "5:23", "5:27", "5:29", "5:30", "5:39", "5:43", "5:45", "5:46", "5:51", "5:53", "5:54", "5:57",
             "5:58", "6:15", "6:23", "6:27", "6:29", "6:30", "6:39", "6:43", "6:45", "6:46", "6:51", "6:53", "6:54",
             "6:57", "6:58", "7:07", "7:11", "7:13", "7:14", "7:19", "7:21", "7:22", "7:25", "7:26", "7:28", "7:35",
             "7:37", "7:38", "7:41", "7:42", "7:44", "7:49", "7:50", "7:52", "7:56", "8:31", "8:47", "8:55", "8:59",
             "9:15", "9:23", "9:27", "9:29", "9:30", "9:39", "9:43", "9:45", "9:46", "9:51", "9:53", "9:54", "9:57",
             "9:58", "10:15", "10:23", "10:27", "10:29", "10:30", "10:39", "10:43", "10:45", "10:46", "10:51", "10:53",
             "10:54", "10:57", "10:58", "11:07", "11:11", "11:13", "11:14", "11:19", "11:21", "11:22", "11:25", "11:26",
             "11:28", "11:35", "11:37", "11:38", "11:41", "11:42", "11:44", "11:49", "11:50", "11:52", "11:56"]]
    ])
    def test(self, turned, expected):
        s = Solution()
        act = s.readBinaryWatch(turned)
        self.assertEqual(set(expected), set(act))
