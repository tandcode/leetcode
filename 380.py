import unittest
from random import randrange

class RandomizedSet:

    def __init__(self):
        self.index_to_val: list[int] = []
        self.val_to_index: dict[int, int] = {}

    def insert(self, val: int) -> bool:
        if val in self.val_to_index.keys():
            return False
        i = len(self.val_to_index)
        self.index_to_val.append(val)
        self.val_to_index[val] = i
        set()
        return True

    def remove(self, val: int) -> bool:
        if val in self.val_to_index.keys():
            i = self.val_to_index[val]
            self.index_to_val.pop(i)
            self.val_to_index.pop(val)
            for j in range(len(self.index_to_val)):
                self.val_to_index[self.index_to_val[j]] = j
            return True
        return False

    def getRandom(self) -> int:
        index_ = len(self.val_to_index)
        i = randrange(0, index_)
        return self.index_to_val[i]


class RandomizedSetTest(unittest.TestCase):
    def test11(self):
        rs = RandomizedSet()
        self.assertEquals(True, rs.insert(0))
        self.assertEquals(True, rs.insert(1))
        self.assertEquals(True, rs.remove(0))
        self.assertEquals(True, rs.insert(2))
        self.assertEquals(True, rs.remove(1))
        self.assertEquals(2, rs.getRandom())

# Your RandomizedSet object will be instantiated and called as such:
# obj = RandomizedSet()
# param_1 = obj.insert(val)
# param_2 = obj.remove(val)
# param_3 = obj.getRandom()