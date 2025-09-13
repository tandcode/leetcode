# Definition for a binary tree node.
from collections import Counter
from typing import Optional

class TreeNode:
    def __init__(self, val=0, left=None, right=None):
        self.val = val
        self.left = left
        self.right = right


class Solution:
    def pseudoPalindromicPaths(self, root: Optional[TreeNode]) -> int:

        values = dict( (i, 0) for i in range(0, 10) )
        if root:
            values[root.val] += 1
        def iterate(node: Optional[TreeNode]):
            nonlocal values

            def calc_branch(an_node):
                value = 0
                if an_node:
                    values[an_node.val] += 1
                    value = iterate(an_node)
                    values[an_node.val] -= 1
                return value

            if not node:
                return 0

            if not node.left and not node.right:
                return pseudo_count(values)
            else:
                return calc_branch(node.left) + calc_branch(node.right)


        def pseudo_count(value):
            not_even = 0
            for v in value.values():
                if v % 2 != 0:
                    not_even += 1
            r = 1 if not_even <= 1 else 0
            return r

        return iterate(root)




s = Solution()
# [2,3,1,3,1,null,1]
print(s.pseudoPalindromicPaths(TreeNode(2, TreeNode(3, TreeNode(3), TreeNode(1)), TreeNode(1, None,
                                                                                           TreeNode(1)))))