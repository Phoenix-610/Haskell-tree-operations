# 🌳 Haskell Binary Search Tree with Float Support

A comprehensive Haskell implementation demonstrating functional programming principles through Binary Search Tree operations. This project showcases advanced data structure manipulation with robust floating-point number support and multiple tree traversal algorithms.

## ✨ Features

- 🔢 **Mixed Data Types** - Seamless handling of both integers and floating-point numbers
- 🌲 **Complete BST Operations** - Efficient tree construction and manipulation
- 🧭 **Multiple Traversals** - Preorder, Inorder, Postorder, and Breadth-First Search
- 🛡️ **Robust Input Parsing** - Comma-separated input with automatic error filtering
- 🔧 **Error Recovery** - Graceful handling of invalid characters and malformed input

## 🚀 Quick Start

```bash
# Compile the program
ghc -o treeopsfloat TreeOperationsFloat.hs

# Run the executable
./treeopsfloat
```

## 📝 Input Format

Enter comma-separated numbers (supports mixed types):
```
4.2,2.5,6.7,1.1,3.3,5.5,7.9
```

## 🎯 What It Does

The program takes your input numbers, builds a Binary Search Tree, and displays four different traversal results:
- **Preorder**: Root → Left → Right
- **Inorder**: Left → Root → Right *(sorted output)*
- **Postorder**: Left → Right → Root  
- **BFS**: Level-by-level traversal

