
# 这是什么？

这是一个使用 common lisp 编写的 brainfxxk 实现。

# 兼容与依赖性

- 测试使用的环境为 Ubuntu 22.04.5 LTS
- 使用的 Common Lisp 实现为 SBCL, 版本为 2.5.0（通过 roswell 安装）
- 其它依赖/库：暂无

# 特性

1. 递归下降 brainfxxk 解析器，用于构造图结构的 IR
2. 执行 IR 的函数
3. 用于模拟加载 brainfxxk 源文件、编译、执行的 DSL

# 快速开始

你可以在 repl 中加载、运行。
```
(load "main.lisp")
```

