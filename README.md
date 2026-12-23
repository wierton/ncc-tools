# ncc-tools · 南大编译原理实验 IR 解释器

给南京大学编译原理实验中「中间代码生成」阶段使用的命令行工具。把你的编译器从 C-- 源程序翻译得到的三地址码（`.ir`）交给 `irsim`，就能直接运行，检查程序输出、返回值和执行指令数。

**[C++ 解释器](cxx-irsim/) · [教学 IR 样例](cxx-irsim/test/) · [指令速查](#指令速查) · [排错](#输出不符合预期时)**

## 先跑通一个样例

在仓库根目录执行以下命令。只需 GNU Make 和支持 C++17 的 G++。

```sh
make -C cxx-irsim
printf '5\n' | ./cxx-irsim/build/irsim cxx-irsim/test/fact.ir
```

[阶乘样例](cxx-irsim/test/fact.ir) 从 `main` 开始执行，读入 `5`，递归计算 `5!`，最后打印结果。

```text
120
return 0, execute 44 instructions
```

| 看到的内容 | 来自哪里 | 含义 |
| --- | --- | --- |
| `120` | 标准输出 | IR 中 `WRITE` 打印的值 |
| `return 0` | 标准错误 | IR 中 `main` 的返回值 |
| `execute 44 instructions` | 标准错误 | 本次运行的动态指令计数，循环和递归会重复计数 |

## 检查自己生成的中间代码

假设你的编译器已生成 `test.ir`，测试输入和预期输出分别保存在 `test.in` 和 `test.out`。

```sh
./cxx-irsim/build/irsim test.ir < test.in > actual.out 2> irsim.log
cat irsim.log
diff -u test.out actual.out
```

先看 `irsim.log` 中有没有被跳过的指令，再核对 `WRITE` 的输出。程序中每执行一次 `READ`，就会从标准输入读取一个整数。没有 `READ` 的程序可以省略输入重定向。

## 一个容易漏掉的翻译错误

假设源程序调用 `sub(a, 3)`，其中 `sub(x, y)` 返回 `x - y`。下面是对应的教学 IR，可以保存为 `sub.ir` 直接运行。

```text
FUNCTION sub :
PARAM x
PARAM y
t1 := x - y
RETURN t1

FUNCTION main :
READ v1
ARG #3
ARG v1
t2 := CALL sub
WRITE t2
RETURN #0
```

```sh
printf '10\n' | ./cxx-irsim/build/irsim sub.ir
```

为什么先写 `ARG #3`？解释器把实参依次压栈，`PARAM` 从栈顶取值。因此调用处按形参的逆序发出 `ARG`，函数入口按声明顺序接收。

| 调用处的顺序 | 形参取值 | 输出 |
| --- | --- | ---: |
| `ARG #3` → `ARG v1` | `x = 10`，`y = 3` | `7` |
| `ARG v1` → `ARG #3` | `x = 3`，`y = 10` | `-7` |

用加法测试时，这两种写法都会得到 `13`。调试函数调用的翻译时，减法更容易暴露参数顺序问题。

## 指令速查

每行写一条指令。整数常量带 `#`，变量和临时变量直接写名字。以下示例沿用仓库里的教学 IR 格式。

| 用途 | 写法 | 完整样例 |
| --- | --- | --- |
| 赋值与四则运算 | `v1 := #0` · `t1 := v1 + #1` | [div.ir](cxx-irsim/test/div.ir) |
| 标签与跳转 | `LABEL label1 :` · `GOTO label1` | [sgn.ir](cxx-irsim/test/sgn.ir) |
| 条件分支 | `IF v1 > #0 GOTO label1` | [sgn-next.ir](cxx-irsim/test/sgn-next.ir) |
| 函数定义与返回 | `FUNCTION f :` · `PARAM v1` · `RETURN v1` | [call.ir](cxx-irsim/test/call.ir) |
| 传参与调用 | `ARG t1` · `t2 := CALL fact` | [fact.ir](cxx-irsim/test/fact.ir) |
| 空间分配与取址 | `DEC v1 8` · `t1 := &v1` | [array.ir](cxx-irsim/test/array.ir) |
| 间接读写 | `t2 := *t1` · `*t1 := #1` | [add.ir](cxx-irsim/test/add.ir) |
| 整数输入输出 | `READ t1` · `WRITE t1` | [sgn.ir](cxx-irsim/test/sgn.ir) |

## 输出不符合预期时

- **出现 `[IGNORED] syntax error at line ...`**。解释器跳过了这一行。先检查报错行的操作数、空格和冒号，再分析后面的执行结果。
- **数组第一个元素正确，后面的值不对**。`DEC` 的大小和地址偏移都按字节计算。可对照 [add.ir](cxx-irsim/test/add.ir)，两个整数分配 8 字节，第二个元素的地址是首地址加 `#4`。
- **负数除法与 C 程序的结果不同**。当前解释器对 `-3 / 2` 给出 `-2`。可运行 [div.ir](cxx-irsim/test/div.ir) 检查不同符号组合。
- **出现 `run out of instructions`**。命令行版本的计数上限是 1 亿。检查循环条件、回跳标签以及递归的终止分支。
- **退出码为零，结果仍然错误**。解释器的进程退出码和 IR 中的 `RETURN` 分开处理。部分错误只写入标准错误，默认构建还会忽略某些访存和除法异常。

实现细节见[命令行入口](cxx-irsim/main.cc)和[指令解析与执行](cxx-irsim/irsim.cc)。

## 仓库中的其他工具

- [py-irsim/](py-irsim/) 保存了 Python 2.7 与 PyQt4 版本的图形界面，来源见[目录说明](py-irsim/README.md)。
- [mips-sim/](mips-sim/) 用于后续目标代码生成阶段，输入为 MIPS 汇编。需要 GNU MIPS 工具链，可用 `make -C mips-sim run` 运行斐波那契示例。
