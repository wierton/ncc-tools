# ncc-tools

**用同一个输入，分别运行编译器生成的三地址码和 MIPS 汇编。**

[IR 模拟器](cxx-irsim/) · [MIPS 模拟器](mips-sim/) · [Python 图形界面](py-irsim/)

## 一次递归，两种表示

输入 `5`，两个模拟器都会算出 `5! = 120`。对照 [fact.ir](cxx-irsim/test/fact.ir) 和 [fact.S](mips-sim/test/fact.S)，可以看到一次递归调用如何从几行中间表示（IR）变成寄存器和栈操作。

<table>
<tr><th>三地址码 · fact.ir</th><th>MIPS 汇编 · fact.S</th></tr>
<tr><td valign="top">

```text
t1 := v1 - #1
ARG t1
t2 := CALL fact
t3 := v1 * t2
RETURN t3
```

</td><td valign="top">

```asm
addi $sp, $sp, -8
sw $a0, ($sp)
sw $ra, 4($sp)
sub $a0, $a0, 1
jal fact
lw $a0, ($sp)
lw $ra, 4($sp)
addi $sp, $sp, 8
mul $v0, $v0, $a0
jr $ra
```

</td></tr>
</table>

在 IR 中，递归返回后仍然可以直接引用参数 `v1`。在汇编中，下一次调用会改写 `$a0` 和 `$ra`，所以函数先把原始参数和返回地址保存到栈上，等 `jal fact` 返回后再恢复。

## 跑一遍阶乘

以下命令从仓库根目录执行。两个工具可以分别构建，运行 IR 只需 GNU Make 和支持 C++17 的 G++。MIPS 模拟器还需要 GNU MIPS 汇编器和链接器。

<details>
<summary>Debian / Ubuntu 安装依赖</summary>

```sh
sudo apt install build-essential
sudo apt install binutils-mips-linux-gnu
```

第二条命令提供 `mips-linux-gnu-as` 和 `mips-linux-gnu-ld`。模拟器按这两个名称在 `PATH` 中查找工具。

</details>

### 1. 执行 IR，观察指令数

```sh
make -C cxx-irsim
printf '5\n' | ./cxx-irsim/build/irsim cxx-irsim/test/fact.ir
```

```text
120
return 0, execute 44 instructions
```

`120` 是 `WRITE` 写到标准输出的结果。第二行是模拟器写到标准错误的执行统计，其中 `0` 是 IR 程序的返回值，`44` 是本次执行的 IR 指令数。

### 2. 执行 MIPS 汇编，核对结果

```sh
make -C mips-sim
printf '5\n' | ./mips-sim/build/mips-sim mips-sim/test/fact.S
```

```text
Enter an integer:120
```

`mips-sim` 先用 GNU 工具链生成小端 ELF，再由内置模拟器从 `main` 开始执行。提示文字由汇编程序打印。输入通过管道传入，因此终端中提示文字后面直接显示结果。

## 继续探索

| 想观察的行为 | 示例 | 输入 | 程序输出 |
| --- | --- | --- | --- |
| 分支与符号判断 | [sgn.ir](cxx-irsim/test/sgn.ir) | `-7` | `-1` |
| 取地址、解引用与内存写入 | [add.ir](cxx-irsim/test/add.ir) | 无 | `3` |
| 参数传递与函数返回 | [call.ir](cxx-irsim/test/call.ir) | 无 | `100` |
| 迭代生成斐波那契数列 | [fib.S](mips-sim/test/fib.S) | `6` | 依次打印 `1 1 2 3 5 8` |

也可以运行 `make -C cxx-irsim run` 或 `make -C mips-sim run`。前者启动符号判断示例，后者启动斐波那契示例，均从标准输入读取整数。

## 用自己的程序测试

**IR** · 入口为 `FUNCTION main :`。[命令行程序](cxx-irsim/main.cc) 将执行上限设为 1 亿条指令，内存上限设为 128 MiB。做自动化对比时，分别保存程序输出和诊断信息。

```sh
./cxx-irsim/build/irsim cxx-irsim/test/add.ir >result.txt 2>trace.txt
```

请同时检查 `trace.txt`。例如 [ret.ir](cxx-irsim/test/ret.ir) 返回 `12`，模拟器进程的退出码仍为 `0`。部分错误也只在标准错误中报告。

**MIPS** · 传入包含 `main` 的汇编源文件。示例使用[模拟器实现的系统调用](mips-sim/src/instr.h)，例如 `$v0 = 1` 打印整数、`4` 打印字符串、`5` 读取整数。这里使用教学环境的调用约定，与 Linux O32 的系统调用号不同。

汇编和链接会在源文件旁生成同名的 `.o` 和 `.elf` 文件，例如 `fact.S.o` 和 `fact.S.elf`。请使用可写目录和不含空格的简单路径。

**Python GUI** · [py-irsim/](py-irsim/) 保留了依赖 Python 2.7 和 PyQt4 的图形界面。两个 C++ 命令行工具可独立使用。原始字节码的还原过程见 [py-irsim/README.md](py-irsim/README.md)。
