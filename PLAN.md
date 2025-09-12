好的，这是一个非常棒的想法。将重构和新功能开发整合成一个清晰的、分阶段的计划，是管理复杂项目（比如编译器）的最佳实践。

下面我为你整合了一个**编译器质量与功能提升计划**。该计划分为几个逻辑阶段（Phase），每个阶段包含一系列具体的、可管理的提交（Commit）。每个Commit都有明确的目标，并且应该是可测试的。

---

### **Phase 1: 核心架构重构与健壮性提升 (Core Architecture Refactoring & Robustness)**

**目标：** 解耦前后端，强化IR，建立稳固的错误处理机制，修复关键Bug。这是未来所有高级功能的基础。

* **Commit 1.1: 修复关键Bug - Type Checker段错误**
  * **任务:** 定位并修复 `type_checker.cc` 中 `visit(StructLiteralExpr &expr)` 访问悬垂指针导致的段错误。
  * **验证:** 编写一个测试用例，包含复杂的结构体字面量初始化，确保类型检查能够成功通过而不会崩溃。

* **Commit 1.2: 引入诊断引擎 (Diagnostics Engine)**
  * **任务:**
        1. 创建一个 `DiagnosticsEngine` 类，能够收集带位置信息（行、列）的错误和警告。
        2. 重构 `Parser` 和 `TypeChecker`，将所有 `throw ParseError` 和 `add_error` 的调用替换为对 `DiagnosticsEngine` 的调用。
        3. 修改主程序 `mo_compiler.cc`，让它在编译结束后打印所有收集到的诊断信息，而不是在第一个错误处就退出。
  * **验证:** 创建一个包含多个语法和类型错误的源文件，确认编译器能一次性报告所有错误。

* **Commit 1.3: 分离AST与IR的类型系统**
  * **任务:**
        1. 在 `ir` 或一个新的 `mir` 命名空间下，创建一套完全独立的、面向机器的类型系统。它应该比 `ast::Type` 更简单，只包含硬件能直接表示的类型。
        2. 重构 `IRGenerator`，使其 `convert_type` 函数的职责变为将 `ast::Type` **翻译**成新的IR类型。
        3. 确保 `ir_generator.cc` 不再 `#include "ast_type.h"`。
  * **验证:** 编译一个包含所有支持的类型（整型、浮点、指针、数组、结构体）的程序，确保生成的IR与重构前在逻辑上等价。

* **Commit 1.4: 实现初步的错误恢复**
  * **任务:**
        1. 在 `Parser::synchronize()` 中实现更智能的恢复逻辑，比如跳到下一个声明关键字（`fn`, `struct`, `let`）或分号。
        2. 在 `TypeChecker` 中，当遇到类型错误时，为出错的表达式赋予一个特殊的 `ErrorType`，而不是让程序停止或返回 `nullptr`，以避免连锁错误。
  * **验证:** 编写包含语法错误的测试用例，验证解析器可以跳过错误并继续解析文件的其余部分。编写包含类型错误的用例，验证类型检查器不会因为一个错误而产生大量无关的后续错误。

---

### **Phase 2: 实现SSA与核心IR优化 (SSA Implementation & Core IR Optimizations)**

**目标：** 将IR完全转换为SSA形式，为后续的高级优化铺平道路。

* **Commit 2.1: 实现支配树 (Dominator Tree) 分析**
  * **任务:** 创建一个 `DominatorTree` 分析遍（Pass）。输入是一个 `Function`，输出是该函数内所有基本块的支配关系（例如，每个块的直接支配者`idom`）。
  * **验证:** 编写包含 `if-else` 和嵌套循环的函数，手动计算其支配树，并编写单元测试来验证你的分析遍结果是否正确。

* **Commit 2.2: 实现支配边界 (Dominance Frontier) 计算**
  * **任务:** 创建一个 `DominanceFrontier` 分析遍，它依赖于 `DominatorTree` 的结果，计算每个基本块的支配边界集合。
  * **验证:** 使用与上一步相同的测试用例，手动计算支配边界，并用单元测试进行验证。

* **Commit 2.3: 实现Mem2Reg优化遍 (Promote Memory to Register)**
  * **任务:** 这是本阶段的核心。
        1. 创建一个 `Mem2RegPass`。
        2. **步骤1 (PHI插入):** 识别所有可提升的 `alloca`，并使用支配边界信息在正确的位置插入空的 `PhiInst`。
        3. **步骤2 (变量重命名):** 遍历支配树，用栈来追踪变量的最新值，重命名 `load` 的使用者为新值，并填充PHI节点的传入值。
        4. **步骤3 (清理):** 删除所有已被提升的 `alloca`、`load` 和 `store` 指令。
  * **验证:** 编写包含局部变量、`if-else` 和循环的测试程序。运行 `Mem2RegPass` 后，使用 `IRPrinter` 打印IR，并用法庭测试（FileCheck）工具断言生成的IR是正确的SSA形式（没有`alloca`/`load`/`store`，并且有正确的PHI节点）。

---

### **Phase 3: 后端强化与测试 (Backend Hardening & Testing)**

**目标：** 解耦后端组件，修复寄存器分配器的Bug，并建立完整的测试框架。

* **Commit 3.1: 修复线性扫描分配器 (LSRA) 的Bug**
  * **任务:** 调试 `lsra.cc` 中的 `expire_old_intervals` 函数，解决潜在的无限循环问题。仔细检查活跃区间 `[start, end)` 的边界处理和 `active_` 优先队列的弹出条件。
  * **验证:** 创建一个能触发此Bug的复杂函数（通常涉及许多交错的活跃区间），确保寄存器分配能够成功完成。

* **Commit 3.2: 解耦寄存器分配器与目标**
  * **任务:**
        1. 重构 `LinearScanRegisterAllocator`，使其构造函数接收 `TargetRegisterInfo`。
        2. 移除 `lsra.cc` 中所有硬编码的寄存器列表，改为通过 `tri_.getAllocatableRegs()` 等接口获取。
  * **验证:** 确认在RISC-V和ARM64两个目标下，寄存器分配器都能正常工作。

* **Commit 3.3: 引入TargetMachine**
  * **任务:**
        1. 创建 `TargetMachine` 基类和 `RISCVTargetMachine`、`ARM64TargetMachine` 子类。
        2. 将目标相关的组件（`RegisterInfo`, `InstInfo` 等）的创建和所有权移入 `TargetMachine`。
        3. 重构 `mo_compiler.cc`，使其通过一个简单的工厂函数根据命令行参数创建对应的 `TargetMachine` 实例。
  * **验证:** 确认重构后，编译器依然能为两个目标平台正确生成汇编代码。

* **Commit 3.4: 建立自动化测试框架**
  * **任务:**
        1. 在项目中集成 Google Test 或 Catch2。
        2. 为 `Lexer` 和 `Parser` 编写第一批单元测试。
        3. 创建一个 `tests` 目录，并编写第一个端到端的 `.mo` 测试文件。编写一个简单的脚本来运行编译器并使用 `FileCheck` 验证生成的IR或汇编输出。
  * **验证:** 确保测试脚本可以自动运行并通过。CI/CD流水线可以从这里开始构建。

---

### **Phase 4: 功能扩展与优化 (Feature Expansion & Optimization)**

**目标：** 在稳固的架构上添加新的语言特性和优化。

* **Commit 4.1: 添加 `for` 循环支持**
  * **任务:** 在 `Parser` 中添加对C风格 `for (init; cond; step)` 循环的支持。在 `TypeChecker` 和 `IRGenerator` 中实现相应的语义分析和IR生成（通常会将其“降级”为 `while` 循环的形式）。
  * **验证:** 编写使用 `for` 循环的测试用例，并验证生成的IR和汇编。

* **Commit 4.2: 实现第一个IR优化遍 - 常量折叠**
  * **任务:** 创建一个 `ConstantFoldingPass`。遍历函数中的所有指令，如果一个指令的所有操作数都是常量，就在编译期直接计算出结果，并用结果常量替换掉该指令的所有用法。
  * **验证:** 编写测试用例，如 `let a = 1 + 2;`，验证优化后的IR中，`a` 直接被常量 `3` 替代。

* **Commit 4.3: 完善调用约定 (ABI)**
  * **任务:** 在 `IRGenerator` 和指令选择器中，完整地实现参数通过栈传递的逻辑。处理超过寄存器数量的参数。
  * **验证:** 编写一个拥有超过8个参数的函数，并验证生成的汇编代码中，参数被正确地压入栈中，并在被调用函数中被正确地读取。

这个计划提供了一个从基础重构到功能扩展的清晰路径。每一步都建立在前一步的基础上，确保项目在快速迭代的同时保持高质量和稳定性。祝你编码愉快！
