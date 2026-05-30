# UCM - Unison-style Content-Addressed Code Version Control

## 项目架构

```
├── haskell/              # Haskell 核心实现
│   ├── src/UCM/
│   │   ├── AST.hs         # AST 数据类型定义
│   │   ├── Parser.hs      # 简化版 Unison 语法解析器
│   │   ├── HashComputer.hs # 语义哈希计算 (核心)
│   │   ├── Storage.hs     # SQLite Merkle DAG 存储引擎
│   │   ├── Merge.hs       # 结构化 AST 合并算法
│   │   └── History.hs     # 依赖图谱 DOT 生成
│   ├── app/Main.hs        # Haskell 后端入口
│   ├── test/Test.hs       # 测试套件
│   ├── package.yaml       # Haskell 项目配置
│   └── stack.yaml         # Stack 构建配置
│
└── go/                   # Go CLI 前端
    ├── cmd/ucm/main.go    # CLI 主入口
    ├── internal/core/client.go  # Haskell 核心交互客户端
    ├── examples/          # 示例代码
    └── go.mod             # Go 模块配置
```

## 核心思想

基于 Unison 语言的"内容寻址代码"理念：

1. **代码不按文本存储，按 AST 的哈希存储**
2. **同一个语义（不管怎么格式化、重命名变量）只有一个哈希**
3. **基于 AST 的结构化合并，不是文本 diff**
4. **能处理重命名冲突**

## 四大核心模块

### 1. Parser (UCM.Parser)
- 使用 Megaparsec 实现的简化版 Unison 语法解析器
- 支持：字面量、变量、lambda、let 绑定、二元运算、条件、模式匹配、列表、配对
- 解析为强类型的 AST

### 2. HashComputer (UCM.HashComputer)
- **变量规范化 (Canonicalization)**：将变量名替换为 De Bruijn indices，使得重命名不影响哈希
- **序列化**：将规范化后的 AST 转换为字节序列
- **SHA256 哈希**：基于序列化结果计算语义哈希
- **依赖收集**：分析表达式引用的其他函数

### 3. StorageEngine (UCM.Storage)
- SQLite 存储 Merkle DAG
- 7 张表：expressions, functions, modules, commits, branches, dependencies, commit_modules
- **自动去重**：添加前检查哈希是否已存在
- **依赖追踪**：记录每个哈希的依赖关系

### 4. Merge (UCM.Merge)
- **结构化合并**：基于 AST 结构而非文本进行三路合并
- **重命名检测**：通过哈希比较识别语义相同但名称不同的函数
- **重命名冲突处理**：两个分支对同一个函数重命名为不同名称时的冲突检测
- **语义冲突检测**：同一函数在两个分支有不同语义时的冲突检测

## 构建步骤

### 前置依赖

- **Haskell Stack**: https://docs.haskellstack.org/
- **Go 1.21+**: https://golang.org/
- **SQLite3**: 命令行工具（可选，用于调试）
- **Graphviz**: 用于渲染依赖图谱（可选）

### 构建 Haskell 核心

```bash
cd haskell
stack setup
stack build
stack install  # 安装到 ~/.local/bin
```

### 构建 Go CLI

```bash
cd go
go mod download
go build -o ucm ./cmd/ucm
```

### 运行测试

```bash
cd haskell
stack test
```

## 命令详解

### `ucm init [path]`
初始化代码仓库，创建 `.ucm` 目录和 SQLite 数据库。

### `ucm add <file> [message]`
1. 解析代码文件为 AST
2. 计算语义哈希（变量规范化后）
3. 检查数据库中是否已存在相同哈希
4. 如果存在，直接复用；否则存储
5. 创建 commit，更新 main 分支

### `ucm merge <branchA> <branchB>`
1. 查找两个分支的共同祖先
2. 对每个模块进行三路结构化合并
3. 检测并处理重命名冲突
4. 如果无冲突，创建 merge commit

### `ucm history <hash>`
1. 从指定哈希开始，递归遍历所有依赖和被依赖
2. 构建依赖图谱（节点类型区分颜色和形状）
3. 输出 Graphviz DOT 格式

## 核心技术细节

### 变量规范化算法

```haskell
-- 输入：\x -> x + 1   和   \y -> y + 1
-- 输出：\0 -> 0 + 1  （两者相同）
canonicalize :: Expr -> Expr
```

变量按绑定顺序分配 ID (0, 1, 2, ...)，与原始名称无关。

### 语义哈希计算

```haskell
hashFunction :: FunctionDef -> Hash
hashFunction func = computeHash $
  -- 只使用类型和规范化后的函数体，忽略函数名
  (funcType func, canonicalize (funcBody func))
```

### Merkle DAG 结构

```
Commit (hash1)
  ├── Module Math (hash2)
  │   ├── Function add (hash3)
  │   │   └── Expr \x y -> x + y (hash4)
  │   └── Function multiply (hash5)
  │       └── Expr \x y -> x * y (hash6)
  └── Parent commit (hash0)
```

每个节点的哈希包含其子节点的哈希，形成有向无环图。

### 结构化合并算法

```haskell
structuralMerge :: Expr -> Expr -> Expr -> Expr
structuralMerge base a b
  | hashExpression a == hashExpression b = a  -- 两边相同
  | hashExpression a == hashExpression base = b  -- a 未变，采用 b
  | hashExpression b == hashExpression base = a  -- b 未变，采用 a
  | otherwise = mergeExpr base a b  -- 递归合并子结构
```

## 示例演示

### 1. 语义去重

```bash
# 这两个文件语义相同，只是变量名不同
ucm hash examples/Math.u
ucm hash examples/Math_renamed.u
# 输出的哈希完全相同！
```

### 2. 完整工作流

```bash
# Windows PowerShell
.\go\examples\demo.ps1

# 或者 Linux/Mac
bash ./go/examples/demo.sh
```

### 3. 可视化依赖图谱

```bash
ucm history <commit-hash> | dot -Tpng > graph.png
start graph.png  # Windows
# open graph.png  # Mac
# xdg-open graph.png  # Linux
```

## 扩展方向

1. **更多类型**：支持自定义数据类型、多态类型
2. **增量解析**：只重新解析修改的部分
3. **远程同步**：支持推送/拉取到远程仓库
4. **交互式冲突解决**：提供 UI 来解决合并冲突
5. **性能优化**：哈希缓存、并行解析
6. **语言支持**：扩展解析器支持更多语言的 AST
