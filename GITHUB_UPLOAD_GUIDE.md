# GitHub上传指南

## 📋 步骤说明

由于当前目录可能处于父级git仓库中，我为您创建了一个初始化脚本。请按照以下步骤操作：

## 方法一：使用初始化脚本（推荐）

### 1. 运行初始化脚本

```bash
cd /Users/Hongyu/Desktop/LQ/hedge_ratio/ando2024_complete
bash setup_git.sh
```

### 2. 提交代码

```bash
git commit -m "Initial commit: Ando2024 replication code - Complete implementation"
```

### 3. 在GitHub上创建新仓库

1. 访问 https://github.com/new
2. 输入仓库名称（如：`ando2024-replication`）
3. 选择Public或Private
4. **不要**勾选"Initialize this repository with a README"
5. 点击"Create repository"

### 4. 连接远程仓库并推送

将`YOUR_USERNAME`和`YOUR_REPO_NAME`替换为您的GitHub用户名和仓库名：

```bash
git remote add origin https://github.com/YOUR_USERNAME/YOUR_REPO_NAME.git
git branch -M main
git push -u origin main
```

如果您的GitHub用户名是`yourusername`，仓库名是`ando2024-replication`，则命令为：

```bash
git remote add origin https://github.com/yourusername/ando2024-replication.git
git branch -M main
git push -u origin main
```

## 方法二：手动初始化（如果脚本不工作）

### 1. 初始化git仓库

```bash
cd /Users/Hongyu/Desktop/LQ/hedge_ratio/ando2024_complete
git init
```

### 2. 添加文件

```bash
# 添加核心代码文件
git add .gitignore
git add *.R
git add *.md
git add config/
```

### 3. 提交

```bash
git commit -m "Initial commit: Ando2024 replication code"
```

### 4. 在GitHub创建仓库并推送

（同方法一的步骤3和4）

## 🔐 认证方式

### 使用Personal Access Token（推荐）

如果推送时要求输入密码：

1. 访问 https://github.com/settings/tokens
2. 点击"Generate new token (classic)"
3. 选择权限：至少勾选`repo`
4. 复制生成的token
5. 推送时：
   - 用户名：您的GitHub用户名
   - 密码：使用刚才复制的token

### 使用SSH（如果已配置）

如果您的GitHub已配置SSH密钥，可以使用SSH URL：

```bash
git remote add origin git@github.com:YOUR_USERNAME/YOUR_REPO_NAME.git
git push -u origin main
```

## 📝 包含的文件

以下文件将被上传：

- ✅ 所有R源代码文件（`*.R`）
- ✅ 配置文件（`config/`目录）
- ✅ README文档（`*.md`）
- ✅ `.gitignore`文件
- ❌ 数据文件（已在.gitignore中排除）
- ❌ 结果文件（已在.gitignore中排除）
- ❌ PDF文件（已在.gitignore中排除）

## ⚠️ 注意事项

1. **不要上传大文件**：数据文件和结果文件已在.gitignore中排除
2. **检查敏感信息**：确保代码中没有硬编码的密码或API密钥
3. **论文PDF**：如果论文PDF太大，可以考虑不包含它

## 🚀 快速命令总结

```bash
# 1. 初始化（如果还没做）
cd /Users/Hongyu/Desktop/LQ/hedge_ratio/ando2024_complete
git init

# 2. 添加文件
git add .gitignore *.R *.md config/

# 3. 提交
git commit -m "Initial commit: Ando2024 replication code"

# 4. 添加远程仓库（替换为您的仓库URL）
git remote add origin https://github.com/YOUR_USERNAME/YOUR_REPO_NAME.git

# 5. 推送到GitHub
git branch -M main
git push -u origin main
```

## 📧 需要帮助？

如果遇到问题，请检查：
- Git是否正确安装：`git --version`
- 是否在正确的目录：`pwd`
- GitHub认证是否正确设置
- 网络连接是否正常

