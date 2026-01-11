#!/bin/bash
# ============================================================================
# Git仓库初始化脚本
# ============================================================================

cd "$(dirname "$0")"

echo "正在初始化Git仓库..."

# 检查是否已经是git仓库
if [ -d ".git" ]; then
    echo "⚠️  已经是git仓库，跳过初始化"
else
    echo "初始化新的git仓库..."
    git init
fi

# 创建.gitignore（如果不存在）
if [ ! -f ".gitignore" ]; then
    echo "创建.gitignore文件..."
    # .gitignore内容已在之前创建
fi

# 添加所有文件
echo "添加文件到git..."
git add .gitignore
git add *.R
git add *.md
git add config/*.R
git add README*.md

# 显示状态
echo ""
echo "当前git状态："
git status --short

echo ""
echo "✅ Git仓库准备完成！"
echo ""
echo "下一步操作："
echo "1. 在GitHub上创建新仓库（https://github.com/new）"
echo "2. 运行以下命令连接远程仓库并推送："
echo "   git commit -m 'Initial commit: Ando2024 replication code'"
echo "   git remote add origin https://github.com/YOUR_USERNAME/YOUR_REPO_NAME.git"
echo "   git branch -M main"
echo "   git push -u origin main"
echo ""

