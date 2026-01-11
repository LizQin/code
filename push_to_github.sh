#!/bin/bash
# GitHub上传脚本
# 请直接在终端中运行此脚本

cd "$(dirname "$0")"

echo "🚀 开始GitHub上传流程..."
echo ""

# 1. 添加内容到README（追加）
echo "# code" >> README.md
echo "✅ README.md已更新"

# 2. 初始化git仓库
echo ""
echo "正在初始化git仓库..."
git init
echo "✅ Git仓库已初始化"

# 3. 添加README.md
echo ""
echo "正在添加README.md..."
git add README.md
echo "✅ README.md已添加到暂存区"

# 4. 提交
echo ""
echo "正在提交..."
git commit -m "first commit"
echo "✅ 提交完成"

# 5. 重命名分支为main
echo ""
echo "正在重命名分支为main..."
git branch -M main
echo "✅ 分支已重命名为main"

# 6. 添加远程仓库
echo ""
echo "正在添加远程仓库..."
git remote add origin https://github.com/LizQin/code.git
echo "✅ 远程仓库已添加"

# 7. 推送到GitHub
echo ""
echo "正在推送到GitHub..."
echo "⚠️  如果提示输入用户名和密码，请使用GitHub用户名和Personal Access Token"
git push -u origin main
echo "✅ 推送完成！"

echo ""
echo "🎉 完成！您的代码已上传到 https://github.com/LizQin/code"

