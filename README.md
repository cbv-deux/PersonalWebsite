# 蒋济仁的数学主页

这是 [原个人主页](https://cbv-deux.github.io/PersonalWebsite/) 的 Kodama Markdown 源码。原仓库的提交历史、照片和文档均已保留，原有五个 HTML 页面现在由 `trees/` 下的 Markdown 生成。

在这台电脑上，从外层的 `D:\quan\PersonalWebsite` 编辑和构建本站。里面原有的同名子目录只是旧版克隆，未改动，也不会随新项目上传。

| 想修改的内容 | 源文件 |
| --- | --- |
| 首页、栏目入口、联系方式 | [trees/index.md](trees/index.md) |
| 自我介绍 | [trees/info.md](trees/info.md) |
| 数学文章 | [trees/articles.md](trees/articles.md) |
| 讨论班和课程笔记 | [trees/notes.md](trees/notes.md) |
| 石楠雅居诗歌 | [trees/poets.md](trees/poets.md) |

照片在 `assets/MyPhoto.png`，PDF 和代码附件在 `assets/files/`。Markdown 正文中的 `[笔记](./notes)` 由 Kodama 转成站内链接。本站页面都在同一层，资源链接用 `./assets/文件名`，不要写成以 `/` 开头的路径。不要直接编辑生成的 HTML。

## Windows 本地预览

在 PowerShell 中运行以下命令。安装脚本使用 [Kodama v1.4.0 官方发行版](https://github.com/kodama-community/kodama/releases/tag/v1.4.0)，检查 SHA-256 后把 Windows x64 版安装到仓库的 `.tools/`，不修改系统 PATH。已有同一版本时会直接复用。

```powershell
cd 'D:\quan\PersonalWebsite'
powershell.exe -NoProfile -ExecutionPolicy Bypass -File .\scripts\install-kodama.ps1
.\.tools\kodama-1.4.0\kodama.exe serve
```

打开终端打印的本地地址。保存 Markdown 会自动重新构建，按 `Ctrl+C` 停止预览。当前内容只用 Markdown，不需要安装 Typst。

## 生成静态文件

```powershell
.\.tools\kodama-1.4.0\kodama.exe check --strict
.\.tools\kodama-1.4.0\kodama.exe build --no-cache
```

产物在 `dist/`。已有 `index.html`、`info.html`、`articles.html`、`notes.html` 和 `poets.html` 的访问路径保持不变。工具、缓存和产物不需要提交到 Git。

## 发布到 GitHub Pages

1. 打开目标 GitHub 仓库的 **Settings → Pages**，在 **Build and deployment → Source** 选择 **GitHub Actions**。
2. 把 Markdown 源码和配置的提交推送到目标仓库的 `main` 分支。当前 `origin` 指向原站仓库 `cbv-deux/PersonalWebsite`。如果部署到另一个仓库，先把 `origin` 改成该仓库的 URL。
3. 在 **Actions → Deploy to GitHub Pages** 查看运行结果。如果先推送、后修改了 Pages 的 Source，可以在此点击 **Run workflow** 手动运行一次。

```powershell
git push -u origin main
```

[发布工作流](.github/workflows/pages.yml) 在 GitHub 上验证 Markdown、重新构建 `dist/` 并部署。站内链接使用相对路径，发布到 `/PersonalWebsite/` 或改用其他仓库名时无需修改链接。详见 [GitHub Pages 自定义工作流文档](https://docs.github.com/en/pages/getting-started-with-github-pages/using-custom-workflows-with-github-pages)。
