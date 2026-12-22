# 本地运行说明

外科临床研究统计工具在自己电脑上运行的方法。数据全程不出本机，
不需要联网（装包时除外）。

## 每次运行（日常使用，3 步）

前提：已经装好 R、RStudio，并且成功运行过一次（包已装好）。

1. 打开 **RStudio**。
2. 菜单 **Session → Set Working Directory → Choose Directory**，
   选择工具所在的文件夹（里面有 `app.R` 的那个文件夹）。
3. 在左下角 **Console** 里运行：

   ```r
   source("scripts/run_app.R")
   ```

4. 浏览器会自动打开工具页面；如果没自动打开，手动访问
   <http://127.0.0.1:3838>。

就这么多。不需要每次重装包，也不需要重新下载。

## 用完怎么停

- 关掉浏览器页面后，回到 RStudio 的 Console，
  点右上角红色停止按钮，或按 **Esc** 键。
- Console 显示 `Listening on http://127.0.0.1:3838` 期间是正常运行状态，
  不是卡死；这段时间 Console 不能输入其他命令。

## 第一次运行 / 换新电脑

1. 安装 R 和 RStudio（官网免费下载，默认选项即可）。
2. 从 GitHub 仓库 **Code → Download ZIP** 下载并解压
   （或在 Releases 页下载对应版本的 Source code zip）。
3. RStudio 里把工作目录设到解压后的文件夹（同上第 2 步）。
4. Console 里先装依赖包（只需一次，约几分钟；
   弹窗问是否从源码编译时选 **No**）：

   ```r
   source("scripts/install_packages.R")
   ```

5. 看到「依赖包安装完成」后，再运行：

   ```r
   source("scripts/run_app.R")
   ```

## 更新到新版本

1. 到 GitHub 仓库下载最新 ZIP（或 Releases 页对应版本），
   解压到**新文件夹**，不要覆盖旧文件夹（保留旧版可回退）。
2. 工作目录切到新文件夹。
3. 如果新版增加了依赖包，先跑一次
   `source("scripts/install_packages.R")`（已装的包会自动跳过）。
4. `source("scripts/run_app.R")` 启动。

你的数据文件不在工具文件夹里，更新不会影响数据；
分析时在第 2 步「数据上传」重新选择 Excel 即可。

## 常见问题

| 现象 | 处理 |
|---|---|
| 报错 `cannot open file 'scripts/run_app.R'` | 工作目录不对，重新做 Session → Set Working Directory，选有 `app.R` 的文件夹 |
| 报错 `there is no package called 'xxx'` | 跑一次 `source("scripts/install_packages.R")` 再启动 |
| 浏览器打不开 127.0.0.1:3838 | 看 Console 是否显示 Listening；没有就先停止（Esc）再重新运行；或换一个浏览器 |
| 提示端口被占用 | 上次没停干净：Console 按 Esc 停掉，或关掉 RStudio 重开 |
| 页面打开但按钮没反应 | 等 Console 不再刷日志再操作；大文件上传需要几秒 |
| 中文显示乱码 | 确认 RStudio 里 Tools → Global Options → Code → Saving 的默认编码为 UTF-8 |

## 数据安全提醒

- 上传的 Excel 只在本机内存中处理，不联网、不保存到工具文件夹。
- 报告和三线表导出到浏览器默认下载文件夹。
- 上传前请确认数据已去标识化（无姓名、住院号、身份证号等）。
