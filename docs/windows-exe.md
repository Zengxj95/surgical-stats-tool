# 打包成 Windows exe

用 [RInno](https://r-packages.io/packages/RInno) + Inno Setup 把 Shiny 应用
打成安装程序 exe：对方双击安装、桌面快捷方式启动，不需要懂 R，
数据全程在本机（本地启动 Shiny 服务 + 浏览器/Electron 界面）。

## 打包步骤（在你的 Windows 电脑上）

1. 装好 R 和 RStudio（打包机需要，最终用户不需要）。
2. RStudio Console 里装一次打包工具：

   ```r
   install.packages("RInno")
   RInno::install_inno()   # 下载安装 Inno Setup
   ```

3. 在仓库根目录运行打包脚本：

   ```r
   source("packaging/windows/build_installer.R")
   ```

   脚本会把 `app.R`、`R/`、`data/`、`templates/` 复制到
   `packaging/windows/stage/`，在那里生成安装框架并编译，
   不污染仓库本身。
4. 产物在 `packaging/windows/stage/RInno_installer/`，
   形如 `外科临床研究统计工具_setup.exe`。

## 分发

- 把 exe 上传到 GitHub Release 页面作为附件（Release 编辑页
  Attach binaries 拖入），别人下载对应版本即可。
- 也可以直接发给科室同事内网使用。

## 注意事项

- `include_R = TRUE` 把 R 本体和全部依赖包打进安装包，
  体积约 300–500 MB，首次安装/启动会把包解到本地，稍慢属正常。
- 未做代码签名，首次运行 Windows SmartScreen 会拦截，
  点「更多信息 → 仍要运行」；杀毒软件也可能扫描较久。
  正式对外分发可考虑购买代码签名证书。
- exe 只支持 Windows；Mac/Linux 用户继续用源码 + RStudio 或 Docker。
- 每次发新版，改完代码后重跑打包脚本，生成新 exe 挂到对应 Release。
- 应用默认用 Chrome 的 app 模式打开界面；对方没装 Chrome 时，
  把脚本里 `user_browser` 改为 `"firefox"` 或 `"edge"` 重新打包。
