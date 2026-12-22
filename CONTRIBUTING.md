# 贡献指南

欢迎提交 Issue 与 Pull Request。

## 开发流程

1. Fork 仓库并新建分支：`git checkout -b feature/xxx`
2. 安装依赖：`Rscript scripts/install_packages.R`
3. 修改代码：统计函数放 `R/`，UI/交互放 `app.R`，保持核心函数不依赖 Shiny。
4. 为新功能补 testthat 测试，运行 `Rscript tests/testthat.R` 全部通过。
5. 提交 PR，说明改动目的、统计口径依据与测试结果。

## 统计代码规范

- 新的统计方法须注明文献依据与适用条件，并在 `docs/statistical-methods.md` 补充说明。
- 所有随机过程必须接受并记录随机种子。
- 警告信息用中文，指出具体变量/行号与建议处理方式。
- 不得把真实患者数据提交进仓库；示例数据只能是合成数据。

## 报告 Bug

请用 Issue 模板，附上：操作步骤、期望与实际结果、R 与包版本
（`sessionInfo()`）、以及可复现的最小合成数据（切勿附真实患者数据）。
