# 部署说明

## 本地运行

```bash
Rscript scripts/install_packages.R
Rscript scripts/run_app.R          # http://127.0.0.1:3838
Rscript scripts/run_app.R 8080     # 指定端口
```

## Docker（推荐自建部署）

```bash
docker build -t surgical-stats-tool .
docker run -d --name surgical-stats -p 3838:3838 --restart unless-stopped surgical-stats-tool
docker logs -f surgical-stats
```

镜像基于 rocker/shiny，含中文字体（fonts-noto-cjk）保证图内中文不乱码。
容器以非 root 的 shiny 用户运行，上传数据仅在会话内存中。

## 反向代理 + HTTPS + 登录（生产必备）

应用本身不含用户认证。生产环境务必在前面加一层：

- Caddy 示例（自动 HTTPS + 基本认证）：

```
stats.example.com {
    basicauth {
        researcher <bcrypt-hash>
    }
    reverse_proxy 127.0.0.1:3838
}
```

- Nginx 需配置 WebSocket 转发（Shiny 依赖）：
  `proxy_http_version 1.1; proxy_set_header Upgrade $http_upgrade;`
  `proxy_set_header Connection "upgrade";` 并调大
  `client_max_body_size 30m;` 与 `proxy_read_timeout`。

## shinyapps.io / Posit Connect

见 README「部署到 shinyapps.io」一节。注意免费额度与数据合规：
患者数据（即使脱敏）上传到第三方云前须确认机构政策允许。

## GitHub Actions

`.github/workflows/ci.yml`：push/PR 到 main 时跑单元测试、语法检查并构建
Docker 镜像。如需自动部署，可在此基础上加镜像推送（GHCR）与服务器拉取步骤，
密钥放仓库 Secrets，不要写进代码。

## 运维清单

- [ ] HTTPS + 登录认证已启用
- [ ] 上传大小上限与服务器磁盘监控
- [ ] 审计日志（谁、何时、上传了什么文件名的文件；不记录数据内容）
- [ ] 定期更新 R 与包版本，更新后跑一遍 `Rscript tests/testthat.R`
- [ ] 备份：应用无状态，只需备份代码仓库
