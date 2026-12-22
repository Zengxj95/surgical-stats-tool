# 重新生成模板与合成示例数据：Rscript scripts/generate_assets.R
root <- normalizePath(file.path(dirname(sub(
  "^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
for (f in c("utils.R", "validation.R", "template.R")) {
  source(file.path(root, "R", f), encoding = "UTF-8")
}
dir.create(file.path(root, "templates"), showWarnings = FALSE)
dir.create(file.path(root, "data"), showWarnings = FALSE)
generate_template(file.path(root, "templates", "clinical_template.xlsx"))
example <- generate_example_data(n = 300, seed = 20261222)
writexl::write_xlsx(list(data = example, dictionary = clinical_dictionary(),
                         instructions = template_instructions()),
                    file.path(root, "data", "example.xlsx"))
utils::write.csv(example, file.path(root, "data", "example.csv"),
                 row.names = FALSE, fileEncoding = "UTF-8")
message("已生成 templates/clinical_template.xlsx 与 data/example.{xlsx,csv}")
