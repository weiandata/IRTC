# IRTC 上传 CRAN 全流程详细指南

> 本指南面向第一次向 CRAN 提交 R 包的作者，覆盖从准备、检查、构建、提交到收到结果后处理的**完整流程**，并列出 IRTC 的包级合规检查要求。
>
> 1.1.3 的[核验与提交记录](https://github.com/weiandata/IRTC/issues/29)以 1.1.2 为上一个 CRAN 版本。
> 本地检查、win-builder R-devel 和正式提交须使用同一份源码包。
>
> 更新提交与首次提交的差别（见下文“更新提交要点”）：不再有 “New submission” NOTE，
> 但需要在 `cran-comments.md` 里说明本次改了什么、是否破坏向后兼容、以及下游依赖
> 的检查结果。
>
> 历史：**1.1.1 已通过 CRAN 审核并上架**（2026-07，IRTC 首个 CRAN 版本）。提交前完整
> `R CMD check --as-cran` 为 0 ERROR、0 WARNING、1 NOTE（“New submission” + 拼写
> 误报）；win-builder R-devel 复验同为 1 NOTE。
>
> **1.1.0 曾被 incoming 自动预检退回**（2 ERROR / 1 WARNING）。退回原因、根因分析与
> 修复方式见 [CRAN 提交实战记录：1.1.0 被拒与 1.1.1 重投](cran-submission-1.1.1-zh.md)。
> 本指南讲“该怎么做”，那篇讲“实际发生了什么”。

---

## 0. 一句话流程

> 构建候选包 → 本地完整检查 → 核实 CI 和 win-builder R-devel → 写提交说明 → 核对 SHA-256 和队列 → 上传该源码包 → 维护者确认邮件 → 等待 CRAN 审核 → 检查上架版本与安装结果。

---

## 1. 提交前必须确认的事项（针对 IRTC）

### 1.1 维护者必须是你本人
CRAN 会给 `DESCRIPTION` 里 `cre`（maintainer）那个邮箱发**确认邮件**，你必须能收到并点击确认。当前已设为：

```
person("Kunxiang", "Ma", role = c("aut", "cre"), email = "makunxiang@weiandata.com")
```

姓名与邮箱已随 1.1.0 / 1.1.1 提交并由 CRAN 确认送达。如需变更，编辑仓库根目录 `DESCRIPTION` 的 `Authors@R`。维护者邮箱要长期有效，CRAN 后续所有沟通都走这个邮箱。

### 1.2 所有权、许可证与依赖边界（重要）

提交前逐项确认：

1. `DESCRIPTION` 的 `Authors@R` 与 `inst/COPYRIGHTS` 权属一致；公司为 `cph`，Kunxiang Ma 为 `aut` 和 `cre`。
2. 许可证保持 GPL (>= 2)，源码文件保留 `SPDX-License-Identifier: GPL-2.0-or-later`，分发源码包包含完整对应源码。
3. MASS、mvtnorm 和 sfsmisc 是外部运行依赖，其源码没有打包进 IRTC；依赖边界在 `inst/COPYRIGHTS` 中说明。
4. 公司联系邮箱统一为 `contact@weiandata.com`，维护者邮箱统一为 `makunxiang@weiandata.com`。
5. `R CMD check --as-cran` 必须为 0 ERROR、0 WARNING；无法消除的 NOTE 要在 `cran-comments.md` 解释。

### 1.3 包名是否冲突
提交前确认 `IRTC` 这个名字**未被占用**且不过于通用：

```r
# 在联网的 R 里查询 CRAN 现有包名
available::available("IRTC")        # 需要 install.packages("available")
# 或直接看： https://cran.r-project.org/web/packages/IRTC/  （404 即可用）
```

若已被占用或被认为太通用，需改名（见附录 A）。

---

## 2. 环境准备

```r
install.packages(c("devtools", "rhub", "spelling", "urlchecker"))
# Windows 还需 Rtools；macOS 需 Xcode 命令行工具 (xcode-select --install)
```

IRTC 含 C++。请通过源码安装和加载测试核实编译环境。单独构建源码包不会验证编译。

---

## 3. 本地完整检查（必须全绿）

**包本身就在仓库根目录**（`DESCRIPTION` 与 `.git` 同级），没有 `IRTC/` 子目录。

```bash
# 在已复核的提交上建立独立目录，保留之前的构建结果。
work="$(mktemp -d)"
mkdir "$work/IRTC"
git archive --format=tar HEAD | tar -x -C "$work/IRTC"
cd "$work/IRTC"
Rscript --vanilla scripts/verify-release-1.1.3.R
shasum -a 256 ../IRTC_1.1.3.tar.gz
```

完整流程会保留检查目录和参考手册。对同一个源码包单独复检时，可运行
`R CMD check --as-cran ../IRTC_1.1.3.tar.gz`。如果更换了源码包，请重新完成各项检查。

**更新包的目标为 0 ERROR、0 WARNING、0 NOTE。** 核实每条提示的原因。首次提交提示不适用于更新包。

也可用 devtools（等价、更友好）：

```r
devtools::check(".", args = "--as-cran")
```

---

## 4. 多平台检查（win-builder R-devel 为必做项）

CRAN 在多个系统上编译你的包，本机过了不代表别的平台过。

> **这不是可选项。** 1.1.0 被退回的两个 ERROR **只在 r-devel 上复现**：测试把
> `"R version"` 写死进断言，而 r-devel 的 `R.version.string` 开头是
> `"R Under development (unstable)"`。本地开发机和仓库的 GitHub Actions 跑的都是
> R release，结构上就测不到这类失败。**提交前必须跑一次 win-builder R-devel。**
> 详见 [实战记录](cran-submission-1.1.1-zh.md)。

到 <https://win-builder.r-project.org/upload.aspx> 的 R-devel 栏上传已通过本地检查的源码包。记录文件名、SHA-256 和上传时间。等待维护者收到的结果链接，核实版本、完整日志和检测报告。Linux R-devel 检查可以提供补充证据。下列命令用于其他辅助检查。

```r
# 4.2 R-hub v2（多平台；需要包在 GitHub 仓库里）
rhub::rhub_setup()      # 一次性：在你的 GitHub 仓库配置 workflow
rhub::rhub_check()      # 选 linux / macos / windows 等平台

# 4.3 拼写检查
spelling::spell_check_package(".")   # 专有名词加入 inst/WORDLIST
```

至少跑 **win-builder 的 R-devel**，这是 CRAN 最常用的门槛。

---

## 5. 写 `cran-comments.md`

记录本次修正的影响、兼容性、需要重新计分或拟合的情形、反向依赖检查、实际使用的系统与 R 版本、错误警告提示数量及解释。核对本次检查日志后再填写。更新包不能沿用首次提交的说明。

---

## 6. 提交

1. 确认维护者已批准发布，主分支和发布 PR 检查均成功，win-builder R-devel 结果可核实。核对 CRAN 在架版本、提交队列、维护者邮箱以及提交入口是否开放。
2. 在 <https://cran.r-project.org/submit.html> 选择已核对校验值的 `IRTC_1.1.3.tar.gz`，填写维护者信息与提交说明。会重新构建源码包的命令只用于预演。
3. 核对提交页面的元数据和声明后提交一次，保存回执。若上传响应不确定，请先查队列与邮件，避免重复提交。
4. 由维护者本人通过邮件确认。收到回执不代表上架。待 CRAN 接受后，再核对版本、源码包和安装情况。

---

## 7. 提交之后会发生什么

1. **确认邮件**：维护者收到后核实包名、版本和来源，再亲自确认。
2. **自动 incoming 检查**：CRAN 机器人在 Windows/Linux 上重新 `--as-cran` 检查。
   - 全过 → 进入 `newbies` 人工队列（首次提交一定走人工）。
3. **人工审稿**：志愿者审查。常见反馈：
   - 要求把 `Description` 里的软件包名按规范加单引号。
   - 要求方法附**带 DOI 的文献引用**：`Authors (year) <doi:...>`。
   - 要求 `\value` 文档完整、例子不要 `\dontrun` 滥用、不写临时文件到用户目录等。
   - 可能要求进一步说明包的非平凡功能、许可证或依赖边界。
4. **结果**：
   - **通过** → 几天内出现在 CRAN，自动多平台构建二进制包。
   - **要求修改** → 按邮件意见修改并确定版本号，重跑检查，重新提交，并在 `cran-comments.md` 里写 “Resubmission” 及本次改了什么。

---

## 8. 常见被拒原因清单（提前自查）

> 标 ⚠️ 的两条是 IRTC 1.1.0 **实际被退回的原因**，见 [实战记录](cran-submission-1.1.1-zh.md)。

| 原因 | 自查/修复 |
|---|---|
| ⚠️ Rd 里有非 ASCII（尤其 CJK）字符 | PDF 手册必炸（`Unicode character ... not set up for use with LaTeX`）。`Encoding: UTF-8` **不解决**此问题。`\usage` 用 `\uxxxx` 转义；正文用 `man/macros/irtc.Rd` 的 `\zh` 宏。自查：`LC_ALL=C grep -rn '[^ -~]' man/` |
| ⚠️ 测试把 R 自身的输出措辞写死 | 版本串/错误消息随 R 版本变化，r-devel 上会挂。与 `R.version.string` 等变量比对，勿用字面量。必须跑 win-builder R-devel 才能发现 |
| `Description` 以包名或 “This package” 开头 | 已避免（以 “Self-contained …” 开头） |
| 软件/包名未加单引号 | 按 CRAN 规范检查 `Description` 中的软件包名 |
| 方法无文献引用 | 可在 `Description` 末尾加 `Adams, Wilson & Wang (1997) <doi:...>`（见附录 B） |
| 例子运行过慢（>5s）或用 `\dontrun` 掩盖 | 大计算用 `\donttest{}` 包裹；本包已用 |
| 写文件到非临时目录 | 本包不写文件；如加示例注意用 `tempdir()` |
| 改全局 `options()`/`par()` 不还原 | 本包未改；如加注意 `on.exit()` 复原 |
| 维护者邮箱无法送达 | 确认 `makunxiang@weiandata.com` 可用 |
| 与现有包功能高度重合 | 在提交说明中明确 IRTC 的非平凡功能和使用场景 |
| `LICENSE` 与协议不符 | GPL (>=2) 标准协议，无需附 `LICENSE` 文件 |

---

## 9. 提交后维护义务

- CRAN 会持续在 R-devel 上跑你的包。一旦因上游变化**报错**，你会收到邮件，须在**限期（通常 2 周）内修复**，否则包被 archive（下架）。
- 因此维护者邮箱必须长期有效、定期查看。

---

## 附录 A：若需改包名

1. 改 `DESCRIPTION` 的 `Package:` 字段。
2. 把 `IRTC-package.Rd`、`R/IRTC-package.R`（若有）、NAMESPACE 里相关引用同步改名。
3. C++ 里 `// [[Rcpp::export]]` 的函数名不必改（与包名无关），但 `RcppExports` 重新生成：`Rcpp::compileAttributes()`。
4. 重新 `R CMD build` + `--as-cran`。
5. 用 `available::available("新名")` 确认可用。

## 附录 B：给 Description 加文献引用（可选但常被要求）

在 `Description:` 末尾追加一句，例如多维 IRT 的奠基文献：

```
Methodology follows Adams, Wilson and Wang (1997) <doi:10.1177/0146621697211001>.
```

> 提交前**务必核对 DOI 真实有效**（CRAN 会检查）。不确定就不要写错的 DOI——宁可不加。

## 附录 C：关键命令速查

```bash
Rscript --vanilla scripts/verify-release-1.1.3.R
shasum -a 256 ../IRTC_1.1.3.tar.gz
```

---

## 附：更新提交要点（1.1.2 及以后）

首次提交与更新提交的流程基本一致，差别集中在下面几点。

1. **版本号必须高于 CRAN 上的现有版本。** `DESCRIPTION` 的 `Version` 与 `Date`
   都要更新；`NEWS.md` 顶部新增本版条目（CRAN 会读它）。

2. **不再有 “New submission” NOTE。** 如果检查结果里还有 NOTE，它就是真问题，
   不能再用“首次提交”解释过去。目标是 0 ERROR / 0 WARNING / 0 NOTE。

3. **`cran-comments.md` 要写清三件事**：
   - 本版改了什么（一两句话，指向 `NEWS.md`）；
   - **兼容性与迁移**。1.1.3 修正了部分计分、分步难度和估计结果，应说明需要重新分析的情况。原生函数仅接受注册符号。
   - **下游依赖（reverse dependencies）的检查结果**。用
     `tools::check_packages_in_dir()` 或 `revdepcheck::revdep_check()` 跑一遍；
     若目前没有下游包，写明 “no reverse dependencies”。

4. **PDF 手册必须真的构建过。** 本地检查不要加 `--no-manual`——1.1.0 被退回的
   LaTeX 错误就是被这个参数遮住的。确认输出里有
   `checking PDF version of manual ... OK`。

   直接跑 `Rscript scripts/verify-release-1.1.3.R` 即可：这个脚本把上述检查
   全部串成一道关卡，任何一项不达标都会停下来。它不会传 `--no-manual`，并且
   会断言生成的手册中不含 CJK 字符——也就是 1.1.0 栽的那个跟头。

5. **win-builder R-devel 仍是必做项**，理由同上文：1.1.0 的测试失败只在 r-devel
   上复现。

6. 如需重新提交，按 CRAN 的反馈决定版本和说明。请在
   `cran-comments.md` 顶部写 “Resubmission” 及本次改动。
