# calc.R — 2026년 11월 소비자물가동향: 원자료(보도자료 PDF) → 정제 데이터 → 결과 파일.
#
#   Rscript stories/2026-12-07-cpi-2026-11/analysis/calc.R [결과 파일 경로]
#
# 하는 일
#   1. 원자료 PDF 를 pdftotext -layout 으로 글로 푼다           → data/clean/release.txt
#   2. 월별 지수 표 다섯과 품목성질별 표를 읽는다               → data/clean/cpi_monthly.csv · cpi_by_type.csv
#   3. 검산 — 공표된 등락률을 지수에서 다시 계산해 맞대어 본다   → analysis/checks.json
#   4. 기사에 쓸 숫자를 낸다 (반올림하지 않는다)                → analysis/results.json
# 원자료를 고치지 않는다. 숫자를 손으로 적지 않는다 — 전부 PDF 의 표에서 읽는다.
suppressPackageStartupMessages(library(jsonlite))

args <- commandArgs(trailingOnly = FALSE)
here <- dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", args[grep("^--file=", args)]), fixed = TRUE)))   # Rscript 는 경로의 빈칸을 ~+~ 로 바꿔 넘긴다
story <- dirname(here)
out <- commandArgs(trailingOnly = TRUE)
out <- if (length(out) >= 1) out[1] else file.path(story, "analysis", "results.json")
slug <- basename(story)
SRC <- "D-01"
raw <- file.path(story, "data", "raw", "D-01-cpi-2026-11-press-release.pdf")
clean <- file.path(story, "data", "clean")
dir.create(clean, showWarnings = FALSE, recursive = TRUE)

# ── 1. 글로 풀기
txt_path <- file.path(clean, "release.txt")
if (system2("pdftotext", c("-layout", shQuote(raw), shQuote(txt_path))) != 0) stop("pdftotext 실패")
L <- readLines(txt_path, encoding = "UTF-8", warn = FALSE)

nums <- function(line) as.numeric(gsub(",", "", regmatches(line, gregexpr("-?[0-9][0-9,]*\\.?[0-9]*", line))[[1]]))
months <- c("2025-11", "2025-12", sprintf("2026-%02d", 1:11))

# ── 2a. 월별 표 — 제목 줄 뒤에서 「지 수」 「전 월 비」 「전년동월비」 줄을 찾는다
monthly <- function(title, series) {
  i <- grep(title, L, fixed = TRUE)
  if (length(i) != 1) stop("표 제목을 하나로 찾지 못했다: ", title)
  blk <- L[(i + 1):(i + 12)]
  row <- function(pat) {
    r <- grep(pat, blk)
    if (length(r) < 1) stop("줄을 찾지 못했다: ", title, " / ", pat)
    v <- nums(sub(pat, "", blk[r[1]]))
    if (length(v) != 13) stop("열세 달이 아니다: ", title, " / ", pat, " — ", length(v))
    v
  }
  data.frame(series = series, month = months, index = row("^\\s*지\\s*수"), mom_published = row("^\\s*전\\s*월\\s*비"),
             yoy_published = row("^\\s*전년동월비"), stringsAsFactors = FALSE)
}
m <- rbind(
  monthly("< 월별 소비자물가지수 동향 >", "total"),
  monthly("< 월별 식료품및에너지제외지수 동향 >", "core_ex_food_energy"),
  monthly("< 월별 농산물및석유류제외지수 동향 >", "core_ex_agri_oil")
)
write.csv(m, file.path(clean, "cpi_monthly.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 2b. 생활물가 · 신선식품 — 한 줄에 (지수 · 전월비 · 전년동월비) × (2025년 11월 · 2026년 10월 · 2026년 11월)
three <- function(pat, series) {
  r <- grep(pat, L, perl = TRUE)
  vs <- Filter(function(v) length(v) == 11, lapply(L[r], function(x) nums(sub(pat, "", x, perl = TRUE))))
  if (length(vs) != 1) stop("열한 칸짜리 줄을 하나로 찾지 못했다: ", pat, " — ", length(vs))   # 같은 이름의 요약 줄(열세 칸)은 건너뛴다
  v <- vs[[1]]
  data.frame(series = series, items = v[1], weight = v[2], index_2025_11 = v[3], index_2026_10 = v[6], index_2026_11 = v[9],
             mom_2026_11 = v[10], yoy_2026_10 = v[8], yoy_2026_11 = v[11], stringsAsFactors = FALSE)
}
sub_idx <- rbind(three("^\\s*생활물가지수\\s+(?=[0-9])", "living"), three("^\\s*신선식품지수\\s+(?=[0-9])", "fresh"))

# ── 2c. 품목성질별 등락률과 기여도
i0 <- grep("< 품목성질별 등락률 및 기여도 >", L, fixed = TRUE)
i1 <- grep("^\\s*주1\\)", L)
if (length(i0) != 1 || length(i1) < 1) stop("품목성질별 표를 찾지 못했다")
blk <- L[i0:(min(i1[i1 > i0]) - 1)]
by_type <- function(pat, key) {
  r <- grep(pat, blk)
  if (length(r) != 1) stop("품목성질별 줄을 하나로 찾지 못했다: ", pat)
  v <- nums(sub(".*?(?=\\s[0-9,]+\\s+[0-9,.]+\\s+[0-9.]+\\s)", "", blk[r], perl = TRUE))
  if (length(v) != 7) stop("일곱 칸이 아니다: ", pat, " — ", length(v))
  data.frame(key = key, items = v[1], weight = v[2], index = v[3], mom = v[4], yoy = v[5], contrib_mom = v[6], contrib_yoy = v[7],
             stringsAsFactors = FALSE)
}
t <- rbind(
  by_type("<총지수>", "total"), by_type("-상\\s*품", "goods"), by_type("농축수산물", "agri"), by_type("\\(석유류\\)", "petroleum"),
  by_type("\\(가공식품\\)", "processed"), by_type("공업제품", "industrial"), by_type("-서\\s*비\\s*스", "services"),
  by_type("개인서비스", "personal_services"), by_type("\\(외식\\)", "dining")
)
write.csv(t, file.path(clean, "cpi_by_type.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ── 3. 검산
checks <- list()
add <- function(name, ok, detail = "") checks[[length(checks) + 1]] <<- list(name = name, pass = isTRUE(ok), detail = detail)
r1 <- function(x) round(x + sign(x) * 1e-9, 1)
for (s in unique(m$series)) {
  d <- m[m$series == s, ]
  mom <- (d$index[-1] / d$index[-13] - 1) * 100
  for (k in 2:13) add(sprintf("%s %s 전월비 — 지수에서 다시 계산", s, d$month[k]), abs(mom[k - 1] - d$mom_published[k]) < 0.0501,
                      sprintf("계산 %.3f · 공표 %.1f", mom[k - 1], d$mom_published[k]))
  yoy <- (d$index[13] / d$index[1] - 1) * 100
  add(sprintf("%s 2026-11 전년동월비 — 지수에서 다시 계산", s), r1(yoy) == d$yoy_published[13], sprintf("계산 %.3f · 공표 %.1f", yoy, d$yoy_published[13]))
}
for (k in seq_len(nrow(sub_idx))) {
  y <- (sub_idx$index_2026_11[k] / sub_idx$index_2025_11[k] - 1) * 100
  add(sprintf("%s 2026-11 전년동월비 — 지수에서 다시 계산", sub_idx$series[k]), r1(y) == sub_idx$yoy_2026_11[k], sprintf("계산 %.3f · 공표 %.1f", y, sub_idx$yoy_2026_11[k]))
}
tv <- function(key, col) t[t$key == key, col]
add("기여도 — 상품 + 서비스 = 총지수", abs(tv("goods", "contrib_yoy") + tv("services", "contrib_yoy") - tv("total", "contrib_yoy")) < 0.0101,
    sprintf("%.2f + %.2f · 총 %.2f", tv("goods", "contrib_yoy"), tv("services", "contrib_yoy"), tv("total", "contrib_yoy")))
add("두 표의 총지수가 같다", tv("total", "index") == m$index[m$series == "total" & m$month == "2026-11"])
add("가중치의 합이 1000", tv("total", "weight") == 1000)
n_fail <- sum(!vapply(checks, function(c) c$pass, logical(1)))
write_json(list(story = slug, n = length(checks), failed = n_fail, checks = checks), file.path(dirname(out), sub("results", "checks", basename(out))),
           auto_unbox = TRUE, pretty = TRUE, digits = NA)

# ── 4. 결과
V <- list()
put <- function(key, value, unit, kind, period, label) V[[key]] <<- list(value = value, unit = unit, kind = kind, period = period, from = I(SRC), label = label)
mi <- function(s, mo, col = "index") m[m$series == s & m$month == mo, col]
put("cpi_index_2026_11", mi("total", "2026-11"), "2020=100", "index", "2026-11", "소비자물가지수")
put("cpi_index_2025_11", mi("total", "2025-11"), "2020=100", "index", "2025-11", "소비자물가지수")
put("cpi_yoy_2026_11", (mi("total", "2026-11") / mi("total", "2025-11") - 1) * 100, "%", "percent", "2026-11", "소비자물가 전년동월비 (지수에서 계산)")
put("cpi_mom_2026_11", (mi("total", "2026-11") / mi("total", "2026-10") - 1) * 100, "%", "percent", "2026-11", "소비자물가 전월비 (지수에서 계산)")
for (mo in c("2026-08", "2026-09", "2026-10"))
  put(paste0("cpi_yoy_", gsub("-", "_", mo)), mi("total", mo, "yoy_published"), "%", "percent", mo, "소비자물가 전년동월비 (공표값)")
put("cpi_yoy_change_10_11", mi("total", "2026-11", "yoy_published") - mi("total", "2026-10", "yoy_published"), "%p", "pp", "2026-10/2026-11", "전년동월비의 한 달 변화 (공표값의 차)")
put("core_yoy_2026_11", (mi("core_ex_food_energy", "2026-11") / mi("core_ex_food_energy", "2025-11") - 1) * 100, "%", "percent", "2026-11", "식료품및에너지제외지수 전년동월비 (지수에서 계산)")
put("core_yoy_2026_10", mi("core_ex_food_energy", "2026-10", "yoy_published"), "%", "percent", "2026-10", "식료품및에너지제외지수 전년동월비 (공표값)")
put("core2_yoy_2026_11", (mi("core_ex_agri_oil", "2026-11") / mi("core_ex_agri_oil", "2025-11") - 1) * 100, "%", "percent", "2026-11", "농산물및석유류제외지수 전년동월비 (지수에서 계산)")
for (k in seq_len(nrow(sub_idx)))
  put(paste0(sub_idx$series[k], "_yoy_2026_11"), (sub_idx$index_2026_11[k] / sub_idx$index_2025_11[k] - 1) * 100, "%", "percent", "2026-11",
      paste(c(living = "생활물가지수", fresh = "신선식품지수")[sub_idx$series[k]], "전년동월비 (지수에서 계산)"))
nm <- c(petroleum = "석유류", dining = "외식", agri = "농축수산물", processed = "가공식품", services = "서비스", goods = "상품")
for (k in names(nm)) {
  put(paste0(k, "_yoy_2026_11"), tv(k, "yoy"), "%", "percent", "2026-11", paste(nm[k], "전년동월비 (공표값)"))
  put(paste0(k, "_contrib_2026_11"), tv(k, "contrib_yoy"), "%p", "pp", "2026-11", paste(nm[k], "기여도 (공표값)"))
}
put("total_contrib_2026_11", tv("total", "contrib_yoy"), "%p", "pp", "2026-11", "총지수 전년동월비 기여도 합 (공표값)")
put("services_share_2026_11", tv("services", "contrib_yoy") / tv("total", "contrib_yoy") * 100, "%", "percent", "2026-11", "상승분 가운데 서비스의 몫 (기여도의 비)")
put("petroleum_dining_share_2026_11", (tv("petroleum", "contrib_yoy") + tv("dining", "contrib_yoy")) / tv("total", "contrib_yoy") * 100, "%", "percent", "2026-11",
    "상승분 가운데 석유류와 외식의 몫 (기여도의 비)")
put("checks_n", length(checks), "건", "count", "2026-11", "검산 항목 수")
put("checks_failed", n_fail, "건", "count", "2026-11", "어긋난 검산 항목 수")

stamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
stamp <- paste0(substr(stamp, 1, nchar(stamp) - 2), ":", substr(stamp, nchar(stamp) - 1, nchar(stamp)))
write_json(list(story = slug, generated_at = stamp, generator = "analysis/calc.R", values = V), out, auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat(sprintf("결과 %d개 · 검산 %d건 가운데 어긋남 %d건 → %s\n", length(V), length(checks), n_fail, out))
