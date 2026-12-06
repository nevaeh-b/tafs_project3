library(Matrix)

make_group4 <- function(meta) {
  mid <- meta[["산재업종(중분류)"]]
  sub <- meta[["산재업종(소분류)"]]
  g <- c(식료품제조업 = "식료품", 선박건조및수리업 = "선박",
         화학및고무제품제조업 = "화학·고무")[mid]
  g[grepl("제련", sub)] <- "금속제련"
  unname(g)
}

load_accident_data <- function(dir = "data") {
  X <- as(Matrix::readMM(file.path(dir, "tfidf_final.mtx")), "CsparseMatrix")
  feat <- utils::read.csv(file.path(dir, "features_final.csv"),
                          fileEncoding = "UTF-8")$feature
  meta <- utils::read.csv(file.path(dir, "metadata_raw.csv"),
                          check.names = FALSE, fileEncoding = "UTF-8-BOM")
  stopifnot(nrow(X) == nrow(meta), ncol(X) == length(feat))
  colnames(X) <- feat

  meta[["대분류"]] <- gsub("\\s+", "", meta[["산재업종(대분류)"]])
  meta[["중분류"]] <- meta[["산재업종(중분류)"]]
  meta[["업종4"]]  <- make_group4(meta)

  B <- X; B@x[] <- 1
  list(X = X, B = B, meta = meta, feat = feat)
}

group_means <- function(M, group) {
  keep <- !is.na(group)
  g <- factor(group[keep])
  G <- Matrix::sparseMatrix(i = as.integer(g), j = which(keep),
                            x = 1 / as.numeric(table(g))[as.integer(g)],
                            dims = c(nlevels(g), nrow(M)))
  out <- as.matrix(G %*% M)
  rownames(out) <- levels(g)
  out
}

ACC_TYPES <- list(
  "끼임"      = list(tok = "끼이",   tok_fix = c("끼이", "끼", "말리", "협착"),
                     re = "끼[이어여였임]|말려|말리|협착"),
  "떨어짐"    = list(tok = "떨어지", tok_fix = c("떨어지", "추락"),
                     re = "떨어[지져졌짐]|추락"),
  "깔림"      = list(tok = "깔리",   tok_fix = c("깔리"),
                     re = "깔[려리림렸]"),
  "부딪힘"    = list(tok = "부딪히", tok_fix = c("부딪히", "부딪치", "충돌"),
                     re = "부딪[히혀쳐치힘]|충돌"),
  "넘어짐"    = list(tok = "넘어지", tok_fix = c("넘어지"),
                     re = "넘어[지져졌짐]"),
  "화상"      = list(tok = "화상",   tok_fix = c("화상"),       re = "화상"),
  "폭발"      = list(tok = "폭발",   tok_fix = c("폭발", "폭압"), re = "폭발"),
  "화재"      = list(tok = "화재",   tok_fix = c("화재"),       re = "화재"),
  "질식·중독" = list(tok = "질식",   tok_fix = c("질식", "중독"), re = "질식|중독"),
  "감전"      = list(tok = "감전",   tok_fix = c("감전"),       re = "감전")
)

type_scores <- function(d, method = c("tok", "tok_fix", "re")) {
  method <- match.arg(method)
  out <- sapply(names(ACC_TYPES), function(t) {
    a <- ACC_TYPES[[t]]
    if (method == "re") return(as.numeric(grepl(a$re, d$meta[["재해개요"]])))
    tk <- intersect(a[[method]], d$feat)
    if (!length(tk)) return(rep(0, nrow(d$X)))
    Matrix::rowSums(d$X[, tk, drop = FALSE])
  })
  colnames(out) <- names(ACC_TYPES)
  out
}

korean_family <- function() {
  os <- Sys.info()[["sysname"]]
  if (os == "Windows") {
    if (requireNamespace("ragg", quietly = TRUE)) return("Malgun Gothic")
    if (!"MalgunGothic" %in% names(grDevices::windowsFonts()))
      grDevices::windowsFonts(MalgunGothic = grDevices::windowsFont("Malgun Gothic"))
    return("MalgunGothic")
  }
  if (os == "Darwin") return("AppleGothic")
  "Noto Sans CJK KR"
}

EN_INDUSTRY <- c(식료품 = "Food", 선박 = "Shipbuilding",
                 `화학·고무` = "Chemical & rubber", 금속제련 = "Metal smelting")
EN_TYPE <- c(끼임 = "Caught-in", 떨어짐 = "Fall", 깔림 = "Crushed under",
             부딪힘 = "Struck against", 넘어짐 = "Slip/trip", 화상 = "Burn",
             폭발 = "Explosion", 화재 = "Fire")

chart_note <- function(...) tags$p(
  style = "color:#555;font-size:92%;margin:4px 0 10px;",
  tags$b("About this chart: "), ...)

DATA1_FIT <- c("식료품", "선박")

hypothesis_note <- function() tags$p(
  tags$b("Hypothesis (from Data 1): "),
  "Smaller workplaces have higher accident rates. ",
  tags$b("Fit:"), " Food, Shipbuilding. ",
  tags$b("No fit:"), " Chemical & rubber, Metal smelting (larger workplaces had higher rates). ",
  "Here we check how accidents differ between the two groups.")

report_dt <- function(d, idx, re, tok = NULL, page = 5) {
  txt <- htmltools::htmlEscape(d$meta[["재해개요"]][idx])
  txt <- gsub(sprintf("(%s)", re), "<mark>\\1</mark>", txt)
  df <- data.frame(Report = txt, check.names = FALSE)
  if (!is.null(tok)) {
    tk <- intersect(tok, d$feat)
    caught <- if (length(tk)) Matrix::rowSums(d$X[idx, tk, drop = FALSE]) > 0 else rep(FALSE, length(idx))
    df[["Keyword score"]] <- ifelse(caught, "Counted",
                                    "<b style='color:#c0392b'>Missed</b>")
  }
  DT::datatable(df, escape = FALSE, rownames = FALSE,
                options = list(pageLength = page, dom = "tp", ordering = FALSE,
                               autoWidth = TRUE))
}
