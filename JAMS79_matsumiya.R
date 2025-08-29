# ------------------------------------------------------------
# スクリプトにおける変数の名づけは以下のとおり，
# ------------------------------------------------------------
# ◆結果変数
# outcome: 事業活動収支差額
# ◆処置変数
# enrolment: 入学者総数
# capa: 入学定員数
# exposure: 定員割れ［enrolmentとcapaから計算］
# ◆交絡変数
# students: 規模（学生数）
# status: 選抜度（偏差値）
# hospitald: 附属病院の有無ダミー
# cityd: 立地（3大都市圏）ダミー
# scienced: 専門分野（理工農学系）ダミー
# womend: 女子大ダミー
# ◆交互作用
# change: 前年度からの入学定員数の増減［capaから計算］
# asset: 資金力（運用可能資産）
# ◆効果修飾
# foundation: 歴史（設置年）
# ◆大学名
# name

# ------------------------------------------------------------
# 準備
# ------------------------------------------------------------
# Rのバージョン確認
R.version

# ワークスペースのクリア: オブジェクト一括削除
rm(list = ls())

# データの取り込み
df <- read.csv(file.choose(), stringsAsFactors = FALSE, fileEncoding = "Shift-JIS")
head(df, 5)

# ------------------------------------------------------------
# パッケージの読み込み
# ------------------------------------------------------------
if (!require("psych")) install.packages("psych")
library(psych) # 基礎統計量の計算用
if (!require("ggplot2")) install.packages("ggplot2")
library(ggplot2) # 可視化用
if (!require("dplyr")) install.packages("dplyr")
library(dplyr) # データ操作用
if (!require("tidyr")) install.packages("tidyr")
library(tidyr) # データ整形用
if (!require("corrplot")) install.packages("corrplot")
library(corrplot) # 欠測値分析用
if (!require("mice")) install.packages("mice")
library(mice) # 欠測値補完用
if (!require("nnet")) install.packages("nnet")
library(nnet)  # 多項ロジスティック回帰用
if (!require("geepack")) install.packages("geepack")
library(geepack)  # GEE分析用
if (!require("mitools")) install.packages("mitools")
library(mitools)  # 多重代入データの処理用

# ------------------------------------------------------------
# データの生成
# ------------------------------------------------------------
# 以下の処理により，元のデータフレームに次の変数が追加される．
# exposure2012 ～ exposure2020
# change2012 ～ change2020
# enrollment_rate2012 ～ enrollment_rate2020

# exposure（定員割れダミー）と入学定員充足率の生成
for(year in 2012:2020) {
  # 動的に変数名を生成
  enrol_col <- paste0("enrolment", year)
  capa_col <- paste0("capa", year)
  exposure_col <- paste0("exposure", year)
  rate_col <- paste0("enrollment_rate", year)
  
  # 入学定員充足率を計算
  df[[rate_col]] <- df[[enrol_col]] / df[[capa_col]]
  
  # 充足率が1未満なら1（定員割れ），それ以外は0を設定
  df[[exposure_col]] <- ifelse(df[[rate_col]] < 1, 1, 0)
}

# change（前年度からの入学定員数増減）の生成
for(year in 2012:2020) {
  # 動的に変数名を生成
  current_capa <- paste0("capa", year)
  prev_capa <- paste0("capa", year-1)
  interact_col <- paste0("change", year)
  
  # 前年度との差分を計算
  df[[interact_col]] <- df[[current_capa]] - df[[prev_capa]]
}

# 結果の確認
head(df[, c("exposure2012", "exposure2013", "exposure2014", "exposure2015", "exposure2016",
            "exposure2017", "exposure2018", "exposure2019", "exposure2020")], 5) 
head(df[, c("change2012", "change2013", "change2014", "change2015", "change2016",
            "change2017", "change2018", "change2019", "change2020")], 5)
head(df[, c("enrollment_rate2012", "enrollment_rate2013", "enrollment_rate2014", 
            "enrollment_rate2015", "enrollment_rate2016", "enrollment_rate2017", 
            "enrollment_rate2018", "enrollment_rate2019", "enrollment_rate2020")], 5) 

# ------------------------------------------------------------
# 基礎統計量
# ------------------------------------------------------------
# 結果を格納するリストを作成
results_list <- list()

# 年度ごとに基礎統計量を計算
for(year in 2012:2020) {
  # その年の変数を選択
  vars <- c(
    paste0("exposure", year),
    paste0("enrollment_rate", year),
    paste0("outcome", year),
    paste0("students", year),
    paste0("status", year),
    paste0("scienced", year),
    paste0("hospitald", year),
    paste0("womend", year),
    paste0("cityd", year),
    paste0("change", year),
    paste0("asset", year)
  )
  
  # 基礎統計量を計算
  stats <- describe(df[, vars])
  
  # データフレームに変換して年度情報を追加
  stats_df <- as.data.frame(stats)
  stats_df$variable <- rownames(stats_df)
  stats_df$year <- year
  
  # リストに追加
  results_list[[as.character(year)]] <- stats_df
}

# foundationの統計量を計算
foundation_stats <- describe(df$foundation)
foundation_stats_df <- as.data.frame(foundation_stats)
foundation_stats_df$variable <- "foundation"
foundation_stats_df$year <- "全期間"

# すべての結果を1つのデータフレームに結合
all_stats <- do.call(rbind, results_list)
all_stats <- rbind(all_stats, foundation_stats_df)

# 結果をCSVファイルとして保存
write.csv(all_stats, "descriptive_statistics.csv", row.names = FALSE)

# コンソールにも表示
print(all_stats)

# ------------------------------------------------------------
# ワイドからロングへの変換
# ------------------------------------------------------------
# ロング形式への変換（指定変数以外は自動的に時不変となる（ID，foundation））
df_long <- df %>%
  # 2011年の変数を除外 
  # change（前年度からの入学定員数増減）の計算にのみ使用したため
  select(-enrolment2011, -capa2011) %>%
  pivot_longer(
    cols = c(
      starts_with("outcome"),
      starts_with("exposure"),
      starts_with("enrollment_rate"),
      starts_with("students"),
      starts_with("status"),
      starts_with("scienced"),
      starts_with("hospitald"),
      starts_with("womend"),
      starts_with("cityd"),
      starts_with("change"),
      starts_with("asset"),
      starts_with("name"),
      starts_with("enrolment"),
      starts_with("capa")
    ),
    names_to = c(".value", "year"),
    names_pattern = "(.+)(\\d{4})"
  ) %>%
  mutate(year = as.numeric(year))

# 変換後のデータ構造を確認
str(df_long)

# 最初の数行を確認
head(df_long)

# ------------------------------------------------------------
# 記述的分析
# ------------------------------------------------------------
# 散布図 + LOESS曲線
ggplot(df_long, aes(x = enrollment_rate, y = outcome)) +
  geom_point(alpha = 0.2, color = "gray50") +  # グレーに
  geom_smooth(method = "loess", se = TRUE,
              color = "black",                  # 黒線に
              fill = "gray80") +                # 信頼区間を薄いグレーに
  facet_wrap(~year) +
  labs(
    x = "入学定員充足率",
    y = "事業活動収支差額",
    caption = "Note: Black lines represent LOESS curves\nGray bands represent 95% confidence intervals"
  ) +
  scale_x_continuous(limits = c(0, quantile(df_long$enrollment_rate, 0.99, na.rm = TRUE))) +
  scale_y_continuous(limits = c(quantile(df_long$outcome, 0.01, na.rm = TRUE),
                                quantile(df_long$outcome, 0.99, na.rm = TRUE))) +
  theme_minimal() +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold"),
    strip.text = element_text(size = 12)
  )

# ------------------------------------------------------------
# 欠測値の補完
# ------------------------------------------------------------
# 欠測値の確認
missing_pattern <- df_long %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  t()

print("各変数の欠測値の数:")
print(missing_pattern)

# 欠測値のパターンを視覚化
md.pattern(df_long)

# 数値型変数の相関行列を計算
cor_matrix <- cor(df_long %>% 
                    select(where(is.numeric), -ID) %>%  # ID除外
                    select(-year),                      # year除外
                  use = "pairwise.complete.obs")

# 相関行列のプロット
corrplot(cor_matrix, 
         method = "color",
         type = "upper",
         tl.col = "black",
         tl.srt = 45,
         addCoef.col = "black",
         number.cex = 0.7)

# 各変数との相関係数を確認（欠測のある主要変数について）
print("outcomeとの相関:")
sort(abs(cor_matrix["outcome", ]), decreasing = TRUE)

print("\nexposureとの相関:")
sort(abs(cor_matrix["exposure", ]), decreasing = TRUE)

print("\nstudentsとの相関:")
sort(abs(cor_matrix["students", ]), decreasing = TRUE)

print("\nstatusとの相関:")
sort(abs(cor_matrix["status", ]), decreasing = TRUE)

# 補完の設定
imp <- mice(df_long, 
            m = 100,                 # 補完データセット数
            maxit = 100,             # 最大反復回数
            method = "pmm",          # 予測平均マッチング
            seed = 123,              # 再現性のため
            # 予測に使用する変数を指定
            predictorMatrix = quickpred(df_long, 
                                        mincor = 0.3,      # 相関係数の閾値
                                        exclude = c("ID",   # 識別子
                                                    "name",   # 大学名
                                                    "enrollment_rate", # 入学定員充足率
                                                    "year"))) # 年度

# 収束性の確認
plot(imp)

# 補完の診断
# 元のデータと補完データの分布を比較
densityplot(imp)

# 補完の要約
summary(imp)

# 多重代入データセットをmitoolsで使用できる形式に変換
imputed_datasets <- imputationList(lapply(1:imp$m, function(i) complete(imp, i)))

# ------------------------------------------------------------
# 仮説1a．定員割れは，私立大学経営にマイナスの影響を与える．
# ------------------------------------------------------------
# 1. ラグ変数の作成を含むデータ処理
imputed_datasets <- imputationList(lapply(1:imp$m, function(i) {
  current_data <- complete(imp, i) %>%
    group_by(ID) %>%
    arrange(year) %>%
    mutate(
      # 通常のラグ変数
      lag_students = lag(students),
      lag_status = lag(status),
      lag_scienced = lag(scienced),
      lag_hospitald = lag(hospitald),
      lag_womend = lag(womend),
      lag_cityd = lag(cityd),
      lag_change = lag(change),
      lag_asset = lag(asset),
      
      # 連続変数の2乗項
      lag_students_sq = lag(students)^2,
      lag_status_sq = lag(status)^2,
      lag_change_sq = lag(change)^2,
      lag_asset_sq = lag(asset)^2,
      foundation_sq = foundation^2
    ) %>%
    ungroup() %>%
    # 2012年を除外（ラグ変数の欠測に対処）
    filter(year > 2012)
}))

# 2. IPTWモデルの適用
results_1a <- with(imputed_datasets, {
  # 傾向スコアモデル
  ps_model <- glm(exposure ~ 
                    lag_students + lag_students_sq +
                    lag_status + lag_status_sq +
                    lag_hospitald +
                    lag_cityd +
                    lag_scienced + 
                    lag_womend + 
                    lag_change + lag_change_sq +
                    lag_asset + lag_asset_sq +
                    foundation + foundation_sq,
                  family = binomial())
  
  # 安定化重みの計算
  ps_denominator <- predict(ps_model, type = "response")
  ps_model_numerator <- glm(exposure ~ 1, family = binomial())
  ps_numerator <- predict(ps_model_numerator, type = "response")
  
  sw <- (exposure * ps_numerator / ps_denominator) + 
    ((1 - exposure) * (1 - ps_numerator) / (1 - ps_denominator))
  
  # 重みのトリミング
  quantiles <- quantile(sw, c(0.01, 0.99))
  sw_trimmed <- pmin(pmax(sw, quantiles[1]), quantiles[2])
  
  # GEEによる因果効果の推定
  geeglm(outcome ~ exposure,
         weights = sw_trimmed,
         id = ID,
         corstr = "exchangeable",
         family = gaussian(),
         std.err = "san.se") # サンドイッチ分散推定量を指定
})

# 3. 結果の統合と表示
pooled_results_1a <- MIcombine(results_1a)
summary(pooled_results_1a)

# ------------------------------------------------------------
# 仮説1b．定員割れが私立大学経営に与えるマイナスの影響は，定員割れの水準によって異なる．
# ------------------------------------------------------------
##分布の確認
# 1. 全期間での分布（ロング形式）
print("全期間の分布:")
summary(df_long$enrollment_rate)

# 2. 年度ごとの分布
for(year in 2012:2020) {
  cat("\n", year, "年の分布:\n")
  print(summary(df[[paste0("enrollment_rate", year)]]))
}

# 3. 年度ごとの区分分布
for(year in 2012:2020) {
  cat("\n", year, "年の区分別分布:\n")
  print(table(cut(df[[paste0("enrollment_rate", year)]],
                  breaks = c(-Inf, 0.5, 0.8, 1.0, Inf),
                  labels = c("<50%", "50-80%", "80-100%", "≥100%"))))
}

# 4. 箱ひげ図（年度別）
boxplot(enrollment_rate ~ year, 
        data = df_long,
        main = "Enrollment Rate by Year",
        xlab = "Year",
        ylab = "Enrollment Rate")

# 5. 密度プロット（年度別）
ggplot(df_long, aes(x = enrollment_rate, group = year, color = as.factor(year))) +
  geom_density() +
  labs(title = "Enrollment Rate Distribution by Year",
       x = "Enrollment Rate",
       y = "Density",
       color = "Year")

##MSMの実行
# 1. ラグ変数の作成を含むデータ処理
imputed_datasets <- imputationList(lapply(1:imp$m, function(i) {
  current_data <- complete(imp, i) %>%
    group_by(ID) %>%
    arrange(year) %>%
    mutate(
      # 通常のラグ変数
      lag_students = lag(students),
      lag_status = lag(status),
      lag_scienced = lag(scienced),
      lag_hospitald = lag(hospitald),
      lag_womend = lag(womend),
      lag_cityd = lag(cityd),
      lag_change = lag(change),
      lag_asset = lag(asset),
      
      # 連続変数の2乗項
      lag_students_sq = lag(students)^2,
      lag_status_sq = lag(status)^2,
      lag_change_sq = lag(change)^2,
      lag_asset_sq = lag(asset)^2,
      foundation_sq = foundation^2,
      
      # 新しい処置変数（4カテゴリー）
      exposure_cat = cut(enrollment_rate,
                         breaks = c(-Inf, 0.5, 0.8, 1.0, Inf),
                         labels = c("<50%", "50-80%", "80-100%", "≥100%"))
    ) %>%
    ungroup() %>%
    # 2012年を除外
    filter(year > 2012)
}))

# 2. IPTWモデルの適用
results_1b <- with(imputed_datasets, {
  # 多項ロジスティック回帰による傾向スコアモデル
  ps_model <- multinom(exposure_cat ~ 
                         lag_students + lag_students_sq +
                         lag_status + lag_status_sq +
                         lag_hospitald +
                         lag_cityd +
                         lag_scienced + 
                         lag_womend + 
                         lag_change + lag_change_sq +
                         lag_asset + lag_asset_sq +
                         foundation + foundation_sq)
  
  # 予測確率の計算
  ps_denominator <- predict(ps_model, type = "probs")
  
  # 処置の周辺確率の計算（分子用）
  ps_model_numerator <- multinom(exposure_cat ~ 1)
  ps_numerator <- predict(ps_model_numerator, type = "probs")
  
  # 安定化重みの計算
  sw <- rep(1, nrow(ps_denominator))  # 初期化
  for(j in 1:4) {  # 4カテゴリー
    category_indicator <- exposure_cat == levels(exposure_cat)[j]
    sw[category_indicator] <- ps_numerator[category_indicator, j] / 
      ps_denominator[category_indicator, j]
  }
  
  # 重みのトリミング
  quantiles <- quantile(sw, c(0.01, 0.99))
  sw_trimmed <- pmin(pmax(sw, quantiles[1]), quantiles[2])
  
  # GEEによる因果効果の推定
  geeglm(outcome ~ relevel(exposure_cat, ref = "≥100%"),
         weights = sw_trimmed,
         id = ID,
         corstr = "exchangeable",
         family = gaussian(),
         std.err = "san.se") # サンドイッチ分散推定量を指定
})

# 3. 結果の統合と表示
pooled_results_1b <- MIcombine(results_1b)
summary(pooled_results_1b)

# ------------------------------------------------------------
# 仮説2a．入学定員数の変更は，定員割れが私立大学経営に与えるマイナスの影響を弱める．
# ------------------------------------------------------------
# 1. データ処理（仮説1bのimputed_datasetsを使用）

# 2. IPTWモデルの適用
results_2a <- with(imputed_datasets, {
  # カテゴリカル処置の確率（入学定員充足率カテゴリー）
  ps_model_cat <- multinom(exposure_cat ~ 
                             lag_students + lag_students_sq +
                             lag_status + lag_status_sq +
                             lag_hospitald +
                             lag_cityd +
                             lag_scienced + 
                             lag_womend + 
                             lag_change + lag_change_sq +
                             lag_asset + lag_asset_sq +
                             foundation + foundation_sq)
  
  # 連続的処置の条件付き密度（change）
  ps_model_cont <- lm(change ~ 
                        lag_students + lag_students_sq +
                        lag_status + lag_status_sq +
                        lag_hospitald +
                        lag_cityd +
                        lag_scienced + 
                        lag_womend + 
                        lag_change + lag_change_sq +
                        lag_asset + lag_asset_sq +
                        foundation + foundation_sq)
  
  # 同時確率の計算（分母用）
  ps_cat <- predict(ps_model_cat, type = "probs")
  ps_cont <- dnorm(change, 
                   mean = predict(ps_model_cont),
                   sd = sigma(ps_model_cont))
  ps_denominator <- ps_cat * ps_cont
  
  # 周辺確率の計算（分子用）
  ps_model_cat_num <- multinom(exposure_cat ~ 1)
  ps_model_cont_num <- lm(change ~ 1)
  ps_cat_num <- predict(ps_model_cat_num, type = "probs")
  ps_cont_num <- dnorm(change,
                       mean = predict(ps_model_cont_num),
                       sd = sigma(ps_model_cont_num))
  ps_numerator <- ps_cat_num * ps_cont_num
  
  # 安定化重みの計算
  sw <- rep(1, nrow(ps_denominator))  # 初期化
  for(j in 1:4) {  # 4カテゴリー
    category_indicator <- exposure_cat == levels(exposure_cat)[j]
    sw[category_indicator] <- ps_numerator[category_indicator, j] / 
      ps_denominator[category_indicator, j]
  }
  
  # 重みのトリミング
  quantiles <- quantile(sw, c(0.01, 0.99))
  sw_trimmed <- pmin(pmax(sw, quantiles[1]), quantiles[2])
  
  # GEEによる因果効果の推定（交互作用項）
  geeglm(outcome ~ relevel(exposure_cat, ref = "≥100%") * change,
         weights = sw_trimmed,
         id = ID,
         corstr = "exchangeable",
         family = gaussian(),
         std.err = "san.se") # サンドイッチ分散推定量を指定
})

# 3. 結果の統合と表示
pooled_results_2a <- MIcombine(results_2a)
summary(pooled_results_2a)

# ------------------------------------------------------------
# 仮説2b．学校法人の資金力は，定員割れが私立大学経営に与えるマイナスの影響を弱める．
# ------------------------------------------------------------
# 1. データ処理（仮説1bのimputed_datasetsを使用）

# 2. IPTWモデルの適用
results_2b <- with(imputed_datasets, {
  # 資金力の対称的対数変換を各補完データセットに適用
  asset_transformed <- sign(asset) * log(abs(asset) + 1)
  
  # カテゴリカル処置の確率
  ps_model_cat <- multinom(exposure_cat ~ 
                             lag_students + lag_students_sq +
                             lag_status + lag_status_sq +
                             lag_hospitald +
                             lag_cityd +
                             lag_scienced + 
                             lag_womend + 
                             lag_change + lag_change_sq +
                             lag_asset + lag_asset_sq +
                             foundation + foundation_sq)
  
  # 変換後の資金力の条件付き密度
  ps_model_cont <- lm(asset_transformed ~ 
                        lag_students + lag_students_sq +
                        lag_status + lag_status_sq +
                        lag_hospitald +
                        lag_cityd +
                        lag_scienced + 
                        lag_womend + 
                        lag_change + lag_change_sq +
                        lag_asset + lag_asset_sq +
                        foundation + foundation_sq)
  
  # 以下，同様の処理で asset を asset_transformed に置き換え
  ps_cat <- predict(ps_model_cat, type = "probs")
  ps_cont <- dnorm(asset_transformed, 
                   mean = predict(ps_model_cont),
                   sd = sigma(ps_model_cont))
  ps_denominator <- ps_cat * ps_cont
  
  ps_model_cat_num <- multinom(exposure_cat ~ 1)
  ps_model_cont_num <- lm(asset_transformed ~ 1)
  ps_cat_num <- predict(ps_model_cat_num, type = "probs")
  ps_cont_num <- dnorm(asset_transformed,
                       mean = predict(ps_model_cont_num),
                       sd = sigma(ps_model_cont_num))
  ps_numerator <- ps_cat_num * ps_cont_num
  
  # 安定化重みの計算
  sw <- rep(1, nrow(ps_denominator))
  for(j in 1:4) {
    category_indicator <- exposure_cat == levels(exposure_cat)[j]
    sw[category_indicator] <- ps_numerator[category_indicator, j] / 
      ps_denominator[category_indicator, j]
  }
  
  quantiles <- quantile(sw, c(0.01, 0.99))
  sw_trimmed <- pmin(pmax(sw, quantiles[1]), quantiles[2])
  
  # GEEモデルで変換後の資金力を使用
  geeglm(outcome ~ relevel(exposure_cat, ref = "≥100%") * asset_transformed,
         weights = sw_trimmed,
         id = ID,
         corstr = "exchangeable",
         family = gaussian(),
         std.err = "san.se") # サンドイッチ分散推定量を指定
})

# 3. 結果の統合と表示
pooled_results_2b <- MIcombine(results_2b)
summary(pooled_results_2b)

# 変換前後の分布確認
check_transform <- function(data) {
  asset_orig <- data$asset
  asset_trans <- sign(asset_orig) * log(abs(asset_orig) + 1)
  
  par(mfrow=c(1,2))
  hist(asset_orig, main="Original Asset Distribution")
  hist(asset_trans, main="Transformed Asset Distribution")
}

check_transform(complete(imp, 1))

# ------------------------------------------------------------
# 仮説3．歴史（設置年）が古いほど，定員割れが私立大学経営に与えるマイナスの影響は小さい．
# ------------------------------------------------------------
# 1. データ処理（仮説1bのimputed_datasetsを使用）

# 2. IPTWモデルの適用
results_3 <- with(imputed_datasets, {
  # 設置年を1950年からの経過年数に変換
  foundation_centered <- foundation - 1950
  
  # 多項ロジスティック回帰による傾向スコアモデル
  ps_model <- multinom(exposure_cat ~ 
                         lag_students + lag_students_sq +
                         lag_status + lag_status_sq +
                         lag_hospitald +
                         lag_cityd +
                         lag_scienced + 
                         lag_womend + 
                         lag_change + lag_change_sq +
                         lag_asset + lag_asset_sq +
                         foundation_centered + I(foundation_centered^2))
  
  # 予測確率の計算
  ps_denominator <- predict(ps_model, type = "probs")
  
  # 周辺確率の計算（分子用）
  ps_model_numerator <- multinom(exposure_cat ~ 1)
  ps_numerator <- predict(ps_model_numerator, type = "probs")
  
  # 安定化重みの計算
  sw <- rep(1, nrow(ps_denominator))
  for(j in 1:4) {
    category_indicator <- exposure_cat == levels(exposure_cat)[j]
    sw[category_indicator] <- ps_numerator[category_indicator, j] / 
      ps_denominator[category_indicator, j]
  }
  
  # 重みのトリミング
  quantiles <- quantile(sw, c(0.01, 0.99))
  sw_trimmed <- pmin(pmax(sw, quantiles[1]), quantiles[2])
  
  # GEEによる因果効果の推定（効果修飾）
  geeglm(outcome ~ relevel(exposure_cat, ref = "≥100%") * foundation_centered,  # 変更
         weights = sw_trimmed,
         id = ID,
         corstr = "exchangeable",
         family = gaussian(),
         std.err = "san.se") # サンドイッチ分散推定量を指定
})

# 3. 結果の統合と表示
pooled_results_3 <- MIcombine(results_3)
summary(pooled_results_3)

# ------------------------------------------------------------
# 可視化:仮説1
# ------------------------------------------------------------
# 仮説1a．定員割れは，私立大学経営にマイナスの影響を与える．
# pooled_results_1aの結果からデータフレーム作成
results_h1a_df <- data.frame(
  term = c("(Intercept)", "定員割れ（1-0）"),
  estimate = coef(pooled_results_1a),
  std_error = sqrt(diag(vcov(pooled_results_1a))),
  ci_lower = confint(pooled_results_1a)[,1],
  ci_upper = confint(pooled_results_1a)[,2]
)

# termを因子型に変換し，順序を指定
results_h1a_df$term <- factor(results_h1a_df$term, 
                              levels = c("(Intercept)", "定員割れ（1-0）"))

# プロット作成
ggplot(results_h1a_df, aes(x = estimate, y = term)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = ci_lower, xmax = ci_upper), height = 0.2) +
  labs(
    x = "Estimated Effect",
    y = "",
    caption = "Note: Horizontal bars represent 95% confidence intervals"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold")
  )

# 仮説1b. 定員割れが私立大学経営に与えるマイナスの影響は，定員割れの水準によって異なる．
# pooled_results_1bの結果からデータフレーム作成
results_h1b_df <- data.frame(
  term = c("(Intercept)", 
           "[ER < 50%]",
           "[50% ≤ ER < 80%]",
           "[80% ≤ ER < 100%]"),
  estimate = coef(pooled_results_1b),
  std_error = sqrt(diag(vcov(pooled_results_1b))),
  ci_lower = confint(pooled_results_1b)[,1],
  ci_upper = confint(pooled_results_1b)[,2]
)

# 順序を指定
results_h1b_df$term <- factor(results_h1b_df$term, 
                              levels = rev(c("[80% ≤ ER < 100%]",
                                             "[50% ≤ ER < 80%]",
                                             "[ER < 50%]",
                                             "(Intercept)")))

# プロット作成
ggplot(results_h1b_df, aes(x = estimate, y = term)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = ci_lower, xmax = ci_upper), height = 0.2) +
  labs(
    x = "Estimated Effect",
    y = "",
    caption = "Note: Horizontal bars represent 95% confidence intervals\nReference category: [100%, ∞]\nER: 入学定員充足率"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold")
  )

# ------------------------------------------------------------
# 可視化:仮説2
# ------------------------------------------------------------
# 仮説2a．入学定員数の変更は，定員割れが私立大学経営に与えるマイナスの影響を弱める．
# pooled_results_2aの結果からデータフレーム作成
results_h2a_df <- data.frame(
  term = c("(Intercept)",
           "B",
           "[ER < 50%]",
           "[50% ≤ ER < 80%]",
           "[80% ≤ ER < 100%]",
           "[ER < 50%] × B",
           "[50% ≤ ER < 80%] × B",
           "[80% ≤ ER < 100%] × B"),
  estimate = coef(pooled_results_2a),
  std_error = sqrt(diag(vcov(pooled_results_2a))),
  ci_lower = confint(pooled_results_2a)[,1],
  ci_upper = confint(pooled_results_2a)[,2]
)

# 順序を指定
results_h2a_df$term <- factor(results_h2a_df$term, 
                              levels = rev(c("[80% ≤ ER < 100%] × B",
                                             "[50% ≤ ER < 80%] × B",
                                             "[ER < 50%] × B",
                                             "[80% ≤ ER < 100%]",
                                             "[50% ≤ ER < 80%]",
                                             "[ER < 50%]",
                                             "B",
                                             "(Intercept)")))

# プロット作成
ggplot(results_h2a_df, aes(x = estimate, y = term)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = ci_lower, xmax = ci_upper), height = 0.2) +
  labs(
    x = "Estimated Effect",
    y = "",
    caption = "Note: Horizontal bars represent 95% confidence intervals\nReference category: [100%, ∞]\nER: 入学定員充足率, B: 入学定員数の前年度からの増減"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold")
  )

# 仮説2b．学校法人の資金力の大きさは，定員割れが私立大学経営に与えるマイナスの影響を弱める．
# pooled_results_2bの結果からデータフレーム作成
results_h2b_df <- data.frame(
  term = c("(Intercept)",
           "C",
           "[ER < 50%]",
           "[50% ≤ ER < 80%]",
           "[80% ≤ ER < 100%]",
           "[ER < 50%] × C",
           "[50% ≤ ER < 80%] × C",
           "[80% ≤ ER < 100%] × C"),
  estimate = coef(pooled_results_2b),
  std_error = sqrt(diag(vcov(pooled_results_2b))),
  ci_lower = confint(pooled_results_2b)[,1],
  ci_upper = confint(pooled_results_2b)[,2]
)

# 順序を指定
results_h2b_df$term <- factor(results_h2b_df$term, 
                              levels = rev(c("[80% ≤ ER < 100%] × C",
                                             "[50% ≤ ER < 80%] × C",
                                             "[ER < 50%] × C",
                                             "[80% ≤ ER < 100%]",
                                             "[50% ≤ ER < 80%]",
                                             "[ER < 50%]",
                                             "C",
                                             "(Intercept)")))

# プロット作成
ggplot(results_h2b_df, aes(x = estimate, y = term)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = ci_lower, xmax = ci_upper), height = 0.2) +
  labs(
    x = "Estimated Effect",
    y = "",
    caption = "Note: Horizontal bars represent 95% confidence intervals\nReference category: [100%, ∞]\nER: 入学定員充足率, C: 運用可能資産"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold")
  )

# ------------------------------------------------------------
# 可視化:仮説3
# ------------------------------------------------------------
# 仮説3．歴史（設置年）が古いほど，定員割れが私立大学経営に与えるマイナスの影響は小さい．
# pooled_results_3の結果からデータフレーム作成
results_h3_df <- data.frame(
  term = c("(Intercept)",
           "V",
           "[ER < 50%]",
           "[50% ≤ ER < 80%]",
           "[80% ≤ ER < 100%]",
           "[ER < 50%] × V",
           "[50% ≤ ER < 80%] × V",
           "[80% ≤ ER < 100%] × V"),
  estimate = coef(pooled_results_3),
  std_error = sqrt(diag(vcov(pooled_results_3))),
  ci_lower = confint(pooled_results_3)[,1],
  ci_upper = confint(pooled_results_3)[,2]
)

# 順序を指定
results_h3_df$term <- factor(results_h3_df$term, 
                             levels = rev(c("[80% ≤ ER < 100%] × V",
                                            "[50% ≤ ER < 80%] × V",
                                            "[ER < 50%] × V",
                                            "[80% ≤ ER < 100%]",
                                            "[50% ≤ ER < 80%]",
                                            "[ER < 50%]",
                                            "V",
                                            "(Intercept)")))

# プロット作成
ggplot(results_h3_df, aes(x = estimate, y = term)) +  
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = ci_lower, xmax = ci_upper), height = 0.2) + 
  labs(
    x = "Estimated Effect",
    y = "",
    caption = "Note: Horizontal bars represent 95% confidence intervals\nReference category: [100%, ∞]\nER: 入学定員充足率, V: 設置年（基準: 1950年）"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 12, face = "bold")
  ) +
  scale_x_continuous(labels = scales::comma)