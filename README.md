# Health App User Persona Explorer

健康管理 APP 用户画像匹配演示工具。

## 工具用途限制

本工具仅用于基于研究结果的画像匹配演示，不用于个体诊断、临床决策或正式预测。

页面中的匹配结果和相似度分数仅用于帮助理解潜在类别分析得到的用户画像特征，不代表真实个体归类结果。

## 如何打开

直接双击打开：

```text
index.html
```

也可以在浏览器中打开完整路径：

```text
/Users/starry/Desktop/用于网页制作/Health App User Persona Explorer/index.html
```

## 文件结构

```text
Health App User Persona Explorer/
  index.html
  style.css
  script.js
  README.md
  data/
    class_probabilities.csv
    class_profiles.csv
    service_recommendations.csv
```

## 数据来源

本项目只使用 LCA 汇总结果，不包含任何个体级原始数据。

数据来自当前项目中的以下结果文件：

- `LCA版_结果3_LCA类别条件概率_命名依据.xlsx`
- `论文版_表2_LCA四类潜在画像特征.xlsx`

类别名称已使用论文版命名：

- 主动健康管理型
- 预约服务主导型
- 医疗服务利用型
- 风险评估偏好型

`data/class_probabilities.csv` 中的五大核心功能条件概率为 0–1 小数，来自原 LCA 条件概率百分比转换。

`data/class_profiles.csv` 中的 `proportion` 为 0–1 小数，来自“占核心功能使用者比例”转换。

## 匹配算法说明

本工具使用简单展示性相似度匹配：

1. 将用户勾选结果转换为 0/1 向量。
2. 将每一类的五大核心功能条件概率作为类别向量。
3. 计算用户向量与每一类向量的欧氏距离。
4. 距离最小的类别作为最接近画像。
5. 使用 `similarity = max(0, 1 - distance / sqrt(5)) * 100` 转换为 0–100% 的展示性相似度分数。

该算法仅用于演示，不代表正式预测模型。

## 如何更新数据

如果后续 LCA 结果更新，请先更新 `data/` 中三张汇总 CSV：

- `class_probabilities.csv`
- `class_profiles.csv`
- `service_recommendations.csv`

由于直接读取 CSV 在双击本地 HTML 时可能受浏览器限制，网页实际运行使用 `script.js` 中的内嵌 JavaScript 对象。更新 CSV 后，还需要同步更新 `script.js` 顶部的：

- `CLASS_PROBABILITIES`
- `CLASS_PROFILES`
- `SERVICE_RECOMMENDATIONS`

请不要把个体级数据写入本项目。
