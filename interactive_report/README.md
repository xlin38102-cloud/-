# 健康管理 APP 用户画像交互式展示网页

本文件夹为基于当前项目 R 分析结果生成的静态交互式网页。

## 如何打开

直接双击打开 `index.html` 即可在本地浏览器查看。

也可以在浏览器中打开：

```text
/Users/starry/Desktop/用于网页制作/interactive_report/index.html
```

## 文件结构

```text
interactive_report/
  index.html          网页主体
  style.css           页面样式
  script.js           图表与交互逻辑
  README.md           使用说明
  data/
    report-data.js    网页直接读取的汇总数据
    *.json            从现有结果文件提取的结构化数据
    figures/          页面展示用图表副本
    downloads/        下载区提供的主要表格、图表和脚本副本
```

## 数据来源

网页数据来自当前项目文件夹中的结果文件，包括：

- `论文版_表1_LCA模型拟合指标.xlsx`
- `论文版_表2_LCA四类潜在画像特征.xlsx`
- `论文版_表3_最终人群画像概览.xlsx`
- `论文版_表4_LCA四类潜在类别行为特征比较.docx`
- `LCA版_结果3_LCA类别条件概率_命名依据.xlsx`
- `LCA版_全部人口学完整用户数据.csv`
- `论文版_核心功能使用者LCA分类数据_改名后.csv`
- `论文版_图1_LCA四类画像功能板块使用热力图.png`
- `LCA版_图2_LCA类别功能板块使用概率热力图.png`

当前项目结果文件中的 LCA 模型选择表仅包含 3 类和 4 类模型，因此网页按现有结果展示 3、4 类指标，没有补造 1、2、5、6 类数据。

## 如何更新

如果重新运行 R 分析并更新了上述结果文件，需要重新生成 `data/*.json` 和 `data/report-data.js`，同时替换 `data/figures/` 与 `data/downloads/` 中的结果副本。

原始数据文件不在本网页目录中，网页不会读取身份证号等个体级明细，只使用汇总后的统计结果。
