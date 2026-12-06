作者LaTeX替换段落
================

replacements.tex不是完整论文。按每个BEGIN/END前的LOCATION，在作者原始LaTeX工程替换相应位置：
Abstract、Key Points、Section 1末段、Section 2.4、3.1末段、3.2、4.1--4.5、5、6和Data Availability。
本仓库没有作者的完整.tex工程，也不替换原始PDF。

references.bib合并到作者BibTeX数据库。片段需amsmath、amssymb、booktabs、natbib和hyperref。
results/tables中的生成表格另需graphicx。

Section 5的VALIDATION_COUNTS区块由本仓库完整运行同步；其余固定论文数值由tests/reference_values.csv核对。
论文中的临床假设、作者信息、利益冲突、基金声明和最终交叉引用仍由作者确认。

extended_study_plan.tex是未完成的扩展方案，不得作为已完成结果。
完整算法、实现与结果均位于本仓库，无需运行旧仓库。
