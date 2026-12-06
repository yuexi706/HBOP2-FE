# 使用与审核

这是从论文公式重新实现的一套完整程序，只需R 4.4.1，无需下载旧仓库或安装额外R包。

1. 从本仓库点击Code > Download ZIP并解压，或clone本仓库。
2. 在根目录运行README列出的四条命令；不需要执行旧仓库任何步骤。
3. 打开results/report.html查看完整结果；图表与HTML需保持原有目录关系。
4. 更改科学设置时编辑config/study.R；场景根据规划零值、margin和gain生成，仍需审核临床假设和图形范围。
5. 全部重算后运行verify_release.R。不要手工编辑结果CSV或为通过测试而自动覆盖reference_values.csv。
6. 作者论文按manuscript/README.txt合并替换段落，并重新检查整篇编号、引用与声明。

本次改动通过Pull Request提供。你可以先看PR的Files changed与Checks；确认后点击Merge pull request。
本次不会自动合并、强制推送main或删除你的仓库。

独立实现保留相同的科学模型和已审核数值预期，算法、程序组织和报告生成重新编写。
完整输入、配置、实现和结果都在本仓库内；文献出处用于学术归属，不是运行依赖。

患者级PS、BOP2m/futility-only比较和更广主分析仍待研究。本次代码与复现准备完成不代表论文所有投稿工作已完成。
