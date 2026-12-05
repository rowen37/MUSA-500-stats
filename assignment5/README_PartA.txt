HW5 Part A 已运行完成（2026-12-05）

最终按老师的最多票数规则选择 k = 2：24 张有效票中 8 票，无并列。
票数：k2=8，k3=3，k4=3，k7=2，k8=1，k9=1，k15=6。
Hubert、Dindex 是图形指标，不计入上述 24 票。

可以直接交给 C：
1. code/HW5_parameters.R 已填 HW5_K <- 2。
2. data/processed_prepare/ 有原始数据与标准化数据 RDS。
3. output/taskA_report_draft.md 已补齐 Results 1，文件名保留原名。
4. output/ 有碎石图、投票图、两张图形指标图、两张表、运行记录和交接记录。

运行环境：R 4.6.1，NbClust 3.0.1。本次完整运行无错误、无收敛警告。
NbClust 安装在本次工作目录独立库中；安装目录未打包，其他电脑只需安装一次 NbClust。

复算：先在 R 中 install.packages("NbClust", repos="https://cloud.r-project.org")。
然后进入 assignment5 文件夹运行：
Rscript code/HW5_prepare_data.R
Rscript code/HW5_nbclust_analysis.R > output/nbclust_execution_log.txt 2>&1

保留了原分析范围，只作必要修正：
- 完整字段名 Best.nc，明确数值投票与图形指标。
- 增高 Hubert/Dindex 图幅，修复原图纵轴标题截断。
- 澄清 NbClust 内部重设 seed=1，内部 kmeans 使用默认 nstart=1、iter.max=10。
  seed=671、nstart=25、iter.max=100 适用于自写碎石图和后续 C 的最终聚类。
- 均值明确为街区组未加权均值；报告已补实际结果，不把 8/24 写成过半共识。

文件使用：将 assignment5/ 中各子目录按同名路径合入你们仓库 assignment5/。
其他组员已有文件保留；此包只含 A 的内容和复算所需数据，没有上传到 GitHub。
报告截图和课程原文无需从此包寻找，ArcGIS 地图和最终聚类解释由 B/C 接续完成。
