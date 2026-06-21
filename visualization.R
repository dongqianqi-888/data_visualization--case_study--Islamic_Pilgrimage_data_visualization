# ==============================================================================
# 全局准备工作：加载数据与核心工具包
# Global Preparation: Load Data and Core Packages
# ==============================================================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(maps)

# Read the pilgrimage dataset
pilgrim_data <- read.csv("Islamic_Pilgrimage_2000_2026_Dataset.csv")

# ==============================================================================
# Frame 1: 序幕——神圣的召唤 (Introduction)
# 核心任务：计算26年来的累计朝圣总人数，用于视频开头的总计数器素材
# Core Task: Calculate the cumulative total pilgrims over 26 years for the video counter
# ==============================================================================

# 统计 2000-2026 年间全人类累计朝圣总人次（包含 Hajj 和 Umrah）
# Calculate the grand total of pilgrims (including Hajj and Umrah) from 2000 to 2026
total_stats <- pilgrim_data %>% 
  filter(Pilgrimage_Type %in% c("Hajj", "Umrah")) %>% 
  summarise(Grand_Total = sum(Total_Pilgrims, na.rm = TRUE))

# 在控制台输出该数值，方便视频制作时填入计数器
# Output the value to the console for the video production counter
print(paste("Cumulative Total Pilgrims 2000-2026:", comma(total_stats$Grand_Total)))


# ==============================================================================
# Frame 2: 跨越四分之一世纪的足迹 (Global Scale over Time)
# 图表类型：渐变面积图结合转折点 / Chart Type: Gradient Area Chart with Data Points
# ==============================================================================

# 按年份和朝圣类型（Hajj / Umrah）聚合全球人数
# Aggregate global pilgrim volume by Year and Pilgrimage Type
frame2_new_data <- pilgrim_data %>%
  filter(Pilgrimage_Type %in% c("Hajj", "Umrah")) %>%
  group_by(Year, Pilgrimage_Type) %>%
  summarise(Total = sum(Total_Pilgrims, na.rm = TRUE), .groups = "drop")

# 绘制上下分层子图
# Plot vertically faceted area trends
ggplot(frame2_new_data, aes(x = Year, y = Total, fill = Pilgrimage_Type, colour = Pilgrimage_Type)) +
  geom_area(alpha = 0.25, size = 1) +
  geom_point(size = 1.5) +
  
  # 核心升级组件：ncol = 1 强制上下垂直排列子图；scales = "free_y" 允许子图独立拥有最适 Y 轴刻度
  # Core Facet Component: ncol = 1 forces vertical stacking; scales = "free_y" dynamically optimizes individual Y-axes
  facet_wrap(~ Pilgrimage_Type, ncol = 1, scales = "free_y") +
  
  # 选用学术级双色搭配
  # Apply professional palette (Terracotta for Hajj, Deep Indigo for Umrah)
  scale_fill_manual(values = c("Hajj" = "darkred", "Umrah" = "steelblue")) +
  scale_colour_manual(values = c("Hajj" = "darkred", "Umrah" = "steelblue")) +
  
  # Y轴千分位格式化
  scale_y_continuous(labels = label_comma()) +
  
  # 格式化图表标签（全英文、标题左对齐）
  labs(
    title = "Dual-Stream Dynamics: Historical Evolution of Hajj & Umrah",
    x = "Year", 
    y = "Pilgrim Volume per Stream"
  ) +
  theme_bw() +
  theme(
    # --------------------------------------------------------------------------
    # 标题与副标题左对齐 / Title & Subtitle Left-Alignment
    # --------------------------------------------------------------------------
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle = element_text(size = 10, colour = "gray30", hjust = 0),
    # --------------------------------------------------------------------------
    legend.position = "none",            # 子图上方自带灰色标签（Strip），故在此隐藏多余图例
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = "gray95"), # 美化子图标签背景
    strip.text = element_text(face = "bold", size = 10) # 刻画子图标签字体
  )

# ==============================================================================
# Frame 3: 境内与海外的交响 (Local vs. Foreign Pilgrims)
# 图表类型：双色堆叠柱状图 / Chart Type: Stacked Bar Chart
# ==============================================================================

# 计算各个国家的历年总朝圣人数
# Calculate total pilgrims for each country across all years
world_map_data <- pilgrim_data %>%
  filter(Pilgrimage_Type %in% c("Hajj", "Umrah")) %>%
  group_by(Country) %>%
  summarise(Total_Volume = sum(Total_Pilgrims, na.rm = TRUE))

# 载入世界地图几何边界数据并将国家名称对齐映射
# Load world map coordinates and sync naming conventions for merging
world_base <- map_data("world")
map_joined <- left_join(world_base, world_map_data, by = c("region" = "Country"))

ggplot(map_joined, aes(x = long, y = lat, group = group)) +
  # 填充各个国家的人数密度，用深蓝色到浅蓝色代表数值大小
  geom_polygon(aes(fill = Total_Volume), colour = "white", size = 0.1) +
  scale_fill_gradient(low = "lightblue", high = "darkblue", labels = label_comma(), na.value = "gray90") +
  labs(title = "Geospatial Footprint: Global Pilgrimage Density Mapping",
       fill = "Total Pilgrim Volume") +
  theme_minimal() +
  theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid = element_blank())


# ==============================================================================
# Frame 4: 信仰的源泉——他们来自哪里？ (Top Countries of Origin)
# 图表类型：翻转色彩渐变条形图 / Chart Type: Horizontal Bar Chart with Gradient Fill
# ==============================================================================

# 统计累计朝圣人数前10的海外国家
# Identify the Top 10 international countries of origin
frame4_data <- pilgrim_data %>%
  group_by(Country) %>%
  summarise(Cumulative_Pilgrims = sum(Total_Pilgrims, na.rm = TRUE)) %>%
  slice_max(Cumulative_Pilgrims, n = 15)

# 绘制横向条形图，按人数降序排列
# Plot a horizontal bar chart sorted in descending order
ggplot(frame4_data, aes(x = reorder(Country, Cumulative_Pilgrims), y = Cumulative_Pilgrims, fill = Cumulative_Pilgrims)) +
  geom_bar(stat = "identity", width = 0.6) +
  coord_flip() + # 轴翻转，便于阅读国家名称 / Flip coordinates for better readability of country names
  scale_fill_gradient(low = "plum", high = "purple") + # 运用紫色渐变色调 / Apply a purple gradient fill
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Top 15 Countries of Origin by Cumulative Pilgrims",
       x = "Country", y = "Cumulative Pilgrims") +
  theme_minimal() +
  theme(legend.position = "none") # 移除不必要的图例 / Remove unnecessary legend


# ==============================================================================
# Frame 5: 朝圣者的画像——年龄与性别 (Demographic Breakdown)
# 图表类型：并列分组柱状图 / Chart Type: Grouped Bar Chart (Dodge)
# ==============================================================================

# 提取历年大/小朝圣的平均性别比例
# Extract and summarize average gender percentages by Year
frame5_stacked_data <- pilgrim_data %>%
  filter(Pilgrimage_Type %in% c("Hajj", "Umrah")) %>%
  group_by(Year) %>%
  summarise(
    `Male Share` = mean(Male_Percentage, na.rm = TRUE),
    `Female Share` = mean(Female_Percentage, na.rm = TRUE)
  ) %>%
  # 转化为长格式以便 ggplot 堆叠填充
  # Pivot to long format for ggplot stacked fill mapping
  pivot_longer(cols = c(`Male Share`, `Female Share`), names_to = "Gender", values_to = "Percentage")

# 绘制 100% 堆叠柱状图
# Render the 100% stacked bar chart
ggplot(frame5_stacked_data, aes(x = factor(Year), y = Percentage, fill = Gender)) +
  # position = "fill" 能够自动将每根柱子的数值等比缩放到 100%
  # position = "fill" automatically normalizes the bar height to 100%
  geom_bar(stat = "identity", position = "fill", width = 0.7, colour = "white") +
  
  # 选用经典且对比鲜明的性别色彩辨识
  # Classic gender color coding (Steelblue for Male, Hotpink for Female)
  scale_fill_manual(values = c("Male Share" = "steelblue", "Female Share" = "hotpink")) +
  
  # Y轴标签格式化为百分比格式 (0% - 100%)
  scale_y_continuous(labels = label_percent()) +
  
  # 格式化图表标签（全英文、标题与副标题左对齐）
  labs(
    title = "Demographic Proportions: Shifting Gender Shares (2000-2026)",
    x = "Year", 
    y = "Proportional Composition Share", 
    fill = "Gender Category"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    axis.text.x = element_text(angle = 45, hjust = 1), # 旋转45度防止年份文字重叠
    panel.grid.major.x = element_blank(),              # 移除纵向网格线，让柱体错落有致
    legend.position = "top"                            # 图例置顶，符合大厂图表排版排版
  )


# ==============================================================================
# Frame 6: 灰天鹅事件——世纪疫情的冲击与复苏 (The Great Disruption)
# 图表类型：带高亮文本标注的断崖折线图 / Chart Type: Annotated Line Chart
# ==============================================================================

# 提取历年全球朝圣总数
# Extract yearly global pilgrim totals
frame6_data <- pilgrim_data %>%
  filter(Pilgrimage_Type %in% c("Hajj", "Umrah")) %>%
  group_by(Year) %>%
  summarise(Total = sum(Total_Pilgrims, na.rm = TRUE))

# 绘制折线图，重点高亮标注2020年疫情断崖下跌与随后的V型复苏
# Plot line chart, highlighting the 2020 pandemic crash and the subsequent V-shaped recovery
ggplot(frame6_data, aes(x = Year, y = Total)) +
  geom_line(colour = "darkblue", size = 1.2) +
  geom_point(colour = "red", size = 2.5) +
geom_vline(xintercept = 2014, linetype = "dashed", colour = "chocolate", size = 0.8) +
  annotate("text", x = 2014.2, y = max(frame6_data$Total) * 0.98, 
           label = "MERS Outbreak", 
           colour = "chocolate", fontface = "bold", hjust = 0, size = 4) +
  
  geom_vline(xintercept = 2015.5, linetype = "dotdash", colour = "darkgreen", size = 0.8) +
  annotate("text", x = 2015.7, y = max(frame6_data$Total) * 0.96, 
           label = "Haram Expansion", 
           colour = "darkgreen", fontface = "bold", hjust = 0, size = 4) +
  
geom_vline(xintercept = 2022, linetype = "longdash", colour = "red", size = 0.8) + 
  annotate("text", x = 2022.2, y = max(frame6_data$Total) * 0.94, 
           label = "Covid-19", 
           colour = "red", fontface = "bold", hjust = 0) +
  # Scale and Labels formatting
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Pandemic Disruption and the 'V-Shaped' Miracle Recovery",
       x = "Year", y = "Global Total Pilgrims") +
  theme_bw()


# ==============================================================================
# Frame 7: 朝圣的经济账本 (Economic Dimensions & Cost)
# 图表类型：双 Y 轴复合图（柱状图表总收益，折线表人均花费）
# Chart Type: Dual Y-Axis Combo Chart (Bars for Revenue, Line for Avg Cost)
# ==============================================================================

# 计算历年平均花费与总经济影响（转换为十亿美元）
# Calculate yearly mean cost and total economic impact (converted to Billions USD)
frame7_data <- pilgrim_data %>%
  group_by(Year) %>%
  summarise(Avg_Cost = mean(Average_Travel_Cost_USD, na.rm = TRUE),
            Total_Econ_Billions = sum(Economic_Impact_USD, na.rm = TRUE) / 1e9)

# 计算两个不同量级坐标轴之间的缩放比例因子系数
# Calculate the scaling factor between the two axes with different magnitudes
sec_scale <- max(frame7_data$Avg_Cost) / max(frame7_data$Total_Econ_Billions)

# 绘制双轴图
# Plot the dual-axis chart
ggplot(frame7_data, aes(x = Year)) +
  # 柱状图：总体经济影响（映射到左轴尺度）
  # Bar Chart: Total Economic Impact (mapped to left axis scale)
  geom_bar(aes(y = Total_Econ_Billions * sec_scale), stat = "identity", fill = "seagreen", alpha = 0.4, width = 0.6) +
  # 折线图：人均花费（真实尺度）
  # Line Chart: Average Travel Cost (true scale)
  geom_line(aes(y = Avg_Cost), colour = "darkblue", size = 1.2) +
  geom_point(aes(y = Avg_Cost), colour = "darkblue", size = 2) +
  # 设置共享X轴并定义两个独立的Y轴刻度标签
  # Set shared X-axis and define two independent Y-axis scale labels
  scale_y_continuous(
    name = "Avg Travel Cost (USD)",
    labels = label_comma(),
    sec.axis = sec_axis(~ . / sec_scale, name = "Total Economic Impact (Billion USD)") # 右侧次级坐标轴 / Secondary axis on the right
  ) +
  labs(title = "The Economics of Pilgrimage",
       x = "Year") +
  theme_minimal()


# ==============================================================================
# Frame 8: 空间与物流的极限挑战 (Logistics & Capacity Expansion)
# 图表类型：动态多维气泡散点图 / Chart Type: Multi-Dimensional Bubble Scatter Plot
# ==============================================================================

# 汇总历年物流核心指标：航班、酒店、总人数
# Summarize logistics core indicators by year: Flights, Hotels, and Total Pilgrims
frame8_data <- pilgrim_data %>%
  group_by(Year) %>%
  summarise(Flights = sum(Flights_Arranged, na.rm = TRUE),
            Hotels = sum(Hotels_Booked, na.rm = TRUE),
            Pilgrims = sum(Total_Pilgrims, na.rm = TRUE))

# 用 X轴表航班，Y轴表酒店，气泡大小代表运载的总人数，颜色表示年份演进
# X-axis for Flights, Y-axis for Hotels, Bubble Size for Total Pilgrims, Color for Year progression
ggplot(frame8_data, aes(x = Flights, y = Hotels, size = Pilgrims, colour = Year)) +
  geom_point(alpha = 0.7) +
  scale_size_continuous(labels = label_comma(), range = c(3, 10)) + # 精准控制气泡视觉缩放区间 / Control bubble size range
  scale_colour_gradient(low = "skyblue", high = "darkblue") + # 颜色随年份变深 / Color darkens as years advance
  scale_x_continuous(labels = label_comma()) +
  scale_y_continuous(labels = label_comma()) +
  labs(title = "Logistical Boundaries: Flights, Hotels, and Capacity",
       x = "Total Flights Arranged", 
       y = "Total Hotels Booked", 
       size = "Total Pilgrims Scale", 
       colour = "Year Progress") +
  theme_bw()+
  theme(
    plot.title = element_text(face = "bold", size = 13, hjust = 0))


# ==============================================================================
# Frame 9: 马来西亚视角——朝圣基金局的奇迹 (The Malaysian Perspective)
# 图表类型：大马视角专属定制双轴图（柱状图表人数，折线表满意度）
# Chart Type: Malaysia Custom Dual-Axis Chart (Bars for Pilgrims, Line for Satisfaction)
# ==============================================================================

# 严格过滤出马来西亚的数据并进行指标统计
# Filter down specifically to Malaysian data and calculate core metrics
frame9_heatmap_data <- pilgrim_data %>%
  filter(Country == "Malaysia") %>%
  group_by(Year) %>%
  summarise(
    `Pilgrim Volume` = sum(Total_Pilgrims, na.rm = TRUE),
    `Satisfaction Score` = mean(Satisfaction_Rating, na.rm = TRUE),
    `Average Cost` = mean(Average_Travel_Cost_USD, na.rm = TRUE),
    `Hotels Booked` = sum(Hotels_Booked, na.rm = TRUE)
  ) %>%
  pivot_longer(cols = -Year, names_to = "Metric", values_to = "Value") %>%
  # 核心高级步骤：对各指标进行Z-score标准化，消除量级差异，使其具有可比性
  # Core Academic Step: Normalize metrics via Z-score to remove scale variations for cross-comparison
  group_by(Metric) %>%
  mutate(Normalized_Score = (Value - mean(Value, na.rm = TRUE)) / sd(Value, na.rm = TRUE)) %>%
  ungroup()

# 绘制高质感的热力图
# Render the high-end matrix heatmap
ggplot(frame9_heatmap_data, aes(x = Year, y = Metric, fill = Normalized_Score)) +
  # 使用白色极细线条分割色块，极具现代大厂排版质感
  geom_tile(color = "white", lwd = 0.3) +
  # 配色方案：低值呈现为冷色（深蓝），均值呈现为浅色（粉紫），高值呈现为暖色（深红）
  scale_fill_gradient2(
    low = "navy", 
    mid = "plum", 
    high = "darkred", 
    midpoint = 0,
    name = "Performance\nZ-Score"
  ) +
  # 格式化图表标签（全英文）
  labs(
    title = "Malaysia Profile: Multi-Dimensional Operational Heatmap",
    x = "Year", 
    y = "Operational Performance Tracks"
  ) +
  # 选用极简高雅的半透明网格主题
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle = element_text(size = 10, colour = "gray30"),
    axis.text.x = element_text(angle = 0, hjust = 0.5), # 横轴年份水平居中对齐
    panel.grid.major = element_blank(),                 # 移除背景冗余网格线
    panel.grid.minor = element_blank(),
    legend.position = "right"                           # 图例靠右侧摆放
  )

# ==============================================================================
# Frame 10: 尾声——永恒的凝聚力 (Conclusion & Future Outlook)
# 脚本设计为纯视觉视频拉幕，无具体静态图表需求.
# Script designed for cinematic sunset footage without chart requirements.
# ==============================================================================