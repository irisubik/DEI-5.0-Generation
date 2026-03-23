library(tidyverse)
library(stringr)
library(countrycode)
library(writexl)

# ===== 1️⃣ 把网页整段文本粘贴到这里 =====
raw_txt <- "
Apps Learn Data About 
Speedtest Global Index
Ranking mobile and fixed broadband speeds from around the world on a monthly basis.
 Search
Median City Speeds Updated December 2025
The Speedtest Global Index now includes internet speed rankings for some of the world’s largest cities. Use the toggle below to explore median download speeds. To learn about our methodology, visit our methodology guide.

 Mobile
Global Performance
 Download
105.70
Mbps
 Upload
14.78
Mbps
 Latency
24
ms
#	City	Mbps
1	-	Abu Dhabi, United Arab Emirates	835.57
2	-	Ar-Rayyan, Qatar	617.64
3	-	Dubai, United Arab Emirates	585.39
4	-	Doha, Qatar	572.53
5	-	Sofia, Bulgaria	417.76
6	+15	Zagreb, Croatia	400.15
7	-1	Rio de Janeiro, Brazil	379.52
8	-1	Kuwait City, Kuwait	374.16
9	-1	São Paulo, Brazil	352.77
10	+1	Seoul, South Korea	350.85
11	-2	Stockholm, Sweden	341.68
12	-2	Skopje, North Macedonia	328.76
13	-	Riyadh, Saudi Arabia	313.66
14	-2	Porto, Portugal	312.92
15	+3	Manama, Bahrain	292.78
16	-2	Shanghai, China	291.50
17	-2	Lisbon, Portugal	281.34
18	+73	Belgrade, Serbia	278.25
19	-2	Gothenburg, Sweden	272.67
20	-	Jeddah, Saudi Arabia	268.90
21	-5	Copenhagen, Denmark	262.63
22	-3	Oslo, Norway	257.81
23	+2	Muscat, Oman	234.90
24	-1	New York, United States	230.03
25	+1	Rotterdam, Netherlands	227.84
26	-2	Busan, South Korea	226.90
27	+2	Antwerp, Belgium	224.29
28	-6	Warsaw, Poland	221.61
29	-2	Los Angeles, United States	219.93
30	-2	Rabat, Morocco	219.19
31	-1	Helsinki, Finland	210.36
32	+1	Casablanca, Morocco	208.13
33	+1	Riga, Latvia	207.66
34	+3	Beijing, China	199.43
35	-4	Tbilisi, Georgia	198.07
36	-1	Paris, France	196.69
37	-1	Amsterdam, Netherlands	196.31
38	-6	Vilnius, Lithuania	195.39
39	-1	Bangkok, Thailand	184.71
40	-1	Hanoi, Vietnam	181.66
41	+2	Lyon, France	178.30
42	-2	Kraków, Poland	173.43
43	+2	Zürich, Switzerland	169.35
44	+3	Ho Chi Minh City, Vietnam	169.17
45	-1	Auckland, New Zealand	168.48
46	-5	Chon Buri, Thailand	166.18
47	-1	Barcelona, Spain	162.93
48	-6	Delhi, India	162.63
49	-1	Thessaloniki, Greece	156.79
50	-1	Buenos Aires, Argentina	152.38
51	+1	Prague, Czechia	151.24
52	-2	Madrid, Spain	150.29
53	-	Johor Bahru, Malaysia	149.65
54	+10	Colombo, Sri Lanka	148.24
55	+5	Toronto, Canada	148.18
56	+2	Milan, Italy	147.12
57	-1	Taipei, Taiwan	144.53
58	-3	Athens, Greece	144.11
59	-8	Sydney, Australia	144.10
60	-3	Vienna, Austria	143.41
61	-7	Melbourne, Australia	143.04
62	-3	Brussels, Belgium	141.93
63	-	Almaty, Kazakhstan	135.31
64	-2	Dublin, Ireland	135.00
65	+5	Montreal, Canada	134.87
66	+1	Astana, Kazakhstan	132.48
67	-6	Kuala Lumpur, Malaysia	132.03
68	-3	Hamburg, Germany	129.68
69	-3	Berlin, Germany	128.13
70	-1	New Taipei, Taiwan	126.10
71	-3	Rome, Italy	124.85
72	+4	Geneva, Switzerland	120.28
73	-1	Budapest, Hungary	117.36
74	-	Guatemala City, Guatemala	116.72
75	-2	Santiago, Chile	113.52
76	-1	Osaka, Japan	112.67
77	+2	Mumbai, India	109.97
78	-1	Manchester, United Kingdom	109.55
79	+3	Tel Aviv-Yafo, Israel	108.62
80	+1	Baku, Azerbaijan	106.70
81	-1	London, United Kingdom	105.03
82	-4	Córdoba, Argentina	104.88
83	+33	Algiers Province, Algeria	103.66
84	-	Valparaíso, Chile	97.27
85	-2	Bucharest, Romania	95.42
86	-15	San José, Costa Rica	94.35
87	+41	Guayaquil, Ecuador	88.50
88	+1	Haifa, Israel	86.72
89	-4	Samarkand, Uzbekistan	86.37
90	-2	Cape Town, South Africa	84.10
91	-1	Tokyo, Japan	83.23
92	+5	Yerevan, Armenia	79.26
93	+3	Mosul, Iraq	77.10
94	-1	Kharkiv, Ukraine	76.00
95	-	Manila, Philippines	75.51
96	-10	Sfax, Tunisia	75.48
97	+35	Quito, Ecuador	74.28
98	-6	Istanbul, Türkiye	73.83
99	-12	Tunis, Tunisia	73.26
100	-1	Baghdad, Iraq	73.04
101	+10	Phnom Penh, Cambodia	72.90
102	-4	Chișinău, Moldova	72.74
103	-9	Johannesburg, South Africa	70.68
104	-2	Medellín, Colombia	70.17
105	-	Lagos, Nigeria	68.52
106	+25	Oran, Algeria	68.27
107	-4	Nairobi, Kenya	68.16
108	+11	Saint Petersburg, Russia	67.67
109	-9	Ankara, Türkiye	66.94
110	-9	Tashkent, Uzbekistan	65.14
111	-7	Mashhad, Iran	64.72
112	-6	Bekasi, Indonesia	63.48
113	-4	Bogotá, Colombia	62.48
114	-7	Tehran, Iran	59.42
115	-3	Guadalajara, Mexico	58.68
116	-6	Davao City, Philippines	57.49
117	-2	South Jakarta, Indonesia	57.48
118	+3	Chattogram, Bangladesh	57.00
119	+6	Moscow, Russia	56.42
120	-12	Amman, Jordan	55.65
121	-3	San Pedro Sula, Honduras	55.40
122	-5	Beirut, Lebanon	54.93
123	-10	Dhaka, Bangladesh	53.40
124	-2	Bishkek, Kyrgyzstan	52.89
125	-2	Vientiane, Laos	51.91
126	-6	Zarqa, Jordan	51.67
127	-13	Mombasa, Kenya	49.95
128	-	Mwanza, Tanzania	48.90
129	-2	Alexandria, Egypt	46.40
130	-4	Cairo, Egypt	45.97
131	-1	San Salvador, El Salvador	44.23
132	-3	Mexico City, Mexico	43.61
133	-	Dar es Salaam, Tanzania	42.17
134	-	Kano, Nigeria	41.49
135	-11	Kyiv, Ukraine	41.49
136	-1	Caracas, Venezuela	40.07
137	-1	Maracaibo, Venezuela	39.67
138	-5	Lima, Peru	38.98
139	-2	Tegucigalpa, Honduras	36.25
140	-2	Damascus, Syria	36.13
141	+1	Arequipa, Peru	34.26
142	-3	Homieĺ, Belarus	32.36
143	-2	Panama City, Panama	31.64
144	-	Managua, Nicaragua	31.57
145	-2	Minsk, Belarus	30.97
146	-6	Tripoli, Libya	30.88
147	-3	Lahore, Pakistan	26.21
148	+1	Asunción, Paraguay	25.42
149	-3	Aleppo, Syria	24.87
150	-5	Karachi, Pakistan	24.04
151	-3	Santa Cruz de la Sierra, Bolivia	19.67
152	-5	Misrata, Libya	19.60
153	-	Kabul, Afghanistan	16.61
154	-	Herat, Afghanistan	13.83
155	-5	La Paz, Bolivia	12.25
 Fixed Broadband
Global Performance
 Download
118.59
Mbps
 Upload
59.45
Mbps
 Latency
9
ms
#	City	Mbps
1	+1	Abu Dhabi, United Arab Emirates	420.37
2	-1	Valparaíso, Chile	417.92
3	-	Lyon, France	384.29
4	-	Haifa, Israel	327.39
5	+1	Dubai, United Arab Emirates	323.88
6	+3	Geneva, Switzerland	318.42
7	+3	Shanghai, China	314.31
8	-3	Zürich, Switzerland	310.73
9	+5	Toronto, Canada	307.36
10	-3	Bangkok, Thailand	307.14
11	-3	Bucharest, Romania	302.72
12	-	New York, United States	299.36
13	-	New Taipei, Taiwan	296.00
14	-3	Los Angeles, United States	294.57
15	-	Ho Chi Minh City, Vietnam	292.70
16	+3	Arequipa, Peru	283.77
17	-1	Madrid, Spain	281.79
18	-	Barcelona, Spain	271.25
19	-2	Paris, France	270.55
20	-	Warsaw, Poland	266.56
21	+3	Tel Aviv-Yafo, Israel	264.89
22	+3	Copenhagen, Denmark	264.56
23	-2	Chon Buri, Thailand	260.40
24	-1	Ar-Rayyan, Qatar	256.60
25	+2	Kraków, Poland	255.79
26	-	Budapest, Hungary	254.00
27	-5	Taipei, Taiwan	249.89
28	+2	Santiago, Chile	247.52
29	-1	Rio de Janeiro, Brazil	242.57
30	+2	Bogotá, Colombia	234.62
31	-	Hanoi, Vietnam	233.41
32	+3	Porto, Portugal	232.67
33	-	São Paulo, Brazil	229.97
34	+4	Seoul, South Korea	224.61
35	+1	Tokyo, Japan	222.33
36	+3	Rotterdam, Netherlands	222.16
37	+4	Montreal, Canada	221.53
38	+2	Vilnius, Lithuania	220.92
39	-5	Auckland, New Zealand	220.88
40	-11	Beijing, China	219.95
41	-4	Medellín, Colombia	214.06
42	+1	Stockholm, Sweden	214.04
43	+6	Dublin, Ireland	205.96
44	+2	Gothenburg, Sweden	204.72
45	-1	Amman, Jordan	204.40
46	+1	Milan, Italy	203.10
47	-2	Montevideo, Uruguay	200.09
48	-	Amsterdam, Netherlands	199.80
49	-7	Kuwait City, Kuwait	198.03
50	+4	Lisbon, Portugal	197.66
51	-1	Zarqa, Jordan	197.52
52	-	Riga, Latvia	197.50
53	+9	Vienna, Austria	190.49
54	+1	Busan, South Korea	190.10
55	-4	Guayaquil, Ecuador	189.30
56	+2	Manchester, United Kingdom	187.80
57	-	Melbourne, Australia	184.36
58	-5	Doha, Qatar	183.77
59	-	Zagreb, Croatia	181.52
60	-4	Johor Bahru, Malaysia	180.48
61	-1	Rome, Italy	179.61
62	-1	Panama City, Panama	179.37
63	-	Riyadh, Saudi Arabia	175.38
64	+2	Lima, Peru	171.06
65	-	San José, Costa Rica	169.98
66	-2	Kuala Lumpur, Malaysia	164.54
67	+1	Osaka, Japan	160.58
68	-1	Sydney, Australia	158.64
69	+1	Oslo, Norway	157.57
70	+3	Quito, Ecuador	155.83
71	-2	London, United Kingdom	155.09
72	-	Maracaibo, Venezuela	152.51
73	-2	Belgrade, Serbia	151.32
74	-	Buenos Aires, Argentina	145.59
75	+1	Jeddah, Saudi Arabia	141.75
76	-1	Helsinki, Finland	139.40
77	-	Port of Spain, Trinidad and Tobago	133.59
78	-	Antwerp, Belgium	121.91
79	-	Córdoba, Argentina	112.11
80	+4	Brussels, Belgium	109.12
81	-	Berlin, Germany	107.76
82	-	Mexico City, Mexico	107.15
83	+4	Guadalajara, Mexico	105.12
84	-1	Thessaloniki, Greece	105.04
85	+6	San Salvador, El Salvador	104.76
86	+2	Asunción, Paraguay	103.56
87	+2	Hamburg, Germany	101.39
88	-2	Davao City, Philippines	100.26
89	-9	Chișinău, Moldova	99.73
90	-5	Manama, Bahrain	99.04
91	+4	Athens, Greece	97.69
92	-2	Muscat, Oman	96.35
93	-	Moscow, Russia	94.49
94	+6	Tegucigalpa, Honduras	94.39
95	+6	Guatemala City, Guatemala	94.30
96	+2	Delhi, India	94.04
97	-	Kyiv, Ukraine	93.82
98	-4	Kingston, Jamaica	93.76
99	-7	Manila, Philippines	93.62
100	-1	Saint Petersburg, Russia	93.54
101	+1	Prague, Czechia	93.11
102	+3	Caracas, Venezuela	93.06
103	+3	Managua, Nicaragua	92.98
104	-1	Minsk, Belarus	92.47
105	+2	Istanbul, Türkiye	92.40
106	-10	Homieĺ, Belarus	91.88
107	+7	Santo Domingo, Dominican Republic	90.85
108	+1	Samarkand, Uzbekistan	90.71
109	-1	Kharkiv, Ukraine	90.64
110	+1	Almaty, Kazakhstan	89.89
111	-7	Cairo, Egypt	89.56
112	-2	Tashkent, Uzbekistan	89.44
113	+3	Yerevan, Armenia	88.80
114	-1	Kathmandu, Nepal	88.71
115	+3	Sofia, Bulgaria	88.50
116	-1	Baku, Azerbaijan	88.14
117	+2	Astana, Kazakhstan	87.48
118	-1	San Pedro Sula, Honduras	85.79
119	-7	Alexandria, Egypt	84.36
120	-	Bishkek, Kyrgyzstan	82.10
121	-	Ulaanbaatar, Mongolia	79.71
122	+1	Ankara, Türkiye	75.65
123	-1	Algiers Province, Algeria	75.54
124	+1	Dhaka, Bangladesh	71.37
125	-1	Skopje, North Macedonia	69.94
126	-	Santa Cruz de la Sierra, Bolivia	69.75
127	+1	Santiago de los Caballeros, Dominican Republic	67.56
128	-1	Mumbai, India	65.63
129	+1	Oran, Algeria	63.33
130	+3	Kumasi, Ghana	62.18
131	-	La Paz, Bolivia	60.75
132	+2	Vientiane, Laos	59.51
133	-4	Johannesburg, South Africa	59.31
134	+1	Chattogram, Bangladesh	58.88
135	-3	Rabat, Morocco	58.59
136	+1	Abidjan, Côte d'Ivoire	56.97
137	+2	Nouakchott, Mauritania	55.78
138	+2	Bouake, Côte d'Ivoire	55.48
139	-1	Casablanca, Morocco	54.16
140	-4	Port-au-Prince, Haiti	53.95
141	-	Cape Town, South Africa	53.55
142	+1	South Jakarta, Indonesia	52.49
143	-1	Phnom Penh, Cambodia	51.54
144	+2	Ouagadougou, Burkina Faso	48.51
145	-	Dushanbe, Tajikistan	48.36
146	+3	Accra, Ghana	48.17
147	+9	Kano, Nigeria	47.93
148	+3	Bobo-Dioulasso, Burkina Faso	47.60
149	-2	Bekasi, Indonesia	47.45
150	+29	Mbuji-Mayi, DR Congo	47.43
151	-3	Kinshasa, DR Congo	46.45
152	-	Baghdad, Iraq	45.93
153	-3	Tbilisi, Georgia	45.55
154	+1	Maputo, Mozambique	43.56
155	-2	Kigali, Rwanda	43.21
156	-2	Libreville, Gabon	39.65
157	+1	Lagos, Nigeria	36.28
158	-1	Lomé, Togo	35.61
159	-	Abomey Calavi, Benin	34.85
160	+3	Matola, Mozambique	33.66
161	+1	Yangon, Myanmar (Burma)	33.25
162	+2	Antananarivo, Madagascar	31.36
163	-3	Harare, Zimbabwe	31.35
164	+2	Kampala, Uganda	29.08
165	+2	Dakar, Senegal	28.53
166	+6	Cotonou, Benin	27.65
167	+3	Colombo, Sri Lanka	25.38
168	+3	Luanda, Angola	25.31
169	+6	Beirut, Lebanon	24.69
170	-2	Aden, Yemen	24.61
171	+3	Tunis, Tunisia	24.50
172	+1	Mosul, Iraq	23.91
173	+3	Dar es Salaam, Tanzania	23.44
174	+4	Bulawayo, Zimbabwe	23.33
175	+2	Yaoundé, Cameroon	23.13
176	-7	Mandalay, Myanmar (Burma)	22.83
177	+7	Mashhad, Iran	22.37
178	+2	Karachi, Pakistan	21.20
179	+2	Tehran, Iran	19.85
180	+2	Mogadishu, Somalia	19.07
181	+2	Lahore, Pakistan	18.75
182	-	Djibouti, Djibouti	18.73
183	+2	Sfax, Tunisia	18.38
184	+2	Nairobi, Kenya	17.69
185	+2	Mwanza, Tanzania	16.56
186	+3	Mombasa, Kenya	14.20
187	-	Conakry, Guinea	13.32
188	+2	Hargeisa, Somalia	13.27
189	-	Addis Ababa, Ethiopia	12.89
190	+2	Tripoli, Libya	10.58
191	-	Misrata, Libya	10.31
192	+1	Douala, Cameroon	9.76
193	+2	Lubango, Angola	5.79
194	-	Sanaa, Yemen	5.38
195	+1	Kabul, Afghanistan	4.93
196	+3	Damascus, Syria	4.67
197	-	Herat, Afghanistan	3.92
198	-	Havana, Cuba	3.71
199	+1	Aleppo, Syria	2.94
Show Less
Ookla Research™

New Silicon, New Speeds: How Apple&#8217;s N1 compares with Android Flagships for Wi-Fi Performance
November 17, 2025

Fast Trains, Slow Wi-Fi: The Reality of Onboard Connectivity in Europe and Asia
October 7, 2025

5G Coverage in Europe: Progress Toward Goals Amid Lingering Disparities
July 17, 2025
Starting June 2024, location inclusion criteria use the Precision Threshold for mobile and fixed broadband. Results are updated mid-month for the previous three months.

About Speedtest Global Index™ Interested in Speedtest data? Media inquiries
Powered by 

The contents of this report are the property of Ookla, LLC and may not be copied, redistributed, published, displayed, performed, modified, exploited or used for commercial purposes, including use in advertisements or other promotional content, without express written permission. This includes, but is not limited to, data, written analysis, images, logos, charts and graphs and other items that may appear on this page. Members of the press, academics, non-profit researchers and others using the findings in this report for non-commercial purposes are welcome to publicly share and link to report information with attribution to Ookla. For more information, please contact press@ookla.com.

Speedtest®
Advertise
Speedtest Awards™
Speedtest Servers™
Speedtest Performance Directory™
   
Ziff Davis
Ookla® Brands
Downdetector® 
Ekahau® 
RootMetrics® 
Apps
Android
Apple TV
iOS
macOS
Windows
© 2006-2026 Ookla, LLC., a Ziff Davis company. All Rights Reserved. Ookla®, Speedtest®, and Speedtest Intelligence® are among the federally registered trademarks of Ookla, LLC and may only be used with explicit written permission.

AccessibilityNetwork StatusPrivacy PolicyTerms of UseDo Not Sell My Personal InformationModern Slavery Policy

"

# ===== 2️⃣ 国家名标准化函数 =====
std_country <- function(x){
  x %>%
    str_trim() %>%
    str_replace_all("^Türkiye$", "Turkey") %>%
    str_replace_all("^Hong Kong \\(SAR\\)$", "Hong Kong") %>%
    str_replace_all("^Macau \\(SAR\\)$", "Macao") %>%
    str_replace_all("^Côte d'Ivoire$", "Cote d'Ivoire") %>%
    str_replace_all("^DR Congo$", "Democratic Republic of the Congo") %>%
    str_replace_all("^Myanmar \\(Burma\\)$", "Myanmar")
}

# ===== 3️⃣ 通用城市解析函数 =====
parse_city_block <- function(txt, type){
  
  if(type == "Mobile"){
    block <- str_split(txt, "Fixed Broadband")[[1]][1]
  } else {
    block <- str_split(txt, "Fixed Broadband")[[1]][2]
  }
  
  lines <- str_split(block, "\n")[[1]] %>% str_trim()
  
  df <- tibble(line = lines) %>%
    filter(str_detect(line, "^\\d+\\s")) %>%
    filter(str_detect(line, "\\d+\\.\\d{1,2}$")) %>%
    mutate(
      mbps = as.numeric(str_extract(line, "\\d+\\.\\d{1,2}$")),
      city_country = str_remove(line, "\\s\\d+\\.\\d{1,2}$") %>%
        str_replace("^\\d+\\s+[-+\\d—]+\\s+", "") %>%
        str_replace("^\\d+\\s+", "")
    ) %>%
    mutate(
      Country_raw = str_trim(str_extract(city_country, "[^,]+$")),
      City = str_trim(str_remove(city_country, ",[^,]+$")),
      Country = std_country(Country_raw),
      iso3 = countrycode(Country, "country.name", "iso3c"),
      Type = type,
      Year = 2025,
      Month = 12,
      YearMonth = "2025-12"
    ) %>%
    select(YearMonth, Year, Month, Type, City, Country, iso3, mbps)
  
  return(df)
}

# ===== 4️⃣ 生成数据 =====
city_mobile_2025_12 <- parse_city_block(raw_txt, "Mobile")
city_fixed_2025_12  <- parse_city_block(raw_txt, "Fixed")

city_all_2025_12 <- bind_rows(
  city_mobile_2025_12,
  city_fixed_2025_12
)

# ===== 5️⃣ 检查是否有未识别 ISO3 =====
city_all_2025_12 %>%
  filter(is.na(iso3)) %>%
  distinct(Country)

# ===== 6️⃣ 导出 Excel =====
write_xlsx(
  list(
    "City_Mobile_2025_12" = city_mobile_2025_12,
    "City_Fixed_2025_12"  = city_fixed_2025_12,
    "City_All_2025_12"    = city_all_2025_12
  ),
  "Speedtest_City_2025_12.xlsx"
)


