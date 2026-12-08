# GTLab: A Generalizability Theory Toolkit and Shiny Application in R

**Asst. Prof. Anusorn Koedsri**

Re-implementation EduG software from the published method (EduG User Guide, Cardinet-Tourneur, Brennan).

โปรแกรมคำนวณ Generalizability Theory ที่เขียนใหม่ด้วย R (ทำงานบน Apple Silicon ได้โดยตรง) โดยอ้างอิงวิธีการและสูตรจาก
EduG User Guide (IRDP, 2010), Cardinet & Tourneur (1985), Cardinet, Johnson & Pini (2009) และ Brennan (2001)
ไม่ได้ใช้โค้ดจากโปรแกรม EduG ต้นฉบับ

## เริ่มใช้งาน (Windows)
1. ติดตั้ง R จาก https://cran.r-project.org/bin/windows/base/
2. ดับเบิลคลิก `Run-GTLab.bat` (ครั้งแรกจะติดตั้งแพ็กเกจ shiny อาจใช้เวลาหลายนาที) แอปจะเปิดในเบราว์เซอร์
3. ถ้า Windows เตือน SmartScreen ให้เลือก More info > Run anyway
(ใช้ได้กับ macOS ด้วยการดับเบิลคลิก `Run-EduG.command`)

## เริ่มใช้งาน (macOS)
1. ติดตั้ง R สำหรับ macOS (arm64) จาก https://cran.r-project.org/bin/macosx/
2. ดับเบิลคลิก `Run-EduG.command` (ครั้งแรก: คลิกขวา > Open) แอปจะเปิดในเบราว์เซอร์
   หรือในเทอร์มินัล: `Rscript -e 'shiny::runApp(".")'`
3. ลองใช้ตัวอย่างใน `examples/`:
   - `demo_Px_R_in_T_SIMULATED.txt` (ข้อมูลจำลอง design Px(R:T), 10 คน 3 งาน 4 ผู้ตรวจต่องาน; ค่าเริ่มต้นในแอปตั้งไว้ตรงกับไฟล์นี้)
   - `guide_RC_sums_of_squares.dat` (ตัวอย่างในคู่มือ: เลือก Sums of squares, design `Rows;R;4;INF` และ `Cols;C;5;INF`, measurement `R/C` ต้องได้ 0.250 / 0.225)

## รูปแบบข้อมูล
- Design: หนึ่งบรรทัดต่อหนึ่ง facet `ชื่อ ; label ; จำนวนระดับที่สังเกต ; ขนาด universe` (INF = ไม่จำกัด, เท่ากับจำนวนที่สังเกต = fixed)
  facet ซ้อน เขียน `R:T` ต้องประกาศ facet ที่ถูกซ้อน (T) ไว้ก่อน
- ข้อมูลดิบ: คอลัมน์เดียวเรียงแบบ EduG (facet แรกเปลี่ยนช้าที่สุด facet สุดท้ายเปลี่ยนเร็วที่สุด) หรือตารางที่มีหัวคอลัมน์เป็น label ของ facet และคอลัมน์ `score`
- Sums of squares: `source;SS;df` (บรรทัดละ source)
- ข้อมูลต้องครบและสมดุล (เหมือน EduG)

## ที่ทำได้
ANOVA (Random / Mixed / Corrected ด้วย Whimbey), G study (relative/absolute), Phi(lambda) พร้อม restricted estimate,
Optimization (D study สูงสุดตามจำนวน option ที่กรอก), G-Facets, Means and variances, บันทึกรายงานเป็น .txt

## ตัวอย่างจากข้อมูลจริงของ Brennan (โฟลเดอร์ `examples/`)
แต่ละโฟลเดอร์มี `data.txt` (รูปแบบเวกเตอร์ของ EduG), `setup.txt` (design/ตัวเลือก) และ `report.txt` (ผลลัพธ์) และเลือกโหลดจากเมนู "Load an example" ในแอปได้
| โฟลเดอร์ | โมเดล | ที่มาของข้อมูล |
|---|---|---|
| 01 | Px(R:T), Tasks fixed (P/TR) | Brennan synthetic data set 4 |
| 02 | Px(R:T), Tasks random | เหมือน 01 |
| 03 | Px(R:T), แยกแยะ Tasks (T/PR) | เหมือน 01 |
| 04 | PxT | 01 เฉลี่ยผู้ตรวจ 4 คนต่องาน (ข้อมูลดัดแปลง) |
| 05 | PxR | 01 เฉพาะ Task 1 |
| 06, 07 | Px(I:H), Subtests fixed / random | Rajaratnam (ชุดย่อยที่สมดุล: 2 ข้อแรกของแต่ละ subtest) |
| 08 | PxI | Rajaratnam Subtest 2 (4 ข้อ) |

| 09 | PxIxO, Items และ Occasions random (3 facet crossed) | จำลอง ตามรูปแบบใน Shavelson & Webb (1991) |
| 10 | PxIxO, Occasions fixed | ข้อมูลเดียวกับ 09 |
| 11 | Px(I:O) ข้อสอบต่างชุดในแต่ละครั้ง | จำลอง |
| 12 | (P:S)xI นักเรียนซ้อนในโรงเรียน (SP/I) | จำลอง |

ตัวอย่าง 09–12 เป็นข้อมูลจำลอง (สร้างด้วย `tests/make_examples_primer.R`, seed คงที่) ไม่ใช่ข้อมูลหรือตัวเลขที่พิมพ์ในหนังสือ

ข้อมูล Rajaratnam ต้นฉบับไม่สมดุล (2, 4, 2 ข้อต่อ subtest) EduG จึงใช้ตรงๆ ไม่ได้ จึงตัดเป็นชุดย่อย
ข้อมูลทั้งสองชุดมาจากแพ็กเกจ R `gtheory` (CRAN) ที่นำข้อมูลของ Brennan (2001) มาเผยแพร่

## การตรวจสอบ
`Rscript tests/test_core.R` — 27 รายการ รวมตัวอย่างในคู่มือ (0.250/0.225), เทียบ SS กับ `aov()/lm()`,
Coef_G ใน P x I แบบ random เท่ากับ Cronbach's alpha, และสูตรของ Brennan สำหรับ p x (r:t) เมื่อ T fixed

## ข้อจำกัด
- ตัวเลขตรงกับค่าที่พิมพ์ไว้ในคู่มือ EduG สำหรับข้อมูล Brennan 4 (Phi 0.723, 0.806, 0.797, Phi(lambda) 0.811, 0.698/0.723) แต่ยังไม่ได้เทียบกับ EduG ที่รันจริงในทุกโมเดล (เช่น finite universe, nested differentiation)
- ยังไม่มีข้อมูล Brennan จริงสำหรับโมเดลสามแฟกเตอร์ที่ crossed เต็ม (PxIxO) ในตัวอย่าง
- การจัดสรร error variance เมื่อมี facet แบบ finite/fixed ผสมกัน สร้างจากคำอธิบายในคู่มือและทฤษฎี (Cornfield-Tukey) ไม่ใช่จากซอร์สโค้ด

## อ้างอิง
ดูรายการอ้างอิง APA 7th ใน `REFERENCES.md` และแท็บ "About & references" ในแอป

## อัปเดต: นำเข้าตารางแบบกว้าง (wide) โดยตรง
ขั้น "Add data" เลือก **Wide tables**: แต่ละไฟล์ = 1 ตาราง (แถว = facet แรก เช่น นักเรียน, คอลัมน์ = facet ที่สอง เช่น ข้อ) ถ้ามี facet ที่สาม (เช่น ผู้ตรวจ) ให้อัปโหลดหลายไฟล์พร้อมกัน ไฟล์ละหนึ่งระดับ จับคู่ตามลำดับตัวอักษรของชื่อไฟล์ (เช่น human_1, AI_2) รองรับ .csv/.txt (และ .xlsx เมื่อติดตั้งแพ็กเกจ readxl) ใช้ได้กับดีไซน์ crossed 2–3 facet

## เพิ่มใน v0.1.2: ความสอดคล้องระหว่างผู้ตรวจ + ช่วงความเชื่อมั่น
- ถ้าดีไซน์มี facet ที่ชื่อเป็นผู้ตรวจ (Raters, Judges, Method, Human, AI ฯลฯ) ซึ่ง crossed และมี ≥ 2 ระดับ หน้าผลลัพธ์จะแสดง correlation, ICC (absolute/consistency), exact/within-1 agreement, weighted kappa (เมื่อคะแนนเป็นจำนวนเต็มหมวดหมู่) และตารางรายข้อ
- ช่วงความเชื่อมั่น 95% ของ Coef_G ด้วย bootstrap (สุ่มนักเรียน 500 ครั้ง) ปิดได้ใน Advanced options
- ทั้งสองส่วนบันทึกอยู่ในรายงาน .txt ด้วย (ต้องรีสตาร์ทแอปหลังอัปเดตไฟล์)

## เพิ่มใน v0.2.0
- **ข้อมูลสูญหาย (unbalanced)**: ติ๊ก "Some scores are missing" ในขั้น Add data เว้นเซลล์ที่ไม่มีคะแนนให้ว่าง (หรือเขียน NA) โปรแกรมจะประมาณ variance components ด้วยวิธี Henderson Method 1 และใช้ค่าเฉลี่ยฮาร์โมนิกของจำนวนระดับในสูตร D study ใช้ได้เฉพาะเมื่อทุกเฟเซตเป็น random (universe = INF) เพราะ fixed/finite ต้องการข้อมูลครบ ส่วนความสอดคล้องระหว่างผู้ตรวจจะไม่ถูกคำนวณเมื่อมีข้อมูลสูญหาย
- **Bootstrap หลายเฟเซต**: ช่อง "Bootstrap: facet label(s) to resample" เช่น `PI` สุ่มทั้งผู้สอบและข้อสอบ ค่าเริ่มต้น (ว่าง) สุ่มเฉพาะผู้สอบเหมือนเดิม ผลจำลองใน `validation/coverage_results.md` ชี้ว่าสุ่มเฉพาะผู้สอบทำให้ช่วงของสัมประสิทธิ์สัมบูรณ์แคบเกินไป (ครอบคลุม 85–87% แทน 95%) การสุ่มสองเฟเซตเข้าใกล้ 95% มากกว่า ตรวจแล้วเฉพาะดีไซน์ P x I แบบ random
- **ชุดตรวจสอบ** `validation/`: `run_validation.R` สร้างตัวเลขจากตัวอย่างทั้ง 12 ชุดพร้อมแม่แบบให้กรอกค่าจาก EduG/urGENOVA แล้ว `compare.R` เทียบให้ ดู `validation/VALIDATION.md`
- `Rscript tests/test_unbalanced.R` — 17 รายการ: Henderson เท่ากับ ANOVA เมื่อข้อมูลครบ (4 ดีไซน์) และกู้ค่าจริงเมื่อสูญหาย 25%

## เพิ่มหลัง v0.2.0 (กำลังพัฒนา)
- **REML สำหรับข้อมูลขาดหาย** เป็นค่าเริ่มต้นใหม่ (average-information REML เขียนด้วย R พื้นฐาน) เลือก Henderson's Method 1 ได้ในขั้น Add data ถ้าจำนวน random effects เกิน 2,000 โปรแกรมจะใช้ Henderson และแจ้งในผล ทดสอบกับข้อมูลสุ่ม 150 ชุด (ไขว้ ซ้อน 2–3 เฟเซต ขาดหาย 5–70%) ได้ค่าสูงสุดของ likelihood ทุกชุด
- **ย่อหน้าผลแบบ APA 7** สร้างจากตัวเลขโดยตรงทุกครั้ง และปุ่ม "Reword with AI" (เลือก Groq ฟรี, Grok หรือเซิร์ฟเวอร์ GTLab บน Cloudflare) ส่งไปเฉพาะตัวเลขสรุป ไม่ส่งคะแนน ตัวเลขทุกตัวในข้อความที่ได้กลับมาจะถูกตรวจเทียบกับผล
- ตั้งค่า key ล่วงหน้าได้ด้วยตัวแปรแวดล้อม `GROQ_API_KEY`, `XAI_API_KEY` หรือ `GTLAB_AI_KEY` (+ `GTLAB_AI_URL`)
- ปุ่ม "Save R script that reproduces this analysis" และข้อความเตือนในหน้าผล
- โฟลเดอร์ `cloudflare-worker/` สำหรับ deploy บริการเขียนย่อหน้าผลบน Workers AI (ดู README ในโฟลเดอร์)
- ชุดทดสอบ: `tests/test_unbalanced.R`, `tests/test_features.R`, `tests/test_interpret.R`, `tests/smoke_app.R` (ทดสอบแอปทุกเส้นทางข้อมูลแบบไม่เปิดหน้าจอ)

## ใบอนุญาต
© 2026 Anusorn Koedsri — GNU GPL v3 หรือใหม่กว่า (ใช้ ศึกษา ดัดแปลง และแจกต่อได้ รวมถึงเพื่อการสอนและวิจัย โดยต้องคงประกาศลิขสิทธิ์และใช้สัญญาอนุญาตเดียวกัน พร้อมเปิดซอร์สโค้ด และขอให้อ้างอิง) รายละเอียดใน `LICENSE.txt`
