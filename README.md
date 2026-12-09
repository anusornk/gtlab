# GTLab: A Generalizability Theory Toolkit and Shiny Application in R

[![DOI](https://zenodo.org/badge/github/1487125926.svg)](https://doi.org/10.5281/zenodo.24962855)

**Language / ภาษา:** [English](#en) · [ภาษาไทย](#th)

---

<a id="en"></a>
## English

GTLab estimates variance components and reliability (generalizability) coefficients for educational and psychological measurement designs. It is a free, open-source re-implementation, written in R, of the generalizability theory methods of EduG (the Cardinet–Tourneur approach). It uses no code from EduG. You work in a guided web page on your own computer; no programming is needed.

Version 0.4.0 · Author: Asst. Prof. Anusorn Koedsri, Office of Registration, Records and Evaluation, Sukhothai Thammathirat Open University (ORCID [0000-0002-1772-5433](https://orcid.org/0000-0002-1772-5433))

### Quick start

You need **R** (free) and an internet connection the first time you start GTLab, which then installs the `shiny` package by itself (a few minutes, once only).

**Windows – easiest:** download **`GTLab-Setup.exe`** from the [latest release](https://github.com/anusornk/gtlab/releases/latest) and run it. It includes R; nothing else to install. If Windows shows "Windows protected your PC", choose **More info > Run anyway** (the installer is not code-signed).

**Windows – from the source files**
1. Install R from <https://cran.r-project.org/bin/windows/base/>.
2. Download GTLab (green **Code** button > **Download ZIP**, or the ZIP from Zenodo) and unzip it.
3. Double-click **`Run-GTLab.bat`**. GTLab opens in your web browser.
4. If Windows shows "Windows protected your PC", choose **More info > Run anyway**.

**macOS** (Apple Silicon and Intel)
1. Install R for your Mac from <https://cran.r-project.org/bin/macosx/> (arm64 for Apple Silicon).
2. Download and unzip GTLab.
3. Right-click **`Run-GTLab.command`** > **Open** > **Open**. GTLab opens in your web browser.
4. If macOS says the file cannot be opened or you lack permission, use one of these instead:
   - open **Terminal**, type `chmod +x ` (with a space), drag `Run-GTLab.command` into the window, press Return, then try step 3 again; or
   - open the **R** app and type `shiny::runApp("~/Downloads/gtlab")`, replacing the path with where your GTLab folder is.

To stop GTLab, close the browser tab and the black terminal window (or press Esc in R).

### Using GTLab

The app has four steps:

1. **Start** – open one of the 12 built-in examples, or start with your own data.
2. **Describe your study** – one row per facet (persons, items, raters, occasions …): its name, number of levels, whether it is crossed with or nested in another facet, and whether its levels are a sample (random), all levels of interest (fixed), or part of a known finite set.
3. **Add data** – choose one of:
   - **Wide tables**: one file per rater or occasion (rows = persons, columns = items); `.csv`, `.txt`, or `.xlsx`.
   - **Long CSV**: one row per score; download a template that matches your design, fill in the `score` column, upload it.
   - **Sums of squares** from a published ANOVA table (`source;SS;df`, one line per source).

   **Missing scores**: leave the cell empty (or write `NA`) and tick *Some scores are missing*. This works when every facet is random; GTLab then uses REML (or Henderson's Method 1).
4. **Results** – reliability coefficients with a 95% bootstrap interval, warnings, a plain-language interpretation, the full report (`.txt`), a decision-study plot, an R script that reproduces the analysis, and a results paragraph in APA 7 style.

### What GTLab does
- Crossed and nested designs with up to 8 facets that may be random, fixed, or finite; any facet can be the object of measurement.
- Variance components by ANOVA (complete data) or REML / Henderson's Method 1 (missing scores, all facets random).
- Relative and absolute coefficients (Eρ², Φ), Φ(λ) for a cut score, decision (D) studies, G-Facets.
- Rater agreement: correlations, ICC, quadratic weighted kappa.
- Bootstrap intervals that can resample several facets.
- Optional: reword the APA paragraph with an AI model (Groq, xAI, or the GTLab Cloudflare service). Only summary numbers are sent, never your scores; you need your own API key, which is not saved. Every number in the reply is checked.

### What is in the folder

| You need | For developers and reviewers |
|---|---|
| `Run-GTLab.bat` (Windows), `Run-GTLab.command` (macOS), `launch.R` | `R/` calculation engine and app code, `app.R` |
| `examples/` built-in data sets (also opened from the app) | `tests/` automated tests, `validation/` comparison with other programs |
| `README.md`, `LICENSE.txt` | `replication/` scripts that reproduce the results of the accompanying manuscript, `cloudflare-worker/` optional AI service, `installer/` Windows installer build |

### For R users
```r
for (f in c("gtheory", "helpers", "agreement", "interpret")) source(file.path("R", paste0(f, ".R")))
fac <- gt_facets(c("Persons", "Items"), c("P", "I"), n = c(30, 8), N = c(Inf, Inf))
an  <- gt_analyze(fac, arr = my_30_by_8_matrix)      # NA marks a missing score
gs  <- gt_gstudy(an, gt_parse_measurement("P/I", fac))
c(gs$coef_rel, gs$coef_abs)
```
Run the tests with `Rscript tests/test_core.R` (and `test_unbalanced.R`, `test_features.R`, `test_interpret.R`).

### How to cite
Koedsri, A. (2026). *GTLab: A generalizability theory toolkit and Shiny application in R* (Version 0.4.0) [Computer software]. Sukhothai Thammathirat Open University. https://doi.org/10.5281/zenodo.24962855

This DOI always resolves to the latest version; each version also has its own DOI on Zenodo. Version 0.4.0: https://doi.org/10.5281/zenodo.24963104. Version 0.3.0: https://doi.org/10.5281/zenodo.24962856 (0.3.1 changes documentation only). Methods: Cardinet & Tourneur (1985); Cardinet, Johnson & Pini (2010); Brennan (2001); see `REFERENCES.md`.

### License
GNU General Public License v3 or later (`LICENSE.txt`). You may use, study, change, and share GTLab, including for teaching and research; changed versions must keep the copyright notice and the same license, with source code.

[↑ Top](#gtlab-a-generalizability-theory-toolkit-and-shiny-application-in-r) · [ภาษาไทย](#th)

---

<a id="th"></a>
## ภาษาไทย

GTLab ประมาณองค์ประกอบความแปรปรวนและสัมประสิทธิ์ความเชื่อมั่น (generalizability coefficients) ของการวัดทางการศึกษาและจิตวิทยา เป็นโปรแกรมฟรีแบบโอเพนซอร์สที่เขียนใหม่ด้วย R ตามวิธีของ EduG (แนวทาง Cardinet–Tourneur) โดยไม่ใช้โค้ดของ EduG ผู้ใช้ทำงานผ่านหน้าเว็บบนเครื่องของตนเองทีละขั้น ไม่ต้องเขียนโปรแกรม

รุ่น 0.4.0 · ผู้พัฒนา: ผศ.ดร.อนุสรณ์ เกิดศรี สำนักทะเบียนและวัดผล มหาวิทยาลัยสุโขทัยธรรมาธิราช

### เริ่มใช้งาน

ต้องมีโปรแกรม **R** (ฟรี) และต่ออินเทอร์เน็ตตอนเปิดครั้งแรก เพราะ GTLab จะติดตั้งแพ็กเกจ `shiny` ให้เอง (ใช้เวลาไม่กี่นาที ทำครั้งเดียว)

**Windows แบบง่ายที่สุด:** ดาวน์โหลด **`GTLab-Setup.exe`** จาก [release ล่าสุด](https://github.com/anusornk/gtlab/releases/latest) แล้วติดตั้ง ตัวติดตั้งรวม R มาให้แล้ว ไม่ต้องลงโปรแกรมอื่น ถ้า Windows ขึ้นว่า "Windows protected your PC" ให้กด **More info > Run anyway** (ตัวติดตั้งยังไม่มีลายเซ็นดิจิทัล)

**Windows แบบใช้ไฟล์ซอร์ส**
1. ติดตั้ง R จาก <https://cran.r-project.org/bin/windows/base/>
2. ดาวน์โหลด GTLab (ปุ่มสีเขียว **Code** > **Download ZIP** หรือไฟล์ ZIP จาก Zenodo) แล้วแตกไฟล์
3. ดับเบิลคลิก **`Run-GTLab.bat`** โปรแกรมจะเปิดในเบราว์เซอร์
4. ถ้า Windows ขึ้นว่า "Windows protected your PC" ให้กด **More info > Run anyway**

**macOS** (ชิป Apple และ Intel)
1. ติดตั้ง R สำหรับ Mac จาก <https://cran.r-project.org/bin/macosx/> (เครื่องชิป Apple เลือกรุ่น arm64)
2. ดาวน์โหลดและแตกไฟล์ GTLab
3. คลิกขวาที่ **`Run-GTLab.command`** > **Open** > **Open** โปรแกรมจะเปิดในเบราว์เซอร์
4. ถ้า macOS แจ้งว่าเปิดไม่ได้หรือไม่มีสิทธิ์ ให้เลือกใช้วิธีใดวิธีหนึ่งด้านล่างแทน
   - เปิด **Terminal** พิมพ์ `chmod +x ` (เว้นวรรคท้าย) ลากไฟล์ `Run-GTLab.command` มาวางในหน้าต่าง กด Return แล้วทำข้อ 3 ใหม่ หรือ
   - เปิดแอป **R** แล้วพิมพ์ `shiny::runApp("~/Downloads/gtlab")` โดยแก้ที่อยู่ให้ตรงกับตำแหน่งโฟลเดอร์ GTLab

ปิดโปรแกรมได้โดยปิดแท็บเบราว์เซอร์และหน้าต่างสีดำ (หรือกด Esc ในโปรแกรม R)

### ขั้นตอนในโปรแกรม

1. **Start** เปิดตัวอย่างสำเร็จรูป 12 ชุด หรือเริ่มด้วยข้อมูลของตนเอง
2. **Describe your study** ระบุเฟเซตทีละแถว (ผู้สอบ ข้อสอบ ผู้ตรวจ ครั้งที่สอบ ฯลฯ) ได้แก่ ชื่อ จำนวนระดับ ไขว้หรือซ้อนในเฟเซตอื่น และระดับเป็นตัวอย่างสุ่ม (random) ครบทุกระดับที่สนใจ (fixed) หรือเป็นส่วนหนึ่งของจำนวนจำกัดที่ทราบ (finite)
3. **Add data** เลือกได้ 3 แบบ
   - **Wide tables** หนึ่งไฟล์ต่อผู้ตรวจหรือต่อครั้ง (แถว = ผู้สอบ, คอลัมน์ = ข้อ) ใช้ `.csv` `.txt` หรือ `.xlsx`
   - **Long CSV** หนึ่งแถวต่อหนึ่งคะแนน ดาวน์โหลดแม่แบบที่ตรงกับแบบแผน กรอกคอลัมน์ `score` แล้วอัปโหลด
   - **Sums of squares** จากตาราง ANOVA ที่ตีพิมพ์ (`source;SS;df` บรรทัดละแหล่ง)

   **คะแนนขาดหาย** เว้นช่องว่างไว้ (หรือพิมพ์ `NA`) แล้วติ๊ก *Some scores are missing* ใช้ได้เมื่อทุกเฟเซตเป็นแบบสุ่ม โปรแกรมจะประมาณด้วย REML (หรือ Henderson's Method 1)
4. **Results** ได้สัมประสิทธิ์พร้อมช่วงความเชื่อมั่น 95% แบบบูตสแตรป ข้อควรระวัง คำแปลผลภาษาธรรมดา รายงานฉบับเต็ม (`.txt`) กราฟ D study สคริปต์ R ที่ทำซ้ำการวิเคราะห์ได้ และย่อหน้ารายงานผลแบบ APA 7

### ความสามารถ
- แบบแผนไขว้และซ้อนได้ถึง 8 เฟเซต เฟเซตเป็นแบบสุ่ม คงที่ หรือจำกัดได้ และเฟเซตใดก็เป็นเป้าหมายของการวัดได้
- องค์ประกอบความแปรปรวนด้วย ANOVA (ข้อมูลครบ) หรือ REML / Henderson's Method 1 (คะแนนขาดหาย ทุกเฟเซตสุ่ม)
- สัมประสิทธิ์สัมพัทธ์และสัมบูรณ์ (Eρ², Φ) Φ(λ) สำหรับคะแนนตัด การศึกษา D และ G-Facets
- ความสอดคล้องระหว่างผู้ตรวจ ได้แก่ สหสัมพันธ์ ICC และ weighted kappa
- ช่วงความเชื่อมั่นแบบบูตสแตรปที่สุ่มซ้ำได้หลายเฟเซต
- (เลือกใช้) ให้ AI เรียบเรียงย่อหน้า APA ใหม่ ผ่าน Groq, xAI หรือบริการ GTLab บน Cloudflare โดยส่งเฉพาะตัวเลขสรุป ไม่ส่งคะแนน ผู้ใช้ใส่ API key ของตนเองซึ่งโปรแกรมไม่บันทึก และโปรแกรมตรวจตัวเลขทุกตัวในข้อความที่ได้กลับมา

### ไฟล์ในโฟลเดอร์

| ผู้ใช้ทั่วไปใช้ | สำหรับนักพัฒนาและผู้ตรวจ |
|---|---|
| `Run-GTLab.bat` (Windows), `Run-GTLab.command` (macOS), `launch.R` | `R/` ส่วนคำนวณและโค้ดแอป, `app.R` |
| `examples/` ข้อมูลตัวอย่าง (เปิดจากในแอปได้) | `tests/` ชุดทดสอบ, `validation/` ชุดเทียบกับโปรแกรมอื่น |
| `README.md`, `LICENSE.txt` | `replication/` สคริปต์ทำซ้ำผลของต้นฉบับบทความ, `cloudflare-worker/` บริการ AI, `installer/` สร้างตัวติดตั้ง Windows |

### การอ้างอิง
Koedsri, A. (2026). *GTLab: A generalizability theory toolkit and Shiny application in R* (Version 0.4.0) [Computer software]. Sukhothai Thammathirat Open University. https://doi.org/10.5281/zenodo.24962855

DOI ข้างต้นชี้ไปรุ่นล่าสุดเสมอ และแต่ละรุ่นมี DOI ของตนเองบน Zenodo รุ่น 0.4.0: https://doi.org/10.5281/zenodo.24963104 รุ่น 0.3.0: https://doi.org/10.5281/zenodo.24962856 (รุ่น 0.3.1 แก้เฉพาะเอกสาร) รายการอ้างอิงด้านวิธีการอยู่ใน `REFERENCES.md`

### สัญญาอนุญาต
GNU GPL รุ่น 3 หรือใหม่กว่า (`LICENSE.txt`) ใช้ ศึกษา ดัดแปลง และแจกต่อได้ รวมถึงเพื่อการสอนและการวิจัย ฉบับที่ดัดแปลงต้องคงประกาศลิขสิทธิ์ ใช้สัญญาอนุญาตเดียวกัน และเปิดซอร์สโค้ด

[↑ กลับด้านบน](#gtlab-a-generalizability-theory-toolkit-and-shiny-application-in-r) · [English](#en)
