<div align="center">

<a href="https://cuni-sprout.github.io/"><img src="https://cuni-sprout.github.io/assets/logo/sprout_wordmark.webp" width="320" alt="SPROuT logo: the word SPROuT in green and blue letters with leaves growing from them"></a>

<a href="https://cuni-sprout.github.io/day1/"><img src="https://cuni-sprout.github.io/assets/logo/sprout_badge_organise_ring.png" width="133" alt="Day 1 badge: Organise"></a>

# SPROuT Day 1 mini project: Fix this messy project

**A hands-on exercise to apply Day 1 concepts: project organization, folder structure, and portable file paths.**

**SPROuT: Science Powered through Reproducibility, Openness, and Teamwork** (MB120C26), a course of the Faculty of Science, Charles University. This repository holds the mini project of Day 1, ORGANISE: a messy research project for you to organise.

**[Day 1 slides](https://cuni-sprout.github.io/SPROuT-Day1/)** · [PDF](https://cuni-sprout.github.io/SPROuT-Day1/current/presentation.pdf) · [Day 1 repository](https://github.com/CUNI-SPRouT/SPROuT-Day1) · [Course website](https://cuni-sprout.github.io/) · [Forum](https://github.com/orgs/CUNI-SPRouT/discussions)

| **📚 Course** | **⚙️ Technical** | **✅ Exercise** |
|:---:|:---:|:---:|
| [![day: 1 of 5](https://img.shields.io/badge/day-1_of_5-1A5E58?style=flat-square&labelColor=1E2A22)](https://cuni-sprout.github.io/day1/) | ![language: R](https://img.shields.io/badge/language-R-226F87?style=flat-square&labelColor=1E2A22&logo=r&logoColor=F3EFE3) | ![difficulty: beginner](https://img.shields.io/badge/difficulty-beginner-357A3B?style=flat-square&labelColor=1E2A22) |
| ![type: mini project](https://img.shields.io/badge/type-mini_project-1A5E58?style=flat-square&labelColor=1E2A22) | ![tools: RStudio · here](https://img.shields.io/badge/tools-RStudio_%C2%B7_here-226F87?style=flat-square&labelColor=1E2A22) | ![⚠️: intentionally messy](https://img.shields.io/badge/⚠️-intentionally_messy-B54A33?style=flat-square&labelColor=1E2A22) |
| ![topic: Project organisation](https://img.shields.io/badge/topic-Project_organisation-1A5E58?style=flat-square&labelColor=1E2A22) | ![duration: 20 min](https://img.shields.io/badge/duration-20_min-226F87?style=flat-square&labelColor=1E2A22) | [![Licence: CC BY 4.0 for content, MIT for code](https://img.shields.io/badge/CC_BY_4.0_%C2%B7_MIT_code-1E2A22?style=flat-square)](LICENSE.md) |

</div>

## About this exercise

This mini-project is part of the **SPROuT Day 1: ORGANISE** session, where you learn to lay the foundations for tidy, reproducible research. This practical exercise brings together all the concepts from today's course.

## How to start

Work on one laptop per group. Download the project from its [latest release](https://github.com/CUNI-SPRouT/Day1-mini_project/releases/latest): under **Assets**, click **Source code (zip)**, then unzip it. Make the folder an RStudio project: **File > New Project > Existing Directory**, then choose the unzipped folder (in Positron, open the folder with **File > Open Folder** and create an empty file called `.here` in it, so that `{here}` finds the project). Then work through the tasks below with your group.

## 🎯 Objective

Apply everything you learned today to fix a messy research project. Work in your group, on one laptop, to transform a poorly organized project into a well-structured, reproducible analysis that can run on any computer.

## 📋 The Scenario

A colleague has shared their data analysis project, but it's a disaster! The files are scattered everywhere, the paths won't work on your computer, and nobody knows which file does what. They need your help to make it properly organized and reproducible.

## 🔍 What's Wrong?

The current project has multiple issues that violate Day 1 principles:

### Project Organization Issues

- No R project file (`.Rproj`)
- Files scattered without logical organization
- No clear folder structure for data, scripts, or outputs
- Missing documentation about file purposes

### File Path Issues

- Hard-coded paths like `C:/Users/Someone/Documents/...`
- Will break when shared with collaborators

### Reproducibility Issues

- Unclear which script to run first
- No information about required packages
- Raw and processed data mixed together
- No separation of inputs and outputs

## 📁 Files Provided

- `myanalysis.R` - Main analysis script (messy!)
- `test.R` - Another script (what does it do?)
- `data_file1.csv` - Some data file
- `OLD_backup.csv` - Is this important?
- `notes_dont_delete.txt` - Important information buried in a text file
- `stuff/` - Mystery folder with files
- `temp/` - Random outputs

## 🎓 Deliverables

After fixing the project, post one reply per group to [the Day 1 mini-project thread of the forum](https://cuni-sprout.github.io/go/day1-mini/):

1. **Folder structure** - Run and copy output of:

   ```r
   library(fs)
   fs::dir_tree()
   ```

2. **Your fixed script** - Copy the full contents of your fixed `R/myanalysis.R` in a markdown code block:

   ````markdown
   ```r
   # Your fixed code here
   ```
   ````

## ⏱️ Time Allocation

You have **20 minutes** in class. In your group, aim for the core:

1. Make the folder an RStudio project (see How to start).
2. Create the folders `Data/Input/`, `R/` and `Outputs/`.
3. Move `data_file1.csv` and `stuff/measurements.csv` into `Data/Input/`, and `myanalysis.R` into `R/`.
4. In `R/myanalysis.R`, delete the `setwd()` line and write every file path with `here::here()`, for example `here::here("Data", "Input", "data_file1.csv")`. Change the lines that save files too, so that everything is saved in `Outputs/`. The script reads two files and saves six.
5. Restart R (**Session > Restart R**), open `R/myanalysis.R` and click **Source**.
6. Post the folder tree and your fixed script to the forum (see Deliverables).

**Done when:** after the restart, the script runs to the end and prints `"Analysis complete!"`, and `Outputs/` holds the six files it saves: two figures, three tables and the model summary.

**Go further**, if you have time or after class:

- Record the packages the project needs with `renv::init()`.
- Move all `library()` calls to the top of the script.
- Rename the files so that their names say what is inside.
- Decide what to do with `test.R`, `OLD_backup.csv`, `temp/` and `notes_dont_delete.txt`.
- Save processed data in `Data/Processed/` instead of `Outputs/`.
- Write your own `README.md` for the project: what is where and how to run it. These instructions stay online on [the repository page](https://github.com/CUNI-SPRouT/Day1-mini_project).

## 💡 Tips

### Getting Started

- Create an R project first (`.Rproj` file) - this is the foundation!
- Set up proper folder structure:

  ```
  ├─ Data/
  │   ├─ Input/      # Raw data (read-only)
  │   └─ Processed/  # Processed outputs
  ├─ R/              # All R scripts
  ├─ Outputs/        # Figures, tables, results
  └─ README.md       # Project documentation
  ```

- Move files into their proper locations

### File Path Improvements

- Install and load `{here}` package
- Replace absolute paths: `"C:/Users/..."` → `here::here("Data", "Input", "file.csv")`
- Test that paths work by restarting R and running again
- Use `here::here()` for ALL file operations (reading, writing, sourcing)

### Documentation

- Add comments to explain what each script does
- A README says what is where and how to run it (see Go further)

### Collaboration

- Work on one laptop per group. One person types; the others read the instructions, find the paths to change and check each step.
- Change who types every five minutes, so that everyone has a turn.
- Focus on Day 1 concepts (organization, portable paths, documentation)

## 🆘 If You Get Stuck

- Work together with your group members
- Review the [Day 1 presentation slides](https://cuni-sprout.github.io/SPROuT-Day1/)
- Check the Showcase project examples
- Ask questions in the [forum](https://github.com/orgs/CUNI-SPRouT/discussions)

## 📄 Data and licence

The CSV files (`data_file1.csv`, `OLD_backup.csv`, `stuff/measurements.csv`) were generated for this exercise.

The exercise text and these data files are licensed under the Creative Commons Attribution 4.0 International Licence (CC BY 4.0) and the R scripts under the MIT Licence; see [LICENSE.md](LICENSE.md). When reusing them, credit: SPROuT: Science Powered through Reproducibility, Openness, and Teamwork (MB120C26), Ondřej Mottl and contributors, Charles University, with a link to https://cuni-sprout.github.io/.

## 📚 Related Resources

- [SPROuT Day 1](https://github.com/CUNI-SPRouT/SPROuT-Day1): Project organization and structure
- [What They Forgot to Teach You About R](https://rstats.wtf/): Project-oriented workflow
- [{here} package documentation](https://here.r-lib.org/): Using portable file paths
- [Good enough practices in scientific computing](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1005510): Research project organization

## 📧 Communication

- **Forum**: [SPROuT forum](https://github.com/orgs/CUNI-SPRouT/discussions)
- **Email**: <ondrej.mottl@natur.cuni.cz>
- **Course website**: [cuni-sprout.github.io](https://cuni-sprout.github.io/)

---

Good luck! 🚀

**Instructor**: Ondřej Mottl  
**Institution**: Department of Botany, Faculty of Science, Charles University  
**Laboratory**: [Laboratory of Quantitative Ecology](https://ondrejmottl.github.io/lab/about_the_lab.html)
