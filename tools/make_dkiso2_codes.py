#!/usr/bin/env python3
# 応用(Dkiso2)の各回のRコードを，テキストの掲載コード(lstlisting の code: ラベル)から作り直す(2026-11-29)
# 使い方: python3 tools/make_dkiso2_codes.py   → codes/Dkiso2/NN_*.R を上書き
# Stan のコード(stan: ラベル)は載せない＝学生が書く。課題の配布コード(codes/Dkiso2/kadai/)は別に置く
import re
from pathlib import Path
ROOT = Path(__file__).resolve().parent.parent
T = ROOT.parent / "psychometrics_syllabus/Psychometrics/v1_2/course_materials2/tex"
OUT = ROOT / "codes/Dkiso2"
CHAP = [("01", ["x16_Programming1", "x17_Programming2"], "01_BasicProgramming.R"), ("02", ["x18_DataGeneration"], "02_RandomVariables.R"),
        ("03", ["x19_Stan"], "03_exampleCmdstan.R"), ("04", ["x20_modeling1"], "04_exampleCmdstan.R"), ("05", ["x21_modeling2"], "05_exampleCmdstan.R"),
        ("06", ["x22_modeling3"], "06_AnovaExampleCmdstan.R"), ("07", ["x23_modeling4"], "07_WithinExampleCmdstan.R"), ("08", ["x24_modeling5"], "08_categoricalCmdstan.R"),
        ("09", ["x25_GLM"], "09_GLM_Cmdstan.R"), ("10", ["x26_HLM"], "10_GLMM_Cmdstan.R"), ("11", ["x27_mixed"], "11_Mixture_Cmdstan.R"),
        ("12", ["x28_IRTonBayes"], "12_IRT_Cmdstan.R"), ("13", ["x29_ChangePoint"], "13_changePoint_Cmdstan.R"), ("14", ["x30_SSpace"], "14_stateSpace_Cmdstan.R")]
for no, texs, fname in CHAP:
    titles, blocks, stans = [], [], []
    for t in texs:
        s = (T / f"{t}.tex").read_text(encoding="utf-8")
        m = re.search(r"\\chapter\{([^}]*)\}", s)
        titles.append(m.group(1) if m else t)
        for m in re.finditer(r"\\begin\{lstlisting\}\[([^\]]*)\](.*?)\\end\{lstlisting\}", s, re.S):
            opt, body = m.group(1), m.group(2)
            lab = re.search(r"label=\{?([^,}\]]+)", opt).group(1)
            cap = re.search(r"caption=\{([^}]*)\}", opt)
            cap = cap.group(1) if cap else ""
            if lab.startswith("stan:"):
                stans.append(lab)
                continue
            a, b = lab.split(":")[1].split("_")
            body = "\n".join(l.rstrip() for l in body.strip("\n").split("\n"))
            blocks.append((f"{int(a)}.{int(b)}", cap, body))
    uses_stan = bool(stans) or any("cmdstan" in b for _, _, b in blocks)
    lines = ["# 心理学データ解析応用/伴走サイトコード -----------------------------------------------------",
             "#  Programmed by kosugitti",
             "#  Licence ; Creative Commons BY-SA license (CC BY-SA) version 4.0",
             f"## テキスト「{'・'.join(titles)}」の掲載コード(コード番号はテキストと同じ)"]
    if uses_stan:
        lines += ["## Stanのコードはテキストを見ながら自分で書き，このファイルと同じフォルダに保存する",
                  "## 補助関数集 00_Appendix2_functions.R(「事前準備」からダウンロード)も同じフォルダに置いておく"]
    lines += ["", "# 準備 ----------------------------------------------------------------------", "", "rm(list = ls())"]
    if uses_stan:
        lines += ["library(tidyverse)", "library(cmdstanr)", 'source("00_Appendix2_functions.R")']
    lines.append("")
    for num, cap, body in blocks:
        head = f"# コード{num} {cap} "
        lines += ["", head + "-" * max(4, 60 - len(head)), "", body]
    (OUT / fname).write_text("\n".join(lines).rstrip() + "\n", encoding="utf-8")
    print(f"{no} {fname}: R {len(blocks)}本(Stan {len(stans)}本は載せない)")
