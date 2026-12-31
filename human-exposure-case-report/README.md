### Serologic Evidence of Human Exposure to Swine H3N2 clade 1990.4.a Influenza A Virus in a U.S. Swine Production Farm ###


#### Data ####
- Sequences from active surveillance sampling.
- Other swine IAV sequences were downloaded from NCBI Virus.
- Human reference sequences were accessed from https://github.com/flu-crew/offlu-VCM/blob/master/all-human-refs.fna and annoteded with "huVaccine" and "CandidateVaccineVirus".

#### Alignment ####
- case_report.fasta was aligned with MAFFT using default settings and saved as case_report.aln.

#### IQ-TREE ####
- Alignment files were used to make trees by IQ-TREE at http://iqtree.cibiv.univie.ac.at/.
  - Command `iqtree -T AUTO -s case_report.aln -m MFP -B 1000 --bnni --alrt 1000`
- IQ-TREE generated case_report.aln.log file.

#### Tree Processing ####
- Tree rendering is completed in FigTree.

#### Relative Detection Frequency Figures ####
- case_report_fig_script.r is the R script for both relative detection frequency figures

#### Related Citations: ####
 (pending)
