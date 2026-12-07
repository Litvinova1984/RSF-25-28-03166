# R analysis scripts | Study B (November 2026)

The scripts are the final analytical versions used for the year-one results. The linguistic script has only its author-specific default paths removed. They are supplied for inspection of the methods, not as a self-contained executable replication bundle.

| Script | Analysis |
|---|---|
| `02_detection_attention.R` | Origin judgments, confidence, subjective cues and form-stratified respondent bootstrap |
| `03_label_effects.R` | Four primary authorship-label contrasts and origin-specific comparisons |
| `04_prompt_effects.R` | Within-participant BASIC–AUTHOR comparisons under identical labels |
| `05_prompt_linguistics.R` | Fixed semantic, stylometric and lexical feature extraction and global prompt contrasts |

Scripts 02–04 require the original prepared participant-level RDS; it is not distributed. The preparation script and attention-check answer are not part of this release. Script 05 requires the original text CSV, frozen feature specification, two calibration CSVs, the SynTagRus UDPipe model and RusVectores embeddings. These inputs are not included. For linguistic feature definitions, consult the [published semantic-domain resource](https://github.com/Litvinova1984/ICRES2024) and the cited publications. The original software and feature specification versions are recorded in the aggregate analysis reports.

No API keys, individual responses, psychological profiles or source text datasets are distributed. No models have been rerun in assembling this package.
