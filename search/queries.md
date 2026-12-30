# Queries and reference values

The exported records are protected by the licences of the databases and are not included.

## Scopus, 1 December 2026: 154 records

```
( TITLE(A) OR KEY(A) )
AND TITLE-ABS-KEY(B) AND TITLE-ABS-KEY(C)
AND PUBYEAR > 2019 AND PUBYEAR < 2025
AND LANGUAGE(english)
AND DOCTYPE(ar OR cp OR re OR ch)
A: "mental health" OR "mental disorder*" OR
   "emotional support" OR "psychological support" OR
   depressi* OR anxiety OR suicid* OR "self-harm" OR
   wellbeing OR "well-being"
B: chatbot* OR "chat bot*" OR "conversational agent*"
   OR "conversational AI" OR "dialogue system*" OR
   "large language model*" OR llm OR llms OR
   "language model*"
C: "on-device" OR "edge computing" OR "edge AI" OR
   "edge intelligence" OR "edge device*" OR
   "federated learning" OR "privacy-preserving" OR
   privacy OR "data protection" OR
   "small language model*" OR quantization OR
   quantisation OR "knowledge distillation" OR
   "model compression"
```

With block A searched in title, abstract and keywords: 214 records.

## Web of Science Core Collection, 9 December 2026: 71 records, 69 after the filters on document type and language

Same three blocks: A in TI, AK or KP; B and C in TS; `PY=(2020-2024)`. With block A in TS: 118 records.

## Screening

| | Scopus | Web of Science |
|---|---|---|
| Records | 154 | 69 |
| Already in the Scopus export | - | 55 |
| Screened | 154 | 14 |
| Excluded E1 (other domain) | 34 | 4 |
| Excluded E2 (AI is not a main topic) | 7 | 0 |
| Excluded E3 (editorial) | 1 | 0 |
| Excluded E4 (published after 2024) | 0 | 4 |
| Kept | 112 | 6 |

Corpus: 118 documents. The decision for every record is in `screening_scopus.csv` and `screening_wos.csv`.
