# Human–AI Text Perception | Research Toolkit

**Проект РНФ № 25-28-03166 · Научные результаты первого года (2026)**

[English version ↓](#english-version)

## О проекте

Исследование восприятия естественных и сгенерированных текстов на русском языке. Проект объединяет компьютерную лингвистику, психолингвистические эксперименты и математическое моделирование, раскрывая взаимосвязи между фактическим происхождением текста, его семантической организацией, воспринимаемым авторством и читательскими оценками.

**Научное портфолио 2026 | Результаты · Визуализации · Экспериментальные протоколы · Опросники · Анализ в R**

![Масштаб и архитектура исследования](figures/01_research_overview.png)

## Основные научные достижения

- Разработан подход Semantic Domain Profiling — интерпретируемое семантическое профилирование текстов по 46 когнитивно мотивированным признакам. Дополнительно использованы 12 стилометрических показателей.
- Проведены экспертное исследование и два массовых психолингвистических эксперимента (275 и 303 участника; всего 4843 профиля «респондент × текст» в массовых исследованиях).
- Построены три модели детекции происхождения текста: ROC-AUC 0,832–0,878 при вложенной перекрёстной валидации на корпусе из 28 текстов.
- Развита концепция воспринимаемого авторского присутствия, построены три модели читательских суждений об авторстве, доверии и готовности прислушиваться; выявлены объективные лингвистические корреляты восприятия.
- Получены результаты экспериментального сравнения противоположных обозначений авторства и двух условий машинной генерации — BASIC и AUTHOR.

## Визуализация научных результатов

| Направление | Рисунок |
|---|---|
| Семантические изменения при машинной генерации и обратном переводе | [02](figures/02_semantic_drift.png) |
| Автоматическая и субъективная детекция происхождения текста | [03](figures/03_origin_and_detection.png) |
| Воспринимаемое авторское присутствие и доверие | [04](figures/04_authorial_presence_and_trust.png) |
| Лингвистические корреляты читательского восприятия | [05](figures/05_linguistic_correlates.png) |
| Восприятие текстов при противоположной маркировке авторства | [06](figures/06_authorship_labels.png) |
| Влияние авторского профиля в промпте | [07](figures/07_author_prompt.png) |

## Научно-методологический инструментарий

- [Иллюстрированное приложение к отчёту РНФ (PDF)](RNF_2026_visual_appendix.pdf).
- `figures/` — научные визуализации в форматах PNG и SVG.
- `aggregate_data/` — агрегированные данные, лежащие в основе визуализаций, и научные таблицы.
- Психолингвистический инструментарий: [исследование A](questionnaires/study_A_RU.md) и [исследование B](questionnaires/study_B_RU.md) (основные блоки анкет без текстовых стимулов).
- Протоколы генерации: [экспертные тексты](protocols/expert_text_generation_RU.md) и [BASIC / AUTHOR](protocols/author_prompt_RU.md).
- [Аналитические скрипты R](analysis_R/README.md) — четыре скрипта итогового анализа ноябрьского эксперимента.
- [Отчёты статистического анализа](aggregate_data/analysis_reports_B/) — детекция, маркировка, промпты и лингвистические характеристики.
- [Спецификация семантических доменов](https://github.com/Litvinova1984/ICRES2024) — опубликованный ресурс, использованный в исследовании Springer.

## Публикации и информация о проекте

- [Карточка проекта РНФ № 25-28-03166](https://rscf.ru/project/25-28-03166/).
- Litvinova & Dekhnich (2026). *When Human Writing Looks Artificial: Perceived AI-Likeness as a Property of Text*. [DOI](https://doi.org/10.18413/2313-8912-2026-12-3-0-1).
- Litvinova, Dekhnich, Molchanova & Seredin. *Semantic Drift Under LLM Mediation: A Semantic Domain Profiling Analysis of Back-Translation and Human–AI Image Descriptions*. Springer CCIS 3140, 2027 (авторская корректура). [DOI](https://doi.org/10.1007/978-3-032-46096-7_9).

## Состав и использование материалов

В репозитории представлены результаты первого года проекта и разработанный исследовательский инструментарий: агрегированные данные, визуализации и избранные оригинальные скрипты R. Закрытые входные данные, необходимые для полного воспроизведения расчётов, персональные данные, индивидуальные психологические профили, сторонние текстовые стимулы, ответы на контрольные вопросы, авторская корректура Springer и дополнительные разведочные расчёты не включены. Открытое размещение материалов готовящейся статьи осуществляется с учётом согласия авторов и правил журнала. Лицензия на код и данные без согласования не назначена.

---

## English version

[Русская версия ↑](#о-проекте)

**Russian Science Foundation project 25-28-03166 · Year 1 (2026)**

An interpretable research programme connecting linguistic origin, semantic structure, perceived authorship and reader evaluation of Russian-language texts.

**2026 research portfolio | Visual results · Experimental methods · Questionnaires · R analysis**

## Research highlights

- Semantic Domain Profiling: 46 cognitively motivated semantic features and 12 stylometric measures.
- Expert evaluation and two psycholinguistic studies: 275 and 303 analyzed questionnaires in the mass studies, 4,843 participant–text profiles in total.
- Three origin classifiers: nested leave-one-text-out ROC-AUC 0.832–0.878 on the 28-text expert corpus.
- Perceived authorial presence, trust and AI attribution: three reader-judgment models and cross-text linguistic correlates.
- Opposite authorship labels and BASIC / AUTHOR prompt comparisons.

## Visual results

| Topic | Figure |
|---|---|
| Semantic drift | [02](figures/02_semantic_drift.png) |
| Origin classification & reader detection | [03](figures/03_origin_and_detection.png) |
| Authorial presence & trust | [04](figures/04_authorial_presence_and_trust.png) |
| Linguistic correlates | [05](figures/05_linguistic_correlates.png) |
| Authorship labels | [06](figures/06_authorship_labels.png) |
| Author prompt | [07](figures/07_author_prompt.png) |

## Materials

- [Visual appendix (Russian)](RNF_2026_visual_appendix.pdf)
- `figures/`: print-quality PNG and editable SVG, in Russian with international feature names.
- `aggregate_data/`: aggregate values used in visualizations and supporting tables.
- Questionnaires: [Study A](questionnaires/study_A_RU.md) and [Study B](questionnaires/study_B_RU.md) (Russian, stimulus-free core blocks).
- Generation protocols: [expert texts](protocols/expert_text_generation_RU.md) and [BASIC / AUTHOR](protocols/author_prompt_RU.md).
- [R analysis scripts](analysis_R/README.md): four scripts from the final November analysis.
- [Aggregate analysis reports](aggregate_data/analysis_reports_B/): detection, labels, prompt effects and linguistic characteristics.
- [Semantic-domain definitions](https://github.com/Litvinova1984/ICRES2024): published resource cited in the Springer chapter.

## Publications and project

- [RSF project 25-28-03166](https://rscf.ru/project/25-28-03166/)
- Litvinova & Dekhnich (2026). *When Human Writing Looks Artificial: Perceived AI-Likeness as a Property of Text*. [DOI](https://doi.org/10.18413/2313-8912-2026-12-3-0-1)
- Litvinova, Dekhnich, Molchanova & Seredin. *Semantic Drift Under LLM Mediation: A Semantic Domain Profiling Analysis of Back-Translation and Human–AI Image Descriptions*. Springer CCIS 3140, 2027 (author proof). [DOI](https://doi.org/10.1007/978-3-032-46096-7_9)

## Scope and responsible reuse

This year-one portfolio presents documented results and the associated research instruments. The figures reproduce approved numerical results; no new statistical analysis was performed for this collection. The package includes selected original R scripts and aggregate reports, not the restricted inputs required for complete computational replication. Raw survey responses, contact data, individual psychological profiles, third-party stimulus texts, attention-check answers and the unpublished Springer proof are excluded. The exploratory post-report classifier-transfer analyses are also excluded. Release of figures and results from the manuscript in preparation is subject to author approval and the applicable journal policy. No open-source or data license has been assigned without authorization.
