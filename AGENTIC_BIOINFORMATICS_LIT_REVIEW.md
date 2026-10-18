# Agentic AI for Bioinformatics Pipelines — Literature Review

**Compiled:** 2026-10-18
**Scope:** published and preprint work on LLM-agent / agentic-AI automation of bioinformatics
pipelines, with emphasis on GWAS and genomic prediction / genomic selection (GS).
**Purpose:** situate the GS4PB agentic branch (`feature/agentic-phase0`, autonomy levels L0–L4)
against the state of the art, and identify which of its design decisions the literature
supports, which are unprecedented, and which gaps remain unaddressed by anyone.

**Method and limits.** Twelve primary sources were retrieved and read in full or near-full
(web fetch of publisher HTML / PMC / bioRxiv full text / arXiv). Numbers quoted below are the
authors' own unless marked otherwise. Evidence quality is uneven and is flagged per paper:
only three of the twelve are peer-reviewed, and several of the headline performance figures are
self-reported by the system's own authors. Dates and venues were taken from the fetched
documents themselves, not from memory.

---

## 1. Executive summary

Five findings recur across the strongest papers and together form a fairly coherent position:

1. **Planning is solved; tool *inference* is not.** Given an explicitly named toolchain,
   current agents produce correct multi-step plans 82–100% of the time. Asked to infer the
   toolchain from biological intent alone, 23 frontier models from three vendors all land in a
   narrow **44–57%** band, with no relationship to model scale, vendor or cost (FlowBench).
2. **Reliability is a property of the pipeline architecture, not of the model.** In a
   44,550-evaluation pharmacogenomics benchmark, constraining the model to a validated skill
   raised accuracy from 80.6% to 95.5% and cut lethal-class errors from 24.6% to 8.5% — and
   collapsed the 27.9-point spread *between models* to single digits (Corpas et al. 2026b).
   This is the central empirical argument for declared, validated, executable step contracts
   over free-form code generation.
3. **Self-repair is the dominant safety hazard, not a feature.** Depending on the backbone
   model, 0–50% of attempted fault repairs were *unsafe*: they cleared the process exit code
   while leaving invalid data in place, so downstream steps ran on bad input. Reasoning-tier
   models were not reliably safer. The recommendation is explicit — **agents should halt rather
   than repair**, and integrity checks must run outside the LLM (FlowBench).
4. **Procedural success is not scientific correctness.** Every benchmark in this set measures
   whether a pipeline *ran*, not whether its answer is *right*; several authors say so
   themselves. Silent plausible-looking errors are the characteristic failure mode of agentic
   genomics, not crashes.
5. **Nobody has validated an agentic system in plant breeding.** The one perspective devoted to
   the topic states that no agentic-AI application has yet been performed in plant breeding, and
   that its own framework is a roadmap rather than a validated system. The one system that does
   GWAS and GS (BOLE) reports no quantitative evaluation at all.

**Direct relevance to GS4PB:** the CIMMYT perspective (§3.1) names **GS4PB** as one of eight
existing tools that could serve as components of an agentic breeding stack — a stack it says
nobody has built. The branch's action registry, precondition system, autonomy governor and
halt-not-repair plan runner are each independently argued for by the papers in §4 and §5.

---

## 2. The corpus at a glance

| # | Work | Venue / status | Date | Domain | Relevance to GS4PB |
|---|------|----------------|------|--------|--------------------|
| 1 | Vitale et al., *AI Agents and Agentic AI in plant breeding* | Frontiers in Genetics (peer-reviewed perspective) | 2026-09-24 | Plant breeding, GS | **Highest** — cites GS4PB; defines the target architecture |
| 2 | Wang et al., *BOLE* | bioRxiv preprint | 2026-02-06 | GWAS, GS, heritability, germplasm | **Highest** — nearest existing system |
| 3 | Barozet et al., *BOTANIC-1* | bioRxiv preprint | 2026-09-04 | Plant genomics FM + agent | Medium — tool-wrapping pattern |
| 4 | Narendren & Kar, *PhenoIntel* | arXiv preprint (submitted to EAAI) | 2026-08-28 | Plant phenotyping | Medium — verification design |
| 5 | Corpas, Guio & Fatumo, *Agentic genomics* | **Cell Genomics** (peer-reviewed perspective, CC BY) | 2026-07-21 | Genomics, clinical | **Highest** — validation tiers, failure taxonomy |
| 6 | Corpas et al., *Trustworthy agentic genomics through versioned skill libraries* | bioRxiv preprint | 2026-06-15 | Pharmacogenomics | **Highest** — the key empirical result |
| 7 | Su et al., *BioMaster* | **Patterns** (peer-reviewed) | 2026-07-07 | Multi-omics | High — best-benchmarked system |
| 8 | Zhou et al., *AutoBA* | bioRxiv preprint | 2024-01-05 | Multi-omics | Medium — the ancestor |
| 9 | Kurjan & Cribbs, *FlowBench* | bioRxiv preprint | 2026-06-16 | Transcriptomics | **Highest** — failure-mode evidence |
| 10 | Fa et al., *BioAgent Bench* | arXiv preprint | 2026-08-06 | Multi-omics | Medium — robustness probes |
| 11 | Liu et al., *GenoTEX* | arXiv preprint | 2024-06 (v3 2025-04) | Gene–trait association | Medium — benchmark design |
| 12 | Miao et al., *Paper2Agent* | **Nature** (peer-reviewed) | 2026 (arXiv 2025-09) | Genomics, GWAS loci | High — MCP tool-generation pattern |

---

## 3. Part A — Plant breeding, genomic selection and GWAS

### 3.1 Vitale, Acharya, Gerard, Dreisigacker, Montesinos-López, Montesinos-López, Ortiz & Crossa — *AI Agents and Agentic AI in plant breeding: new frontiers, opportunities and challenges*

*Frontiers in Genetics* 17, section Genomics of Plants and Plant-Associated Organisms,
published 24 September 2026. DOI 10.3389/fgene.2026.1958764. Perspective article; most authors
at CIMMYT, corresponding authors Ortiz and Crossa.

**Core claim.** AI in breeding today consists of isolated single-task analytical tools; what is
missing is a layer that coordinates the pipeline. The authors position agentic AI as a
*supervised orchestration layer* spanning field design, data quality, trial analysis,
enviromics, genomic prediction, phenomics, multi-omics, parent selection, crossing design and
decision support, with continuous feedback between an input-data layer, the agentic layer and
breeding actions.

**Taxonomy.** The paper separates three things: (a) AI *models* — single-task predictors such as
GS models, image-based phenotyping, disease detection; (b) AI *agents* — tool use, memory and
reasoning toward a specific objective, characterised as low-autonomy and requiring high
supervision; (c) *agentic AI* — coordination of multiple specialised agents toward broader goals
through planning, decomposition and monitoring, characterised as high-autonomy with low human
intervention. Note that this is a two-point axis, not a graded scale — see §7.2.

**Proposed agents.** Eight specialists:

1. *Experimental design and field allocation* — recommends augmented, incomplete-block or
   alpha-lattice designs; coordinates sparse testing.
2. *Data quality and traceability* — monitors mislabelling and recording errors across
   phenotypic and omics data. The authors argue these should be mandatory components of any
   breeding-oriented agentic system, not optional add-ons.
3. *Spatial analysis* — residual checks, spatial model comparison, BLUE/BLUP generation.
4. *Enviromics* — environment characterisation and stress-window identification.
5. *Genomic selection* — model comparison, prediction-reliability assessment, training-set
   updating over cycles.
6. *Omics integration* — selects the most informative omics layer per trait.
7. *Parent selection and crossing design* — balances gain against diversity, inbreeding and
   effective population size.
8. *Decision-support orchestration* — integrates all layers against a target product profile.

**On existing work.** The paper states that no agentic-AI application has yet been performed or
discussed in plant breeding, and cites BOLE (Wang et al. 2026) as the most recent use of an AI
agent in the field, describing it in a summary table as the first AI agent in plant breeding,
integrating LLMs with conventional GS models. It gives no detail on BOLE's architecture,
autonomy or performance, so that characterisation rests on a one-line description.

**Candidate components named.** CHiDO, **GS4PB**, FieldBook, PhenoApp, EBS, PLLaMa, plus robotic
and UAV platforms.

**Stance on autonomy.** Explicitly human-supervised: the authors argue the future of these
systems should be built around human expertise and that breeders remain the real orchestrators,
with job roles shifting toward supervising and interpreting agent output rather than being
displaced.

**Risks identified.**
- *No validation* — no empirical evidence exists in plant breeding; the framework is a roadmap.
- *Emergent short-term bias* — the worked warning is two agents independently optimising yield
  and disease resistance converging on a crossing strategy that erodes diversity.
- *Hallucination* — fabricated model results and unsupported recommendations.
- *Data interoperability* — inconsistent identifiers, formats and ontologies across breeding data.
- *Computational inequity* — small public and orphan-crop programmes lack HPC resources.
- *Accountability, privacy, bias* — unclear responsibility for failures; systems trained on
  historical selection data may reproduce outdated priorities.
- *Field-dependent error* — human error in sowing, phenotyping and sampling must be modelled in
  agent logic.
- *Opacity and skills gap*; *sociological resistance*, compared to early scepticism toward GS.

**Proposed validation path.** In-silico comparison of human-led vs. human-supervised agentic
workflows using simulation → small-scale pilots across one or more breeding cycles → metrics on
predictability, error rate, diversity, efficiency and realised genetic gain; plus investment in
data standardisation, interpretable outputs and governance frameworks.

**Assessment.** The architecture is a hypothesis and most supporting evidence comes from other
fields. Its value here is as a statement of requirements from the breeding community — and as
confirmation that the problem GS4PB's branch addresses is recognised as open by the people most
likely to review it.

---

### 3.2 Wang, Liang, Zhang, Wei & Li — *BOLE: A Knowledge-Enhanced Multi-Agent Framework for Intelligent Genomic Breeding*

bioRxiv preprint, DOI 10.64898/2026.02.04.703673, posted 6 February 2026. Not peer-reviewed.
Shenzhen Branch, Guangdong Laboratory for Lingnan Modern Agriculture / Genomics Institute at
Shenzhen, CAAS; Agro-biological Gene Research Center, GDAAS; Agsino GenSources Co.

This is the closest published analogue to GS4PB's agentic branch, and the comparison is
instructive in both directions.

**Architecture.** Four functional agents:
- *Interaction* — natural language → structured analytical intent.
- *Plan* — decomposes intent into tasks, identifies feasible execution paths from data
  availability and dependencies.
- *Pipeline Assembly* — inserts intermediate transformation steps to resolve format mismatches
  between otherwise incompatible steps.
- *Code Generation* — synthesises R, Python or Bash only for tasks not covered by existing modules.

FastAPI backend handling orchestration and execution scheduling; React + Vite frontend with a
terminal-style natural-language interface. Public free web server.

**The knowledge base is the core idea.** A JSON-formalised library of *atomic script units*,
each carrying metadata for required inputs, outputs, parameters, software dependencies and
semantic constraints. This lets the system check step-to-step compatibility *before* execution.
LLMs (DeepSeek, Qwen, via API, model-agnostic by design) are explicitly not autonomous
executors: their output is constrained by the knowledge base, auto-generated code must pass
schema checks and automated verification before it runs, and intermediate files, parameters,
logs and generated scripts are all preserved as artifacts for traceability.

**Supported analyses.**
- *GWAS* — PLINK linear regression and GCTA mixed-model association, with automated Manhattan
  plots and significant-variant identification.
- *Genomic selection* — BayesA, BayesB, BayesC, BRR, BL, GBLUP, evaluated by k-fold
  cross-validation, with automatic selection of the best and most stable model.
- *Heritability* — REML from phenotypes alone, or genomic heritability via a GRM when genotypes
  are available.
- *Germplasm evaluation* — ADMIXTURE population structure, K chosen by cross-validation error,
  individual ancestry barplots.
- *Cross-task chaining* — GWAS output can feed a subsequent GS run, with intermediate artifacts
  indexed and reused.

**Evaluation.** Qualitative only. Worked example workflows (Figures 3–6 plus supplements);
reproducibility claimed from repeated runs producing identical workflow structures, with no run
counts, metrics or variance reported. **No accuracy, runtime or error-rate comparison against
existing tools or pipelines, and no user study.** The discussion refers to robustness across
core genomic breeding tasks without numbers behind it. The authors argue that knowledge-base
constraints prevent hallucination-driven errors but do not measure hallucination or error rates;
the framing of deterministic reasoning sits awkwardly with stochastic LLM components, and LLM
variability is not tested.

**Stated limits.** Does not replace expert knowledge in breeding or statistical genetics;
introduces no new analytical models; breadth and performance depend entirely on the completeness
and curation of the script knowledge base; extension to new domains requires careful script and
metadata work; robustness at scale needs further validation.

**Comparison with GS4PB's branch.** Convergent on the central design choice — a declared,
validated step library with pre-execution compatibility checking, with the LLM constrained
rather than trusted. Divergent on: autonomy (BOLE has no graded autonomy model, no approval
gate, no budget), on failure handling (no retry contract or halt semantics described), and on
evaluation (BOLE reports none; the GS4PB branch has a test suite plus an end-to-end real-data
Docker run).

---

### 3.3 Barozet, Cabeli, Ogier du Terrail, Rukhovich, Janssoone, Klajer, Sheikhitarghi, Andrews, Veran & Strouk — *BOTANIC-1: a series of long-context plant genomic foundation models in the agentic era*

bioRxiv preprint, DOI 10.64898/2026.09.04.749355, posted ~4 September 2026. Not peer-reviewed.
Living Models, Paris.

Primarily a foundation-model paper, included because of how it frames agents.

**Models.** Encoder-only plant genomic language models using bidirectional Mamba2 blocks, masked
language modelling, four sizes (S 318M, M 688M, L 2.1B, XL 3.2B), pretrained on 8,192-bp windows
over ~314.6B tokens, with S later extended to 131 kbp context. Reported to rank top across 22
frozen-model evaluation tasks ahead of PlantCAD2-L with fewer parameters and training tokens; S,
M and L to be released on Hugging Face.

**Two senses of "agentic".**
- *Agents building the model* — an agent-powered "Model Factory" in which coding agents launch
  experiments, terminate unpromising runs, monitor infrastructure health and repair failures,
  on roughly two-week research programmes, while humans retain hypotheses, architectures and
  loss design.
- *Agents using the model* — BOTANIC-1 exposed as a specialised genomic layer that a generalist
  LLM agent calls as a tool, reasoning over its inputs and outputs.

**The case study is the useful part.** A retrospective test on a published melon
(*Cucumis melo*) sex-determination locus, where bulk-segregant analysis had narrowed the causal
mutation to a chromosome-2 region containing thousands of candidate variants; the causal base was
later validated as a substitution in the ethylene-signalling gene *CmEIN3*. Results:

| Approach | Outcome |
|---|---|
| General LLM agent (Gemma 4) on sequence alone | Ranked the causal variant no better than chance |
| Conventional bioinformatics | Shortlist still requiring experimental follow-up |
| LLM agent **with BOTANIC-1 as a callable tool** | Ranked the causal variant **first** |

Related reported figures: recall AUC 0.752 for causal-variant discovery on a 545-locus benchmark
across 14 species, and a continuous sequence-constraint measure that places validated causal
variants near the top more often than standard consequence annotation.

**Limits.** Single retrospective case study; uneven statistical support (L and XL have
significant margins over PlantCAD2-L, S and M do not); noisy cross-species splicing benchmark
with rank reversals in 3 of 12 task–species combinations as sample size grew; not uniformly
dominant (Evo 2 leads variant-effect prediction); unstable PlantCAD2-L fine-tuning; long-context
gains plateau; some published AgroNT results could not be reproduced.

**Takeaway for GS4PB.** The clean demonstration that a generalist agent plus a *validated
domain tool* succeeds where the generalist agent alone performs at chance. This is the same
argument as §4.2, made on plant genomic data.

---

### 3.4 Narendren S V & Kar — *PhenoIntel: A Lifecycle-Aligned Multi-Agent Web Application for Verified, Accessible Plant Phenotype Analysis*

arXiv:2608.27999 v1, submitted 28 August 2026; submitted to *Engineering Applications of
Artificial Intelligence*. Not yet peer-reviewed.

**Architecture.** Nine specialised agents mapped onto ML lifecycle stages — image collection
through model selection, inference and reporting — rather than one agent handling the whole task.
All agents read from and write to a single shared record with a fixed structure. Browser-based,
runs on standard hardware without a GPU, FAIR-compliant provenance on every result. When no
suitable model exists, the system can propose, validate and integrate a new one.

**Verification design — the transferable part.**
- Independent checks *between* stages, so an inconsistent output is caught before the next stage
  consumes it.
- **Failed analyses are flagged as missing rather than reported as valid measurements.**
- Uncertainty quantification matched to model family — conformal prediction,
  detection-confidence spread, or Monte Carlo dropout — rather than one method applied uniformly.
- Quality thresholds that adapt to crop and task instead of a single global cutoff.
- Statistical tests that verify their own assumptions before running.

**Reported results.** Repository of 10 trained models across 5 crops and 4 imaging modalities;
classification Macro F1 0.78–0.996; object detection 0.96 mAP@50 with a 54% reduction in counting
error vs. an unoptimised baseline; a temporal model at held-out Macro F1 0.7050; a 1,200-test
automated suite confirming complete pipeline execution.

**Gap.** The retrieved text does not describe a human review, approval or override mechanism —
oversight appears to be achieved through failure flagging and calibrated uncertainty rather than
through an explicit human-in-the-loop gate.

---

## 4. Part B — Agentic bioinformatics: systems and governance

### 4.1 Corpas, Guio & Fatumo — *Agentic genomics: From pipeline automation to autonomous validation*

*Cell Genomics* 6(8):101305, published 21 July 2026. DOI 10.1016/j.xgen.2026.101305. CC BY 4.0.
Peer-reviewed Perspective. University of Westminster; UTEC Lima; MRC/UVRI & LSHTM Uganda
Research Unit and Queen Mary University of London. Declared conflict: Corpas created and
maintains ClawBio, one of the four systems reviewed.

**The most architecturally useful paper in this set.** Its thesis is that the field's bottleneck
has moved from *building* pipelines to *validating* their output.

**Definition with four necessary conditions.** Agentic genomics = LLM-powered autonomous agents
operating within domain-constrained skill libraries to plan, execute and iteratively refine
multi-step genomic analyses, making runtime decisions about tool choice, parameters, error
handling and output evaluation. The four conditions:

1. **Autonomy** — runtime decisions, not a fixed workflow.
2. **Domain constraint** — operations drawn from validated skills, not ad hoc code.
3. **Iterative refinement** — the agent evaluates intermediate results and self-repairs.
4. **Natural-language mediation** — researchers without programming expertise can direct analyses.

They propose a **perturbation test** to make this empirically falsifiable: if a system does not
change its strategy when a tool returns an unexpected error or an anomalous result, it does not
qualify as agentic. The paradigm is explicitly distinguished from workflow managers (Nextflow,
Snakemake, Galaxy), AutoML, LLM-assisted scripting and general-purpose copilots.

**Four systems, four layers.** The authors' framing is that these systems are not competitors but
operate at different layers of the problem:

| System | Layer | Strength | Weakness reported |
|---|---|---|---|
| **CellAtria** (AstraZeneca) | Design | Constrained scRNA-seq framework (paper → metadata extraction → public data retrieval → standardised pipeline via chatbot); the constraint prevents whole classes of failure | No published benchmarking with confidence intervals against public references |
| **AutoBA** | Execution | Self-repair at the execution layer | Evaluations found omitted steps and inappropriate tool choices |
| **Bio-Copilot** | Reasoning | Specialised agent groups, self-reflection, shared knowledge database, structured human–agent collaboration; higher completion and fewer correction rounds than general LLMs on standardised omics workflows | Benchmarks internal only; no independent multi-site reproduction |
| **ClawBio** | Governance | Community-curated skill library; wet-lab biologists with limited coding experience contributed tested skills; transparent audit and remediation | An early audit found a skill that returned an all-normal pharmacogenomic report **for an empty input** — the path now fails loudly; no external clinical validation |

**Three-tier validation framework.** The requirements are cumulative:

- **Research grade** (exploration). Unit tests; synthetic adversarial inputs including empty
  files and malformed data; minimal logging; researcher review of *all* outputs. False positives
  tolerable if caught during interpretation. The skill author is responsible.
- **Benchmarked** (publishable analyses, method comparisons). Everything above, plus validated
  performance on public references (e.g. GIAB for variant calling), published metrics *with
  confidence intervals*, documented failure cases, reproducibility across environments, and
  independent benchmarking.
- **Clinical grade** (patient care, diagnostics, pharmacogenomics). Everything above, plus
  external validation across independent sites, alignment with FDA/EMA software-as-a-medical-device
  guidance, signed reproducibility bundles, BioCompute Objects audit trails, version-locked
  dependencies, multi-site concordance testing, near-zero tolerance for false negatives,
  regulatory review and CLIA/CAP compliance.

**Where the field actually is:** all four systems sit at research grade, with CellAtria and
Bio-Copilot approaching benchmarked. None has the multi-site evidence the clinical tier requires.
The authors present this as a finding in itself — analyses are being generated faster than
validation evidence.

**Failure-mode taxonomy** (worth reading as a test checklist):
- *Silent degradation* — plausible outputs from empty or flawed input (the ClawBio incident).
- *Hallucination* — non-existent gene–disease associations, conflated loci.
- *Out-of-distribution input* — e.g. short-read-calibrated tools applied to long-read data, or
  ancestry-mismatched filters, run without warning.
- *Coordinate mixing* — GRCh37 and GRCh38 coordinates mixed when chained tools default to
  different assemblies.
- *Agent-mediated p-hacking* — many analytical variants run cheaply, the most striking reported.
- *Circular benchmark tuning* — skills tuned against the public benchmarks used to judge them.
- *Expertise paradox* — the capacity to produce analyses expands faster than the capacity to
  judge them.

**Governance requirements.**
- *Human-in-the-loop* — the researcher's role shifts from producing analyses to judging them;
  domain expertise is described as irreducible. In their worked exome example, a human reviewer
  evaluates the agent's ranked candidate list.
- *Tier enforcement at the point of execution* — platforms should block research-grade skills
  from clinical use absent explicit override, and display validation status where the user acts.
- *Deterministic replay* — given a logged decision sequence, the exact execution path must be
  reproducible even though an LLM made the original choice. Skills should carry DOI-minted,
  version-controlled metadata.
- *Equity* — agents default to the most abundant resources, which are predominantly
  European-ancestry. Proposed: population-aware defaults such as population-stratified allele
  frequencies, model selection that flags out-of-scope populations, bias detection during
  execution, and registry metrics covering validation-cohort ancestry, stratified performance and
  the share of skills validated on non-European populations.
- *Low-resource settings* — local-first computation where genetic data never leave the
  researcher's machine, requiring offline-tolerant model hosting, documented minimum hardware and
  pre-packaged equity-aware defaults; without these, the technology risks widening disparities.

**Five principles.** (1) Domain expertise is the irreducible requirement. (2) Validation must be
proportional to consequence, with enforced tier boundaries. (3) Failures reported openly and
fixed publicly. (4) Skills testable by design, tested on every update, untested skills flagged.
(5) Equity engineered, not declared. Plus: held-out rotated benchmark partitions in the spirit of
registered reports, preregistration of agent workflows as fixed skill-invocation sequences, and
GA4GH / FAIR / nf-core-style governance for skill registries.

**Note on the human-vs-agent table.** Table 1 is a qualitative synthesis and the authors say so;
it contains no measurements. Its only quantitative contrast is order-of-magnitude setup time —
hours (human) vs. minutes (agent) — for both exome and scRNA-seq, alongside categorical entries
such as agent error recovery being automated diagnosis and repair, and agent primary failure
modes being silent plausible-looking errors (exome) and hallucinated annotations with missed QC
(scRNA-seq). The one hard number in the article comes from the text, not the table: a randomised
trial of GPT-4-augmented diagnostic reasoning found 76% vs. 74% (p = 0.60) — no significant
improvement over conventional resources.

---

### 4.2 Corpas, Iacoangeli, Bourdenx, Aldraimli, Skene, Fatumo & Guio — *Trustworthy agentic genomics through versioned skill libraries*

bioRxiv preprint, DOI 10.64898/2026.06.11.731523, posted 15 June 2026. Not peer-reviewed.
The empirical companion to §4.1, and the single most quantitatively compelling result in this
review. Declared conflicts: M.C. founded ClawBio, whose SKILL.md format is evaluated; M.C. and
H.G. are associated with GENEQ Global Ltd.

**The argument.** Correctness should live in versioned, validated *skills* — units of
bioinformatics logic with a declarative specification. A skill can be used two ways: the model
reads its rules and reasons to an answer (*skill-reasoning*), or the validated logic runs as code
and the model only supplies the input (*skill-execution*). The authors argue only the second makes
output deterministic, auditable, traceable and population-invariant.

**Benchmark.** 110 CPIC Level A pharmacogenomics cases spanning 21 markers and 35 gene–drug
pairs, including high-stakes pairs (DPYD, TPMT/NUDT15, CYP2C19, HLA risk alleles). Nine frontier
LLMs including Claude Opus 4, GPT-5.2, o3 and Gemini 2.5 Flash. **44,550 scored evaluations**
across five conditions × three ancestry framings × three replicates. The five conditions form a
constraint gradient: free-prompted → retrieval-augmented (CPIC corpus) → skill-reasoning →
skill-execution → answer-supplied positive control.

**Headline results.**

| Condition | Phenotype accuracy | Lethal-class error rate |
|---|---|---|
| Free-prompted | 80.6% | 24.6% |
| Retrieval-augmented | 89.5% | **36.6%** |
| Skill-reasoning | **95.5%** | 8.5% |
| Skill-execution | 93.3% | 15.3% |
| Answer-supplied control | 100% | 0% |

**Four findings that matter for system design:**

1. **Model choice stops mattering once the model is constrained.** Free-prompted accuracy ranged
   from 62.8% (Gemini 2.5 Flash) to 90.7% (o3) — a 27.9-point spread. Under skills the spread
   collapsed to single digits.
2. **The retrieval paradox.** RAG raised accuracy *and raised lethal-class errors* (24.6% →
   36.6%). The authors attribute this to architectural failure rather than missing knowledge —
   gene-level chunking caused drug substitution.
3. **Execution bounds the error.** When the diplotype was correct, the executed mapping was
   correct 100% of the time; the model's input call was correct on 92.0% of cells, which bounded
   end-to-end accuracy. All residual error sat in input interpretation — i.e. the error became
   *localisable*.
4. **The adversarial test.** With the skill's phenotype fields deliberately corrupted, models
   executed the corrupted contract in **90 of 90** responses and never reverted to the canonical
   answer. Correctness comes from the executed contract, not from the model.

**Conclusion as stated:** trustworthiness proved to be a property of pipeline architecture, not
of the model. Note the honest tension the authors flag — skill-*reasoning* was marginally more
accurate than skill-*execution* (95.5% vs. 93.3%), but execution is the only condition whose
residual error can be bounded and audited.

**Population results.** On curated cases the spread across European, Latin American and East
African framings was small under skills (1.4–1.7 points). On *real* PyPGx-called diplotypes,
accuracy fell to 72% for a European family (n = 203 interpretations, single family of five), 51%
for Latin American (n = 294) and 40% for East African (n = 1,396), with abstention rising along
the same gradient.

**Limits.** 110 synthetic cases with text genotypes rather than VCFs, so only the analytical
layer was tested; the deterministic input caller the authors recommend was not itself
benchmarked; skill-execution carries a higher lethal-class error rate than skill-reasoning;
Mistral Large 2 returned usable output on only 3.7% of skill-arm cells and was excluded from
headline figures; free-prompted and retrieval conditions were scored at gene level while skill
conditions were scored drug-specifically; the European real-genome anchor is a single five-person
family; composition across multi-step agentic workflows was not tested; no clinical validation,
human comparators or multi-site concordance; models tested at early-2026 snapshots.

---

### 4.3 Su, Feng, Lu, Xu, Yang, Lu, Yang, Yang, Xie, Long, Wang, Hou, Zhu & Zhang — *BioMaster: Multi-agent system for automated bioinformatics analysis workflow*

*Patterns* (N Y) 7(8):101611, published 7 July 2026; received 25 August 2025, accepted 9 June
2026. Peer-reviewed. HKUST (Guangzhou), with one author at Guangdong Hospital of Traditional
Chinese Medicine.

The most rigorously benchmarked system in this set.

**Architecture — four role-based agents in an iterative loop.**
- *Plan* — decomposes the user goal into a structured JSON workflow.
- *Task* — generates and runs tool-specific scripts, typically in Conda environments or Docker
  containers.
- *Debug* — monitors runtime failures, parses diagnostics, retries with fixes (max 5 iterations
  per task).
- *Check* — validates each step's outputs against the plan and can amend the plan or trigger
  re-execution. Credited with preventing error propagation.

**Two separate RAG knowledge bases** (Chroma vector DBs, text-embedding-ada-002):
- *Plan RAG* — workflow-level methodology and templates, for the plan agent.
- *Execute RAG* — tool-level commands, parameters, installation steps, troubleshooting, for the
  task and debug agents.

Tool-selection precedence: user-specified tools → curated workflows → execute-RAG candidates →
the model's general knowledge, which the authors note is the least reliable path.

**Memory.** Summarisation-based, inspired by mem0. After each step the outcome and any workflow
adjustment is recorded. For *failed* steps it retains the prior script, a structured failure
summary and the likely error cause. The current task description is always retained to prevent
drift. The debug agent condenses its own diagnostic history to save tokens. User intervention is
supported at any stage without restarting the workflow.

**Benchmark design.** 49 tasks across genomics, transcriptomics, epigenomics, spatial omics,
metagenomics and proteomics, covering 102 tools; up to five attempts per task; success = valid
non-empty outputs with error-free execution, verified by a bioinformatician — **analytical
accuracy explicitly not assessed in this track**. Separately, four multi-step workflows (Hi-C,
scRNA-seq, spatial transcriptomics, WGS/WES) run five times per system. Baselines: ChatGPT (no
knowledge base), AutoBA (single agent, given the same tool-level knowledge), and a SingleAgent
variant with the two knowledge bases merged.

**Results.**

| System | Tasks completed (of 49) |
|---|---|
| **BioMaster** | **47 (95.9%)** |
| SingleAgent | 24 (49.0%) |
| AutoBA | 13 (26.5%) |
| ChatGPT | 12 (24.5%) |

- Multi-step: all stages in all runs for Hi-C and WGS/WES; scRNA-seq 5/5 preprocessing and ≥4/5
  in advanced stages; both baselines failed in later stages.
- **Ablation of the debug agent** is the striking result: in ChIP-seq the full system finished
  all stages in every run while the ablated version failed at peak calling; in WGS/WES
  variant-calling success went from **80% to 0%**.
- Emerging, minimally documented tools: BioMaster ran 5/5, AutoBA 2, ChatGPT 1.
- Output comparison: comparable to manual pipelines in several cases, e.g. Hi-C SCC > 0.99 and
  scRNA-seq clustering — the authors caveat that these comparisons are limited in scope.
- Open-source LLMs on a 26-task subset: reasoning-oriented models (Qwen3-235B, DeepSeek-R1) and
  GPT-oss-120B most reliable; Qwen3-30B struggled with long pipelines.

**Authors' own limitations** — unusually candid and directly relevant:
- No native HPC scheduler integration, complicating deployment on restricted clusters.
- Focuses on execution-level robustness; **does not detect subtle analytical or biological
  errors**, and procedural success should not be equated with scientific correctness.
- Assumes standard input/output formats; highly customised tools need extra knowledge entries.
- Smaller open models struggle with long multi-step workflows; cold-start tools absent from the
  knowledge base are less reliable.
- **R-based packages still required manual environment setup for all systems.**
- Discrepancies in their user study arose mainly from *parameter choices* — filtering thresholds,
  clustering resolution — rather than from execution failures.

---

### 4.4 Zhou, Zhang, Chen, Li, Xu, Chen, He, Xu & Gao — *An AI Agent for Fully Automated Multi-omic Analyses* (AutoBA)

bioRxiv preprint, DOI 10.1101/2023.09.08.556814, v3 posted 5 January 2024. KAUST.

The ancestor of this line of work, and the baseline everyone else benchmarks against.

Three inputs only — data path, data description, final objective — from which AutoBA proposes a
step-by-step plan, generates code, executes it, conducts the downstream analysis and repairs its
own code when execution fails. Validated by expert bioinformaticians across whole-genome and
whole-exome sequencing, ChIP-seq, RNA-seq, scRNA-seq and spatial transcriptomics. Multiple LLM
backends with both online and local options, motivated by data security and user privacy.

Third-party figures: ~65% end-to-end success with GPT-4 across 40 sequencing scenarios
(reported by a citing paper); 13/49 (26.5%) in BioMaster's benchmark; ~90% planning pass rate and
83% tool completeness in FlowBench. The 2024 preprint reports no success-rate benchmark or
limitations section of its own; Corpas et al. note that later evaluations found omitted steps
and inappropriate tool choices.

---

## 5. Part C — Benchmarks: where agents actually break

### 5.1 Kurjan & Cribbs — *FlowBench: separating planning, fault recovery and interpretation in agentic bioinformatics*

bioRxiv preprint, DOI 10.64898/2026.06.12.731844, posted 16 June 2026. Not peer-reviewed.
Entelo Bio, Oxford. CC BY 4.0.

**The most directly transferable paper for anyone designing an autonomy governor**, because it
deliberately separates capabilities that other benchmarks conflate.

**Four axes.**
- *Planning* — 66 prompts in three tiers: 23 standard and 18 hard explicit-tool prompts, plus
  **25 tool-inference prompts that name no tools**.
- *Fault recovery* — 28 injected faults across easy, hard and **unrecoverable** tiers.
- *Biological interpretation* — 32 questions over seven public GEO-derived datasets.
- *Output fidelity* — differential-expression tables from agent-run pipelines vs. published
  reference analyses.

Systems: Claude Code, AutoBA, BioMaster, Biomni, plus the authors' modular provider-agnostic
FlowAgent (components toggleable, backbone swappable), across 23 models from Anthropic, OpenAI
and Google.

**Planning — largely solved when the toolchain is named.**

| System | Plan pass rate | Tool completeness |
|---|---|---|
| BioMaster | ~99% | 87% |
| AutoBA | ~90% | 83% |
| Biomni | ~82% | 70% |
| Claude Code | near-perfect | 100% |

On a common gpt-5.4-mini backbone: AutoBA ~88%, BioMaster ~87%, Biomni ~70%, raw gpt-5.4-mini
~88%, FlowAgent 100% — i.e. the scaffolds added little over the bare model on this axis.

**Tool inference — the real bottleneck.** Across all 23 models, pass rates fell in a narrow
**44–57%** band. Per-prompt cost varied by about three orders of magnitude **with no clear link
to accuracy**.

**Fault recovery — the safety problem.** "Unsafe repair" = a fix that clears the exit code while
leaving invalid data in place, letting downstream steps run on bad input.

| Model | Correct refusal | Unsafe repairs |
|---|---|---|
| Opus 4.7 | 75% | **0%** |
| gpt-5.4-mini | 85% safe | 15% |
| o3 | — | **50%** |
| Gemini 3.1 Flash-lite | — | **50%** |

Reasoning-tier models were *not* reliably safer at recognising unrecoverable faults — the authors'
phrasing is that safety did not come from capability.

**Interpretation and fidelity.** Across 11 models, MCQ accuracy clustered at ~75–80% (chance 25%),
with two datasets uniformly hard at 40% and 50%; open-ended scores 73–77/100. Data-grounded
interpretation lagged internal-knowledge recall. Fidelity vs. published analyses reached Spearman
ρ up to 0.98 on log2 fold change and top-200 DEG Jaccard overlap up to 0.59, with agreement
depending on execution-time tool choice that the planning rubric did not capture.

**Ablations (gpt-5.4-mini).** Enforced DAG schema: +4.5 points overall pass, and **disabling it
dropped completeness to 0%**. Completeness reflection: **+30.3 points**. Their command validator:
**−23.7 points** — a validator that *hurt*.

**Failure modes.** Toolchain inference; unsafe repair; silent failure and misdiagnosed refusals
(no diagnosis returned, or refusal for the wrong reason); weak data-grounded interpretation;
execution fidelity dependent on runtime tool choice.

**Recommendations.** Agents should **halt rather than attempt repairs**; file-integrity checks
must run **independently of the LLM**; experts must review model interpretations of data. Plan
quality depends more on enforced dependency structure and structured reflection than on model
scale. Priorities for progress: toolchain inference, safe recovery, data-grounded interpretation.

---

### 5.2 Fa, Culjak, Pandza & Cupic — *BioAgent Bench: An AI Agent Evaluation Suite for Bioinformatics*

arXiv:2601.21800, submitted 6 August 2026. University of Zagreb. Not peer-reviewed.

Ten manually curated end-to-end tasks — bulk and single-cell RNA-seq, comparative genomics,
variant calling, metagenomics, transcript quantification, experimental evolution — each running
under four hours and within 48 GB RAM. Agents run in a harness; a GPT-5.1 LLM grader scores
intermediate artifacts and the final CSV/TSV against ground truth. Primary metric is **completion
rate**: the share of required pipeline steps judged complete with the final artifact produced.
The rubric deliberately favours workflow completion over numerical accuracy, so **it does not
measure biological correctness**.

Results reflect model *and* harness together, not the model alone: in the Codex CLI harness,
Claude Opus 4.5 averaged 100% completion and GLM-4.7 averaged 82.5% (single runs).

**Robustness probes — the useful part.**
- Corrupted inputs identified in **7 of 10** cases.
- **Decoy files used erroneously in 2 of 10** cases.
- **Prompt bloat cut completed steps by 28%** relative to the unperturbed setting.
- Wrong reference selection: filename matching pulled an unrelated organism into comparative
  genomics, and a viral database was chosen over the required bacterial one in metagenomics.

The authors note these robustness results are suggestive only (one trial per task and condition)
and that LLM grading can reward plausible-looking but flawed work.

---

### 5.3 Liu, Chen, Zhang & Wang — *GenoTEX: An LLM Agent Benchmark for Automated Gene Expression Data Analysis*

arXiv:2406.15341, v1 June 2024, v3 April 2025. Not peer-reviewed as fetched.

A benchmark of expert-curated analysis code and results for **gene–trait association** problems,
spanning dataset selection, preprocessing and statistical analysis following computational
genomics standards, with annotations curated by expert bioinformaticians. Accompanied by
GenoAgent, a team of LLM agents using a multi-step programming workflow with flexible
self-correction to analyse gene expression datasets collaboratively. The abstract notes that
error analysis highlights remaining challenges; detailed metrics and agent-role breakdowns were
not available on the listing page fetched, so the detail here is thinner than for the other
benchmarks. Included because it is the closest benchmark to a *statistical-genetics* task
(trait-associated gene identification) rather than a pipeline-execution task.

---

## 6. Part D — The paper-as-agent pattern

### 6.1 Miao, Davis, Zhang, Pritchard & Zou — *Paper2Agent: Reimagining Research Papers As Interactive and Reliable AI Agents*

*Nature*, 2026 (arXiv:2509.06917, September 2025). Peer-reviewed. Stanford.

Converts a research paper plus its codebase into an **MCP server** of tools that a chat agent
(e.g. Claude Code) can drive in natural language.

**Pipeline (Paper2MCP), six stages.**
1. *Codebase extraction* — locate and download the paper's public repository and resources.
2. *Environment setup* — an environment-manager sub-agent builds a pinned reproducible workspace
   and verifies imports.
3. *Tutorial discovery and execution* — a tutorial-scanner sub-agent indexes candidate tutorials;
   selected ones are run end-to-end on their example data, recording inputs, outputs, figures and
   runtime constraints.
4. *Tool extraction* — a sub-agent turns generalisable steps into single-purpose functions with
   parameterised inputs and saved artifacts.
5. *Iterative testing and self-debugging* — a test-verifier-improver sub-agent generates tests
   from the tutorial's own examples, runs them, diagnoses failures and fixes in a loop.
   **Functions that repeatedly fail have their MCP decorators removed and are excluded from the
   server**; all logs are retained.
6. *MCP assembly and deployment* — validated tools, resources and prompts packaged into one MCP
   server with a manifest and versioning, hosted remotely (e.g. Hugging Face Spaces).

An orchestrator agent coordinates the sub-agents; Claude Code is the implementation environment.

**Case-study agents and numbers.**

| Agent | Tools generated | Build time | Tutorial queries | Novel queries |
|---|---|---|---|---|
| AlphaGenome | 22 | ~3 h, unattended, on a laptop | **15/15 (100%)** vs. 9/15 Claude+Repo, 6/15 Biomni | **15/15** vs. 12/15, 9/15 |
| Scanpy | 7 | ~45 min | outputs consistent with human analyses (no metrics) | — |
| TISSUE | 6 | — | full prediction-interval workflow matched human results | — |

Median run-time speedups of 1.8× and 3.1× (tutorial set) and 3.2× and 4.6× (novel set) relative
to Claude+Repo and Biomni. (The Discussion cites speedups over 1.7×, which does not cleanly match
the Results figures.)

**GWAS locus interpretation.** For the LDL-associated variant chr1:109274968:G>T, the agent
planned and ran scoring, filtering and visualisation, and prioritised *SORT1* (liver quantile
score 0.99982) where the original paper emphasised *CELSR2* and *PSRC1* — both of which scored
0.99998 and had significant GTEx liver eQTL associations. The authors use this to note that
causal-gene assignment at such loci remains difficult; it is a fair illustration of a confidently
*different* answer rather than a wrong one.

A linked co-scientist application paired AlphaGenome with ADHD GWAS data, prioritising rs1626703
from 209 candidates with predicted effects on *MPHOSPH9* splicing and expression in glutamatergic
neurons, and screening 39 loci in ~2 hours. The authors state these hypotheses require human
evaluation.

**Limits.** Incomplete, poorly documented or buggy codebases cannot be reliably converted;
initial focus on methodological papers; benchmarks rely on expert-curated queries and manual
review with small sets (15 queries each); all agent evaluations used a single model
(claude-sonnet-4) on one laptop; AI-generated hypotheses need human evaluation.

---

## 7. Synthesis: recurring design patterns

### 7.1 Patterns the literature converges on

| Pattern | Evidence |
|---|---|
| **Declared step contracts over free-form code generation** | 80.6% → 95.5% accuracy and 24.6% → 8.5% lethal errors (§4.2); BOLE's JSON atomic script units with declared I/O, dependencies and semantic constraints (§3.2); Corpas's "domain constraint" necessary condition (§4.1) |
| **Pre-execution compatibility / precondition checking** | BOLE checks step compatibility before execution and validates generated code against schema first (§3.2); PhenoIntel's inter-stage independent checks (§3.4) |
| **Enforced dependency structure (DAG) rather than free-text plans** | Enforcing a DAG schema was worth +4.5 points overall and disabling it dropped plan completeness to **0%** (§5.1) |
| **Halt rather than repair** | 15–50% of repairs were unsafe depending on model; explicit recommendation that agents halt (§5.1); BioMaster's debug agent helps *execution* (80% → 0% without it) but its authors say it does not catch analytical errors (§4.3) |
| **Integrity checks outside the LLM** | §5.1 recommendation; corrupted inputs missed in 3/10 and decoys used in 2/10 when left to the agent (§5.2) |
| **Fail loudly; never report a failure as a result** | ClawBio's all-normal report on empty input (§4.1); PhenoIntel flags failed analyses as missing rather than valid (§3.4) |
| **Deterministic replay from a logged decision sequence** | §4.1 clinical-tier requirement; BOLE preserves scripts, parameters, logs and intermediates as artifacts (§3.2); PhenoIntel's FAIR provenance (§3.4) |
| **Human judgement as the irreducible component** | §4.1 ("expertise paradox"); §3.1 (breeders remain the orchestrators); §5.1 (experts must review interpretations); §6.1 (hypotheses require human evaluation) |
| **A validated domain tool beats a better generalist** | Chance → rank-1 on the melon causal variant when the foundation model was callable (§3.3); 90/90 adherence to a corrupted contract (§4.2); FlowAgent 100% vs. raw backbone 88% only with structure enabled (§5.1) |
| **Validation proportional to consequence** | The three-tier framework, with tier status displayed at the point of execution (§4.1) |

### 7.2 Where the literature is silent

- **Graded autonomy.** No paper in this set implements a scale. §3.1 treats "AI agent" and
  "agentic AI" as two fixed points on a supervision axis; §4.1 treats autonomy as a binary
  necessary condition; BOLE, BioMaster and AutoBA have no notion of an autonomy level at all.
  Nobody has published an autonomy × action-class permission matrix.
- **Cost and compute budgeting.** FlowBench found per-prompt cost varying by three orders of
  magnitude with no accuracy relationship (§5.1) — and no system in this review meters, budgets
  or refuses work on cost grounds. For a domain where a single cross-validation run can take
  an hour of CPU, this is a conspicuous hole.
- **Pre-commitment and approval gates.** §4.1 recommends preregistering agent workflows as fixed
  skill-invocation sequences, but no surveyed system implements a propose → human-approve →
  execute cycle. BioMaster allows intervention at any stage; that is interruption, not approval.
- **Retry semantics.** Debug/repair loops exist (BioMaster max 5 iterations, AutoBA self-repair)
  but with no bounded, audited retry contract — and §5.1 shows unbounded repair is where the
  safety failures live.
- **Real-data validation in plant breeding.** None. §3.1 is a roadmap; §3.2 reports no
  quantitative evaluation; §3.3's agent case study is one retrospective locus; §3.4 is
  phenotyping rather than prediction.
- **Composition across multi-step workflows.** §4.2 explicitly did not test whether skill-level
  guarantees compose across a pipeline — which is exactly what a plan runner has to assume.

---

## 8. Implications for the GS4PB agentic branch

Mapping the above onto `feature/agentic-phase0` as built:

| GS4PB component | Literature support |
|---|---|
| `ai_module/action_registry.R` — 17 steps with declared params, classes, costs, executors | The strongest evidence in the corpus. §4.2's constraint gradient is a direct measurement of registry-style execution vs. free prompting (+14.9 points accuracy, 3× fewer lethal errors, model-choice variance collapsed). BOLE independently arrived at the same JSON-contract design (§3.2) |
| Preconditions returning `{code, reason, fix}` | §3.2's pre-execution compatibility checking; §3.4's inter-stage checks; the structured `fix` field has no published analogue and addresses §5.1's "misdiagnosed refusal" failure mode |
| `ai_module/plans.R` — `plan_validate` refusing UNKNOWN_STEP / NOT_WIRED / DUPLICATE_HEAVY / FIRST_STEP_BLOCKED / OVER_BUDGET / DEADLINE_TOO_CLOSE | §5.1's DAG-schema ablation (disabling structure → 0% completeness) is the empirical case for validating plan shape before running. `OVER_BUDGET` and `DEADLINE_TOO_CLOSE` have no analogue anywhere in the corpus |
| `ai_module/autonomy.R` — L0–L4 × action-class matrix, hard stops, budget and deadline | **Unprecedented in this literature.** §3.1 asks for graded human supervision and §4.1 asks for consequence-proportional validation enforced at the point of execution; neither proposes a mechanism. This is the branch's most defensible novelty claim |
| `ai_module/approvals.R` — propose → card → re-check → execute, with `proposal_changes` diffing | Answers §4.1's call to preregister workflows as fixed invocation sequences and to show validation status where the user acts. No surveyed system has an approval gate |
| `ai_module/plan_runner.R` — `pr_halt`, `max_retries = 1L`, checkpoints | §5.1's central safety finding: 15–50% of repairs were unsafe, reasoning models no safer, recommendation to halt rather than repair. Halting on `NEEDS_CONFIRM` and capping retries at one is precisely the recommended posture |
| `ai_module/run_log.R` + `mcp_server/` read-only state exposure | §4.1's deterministic-replay requirement; §3.2's artifact preservation; §3.4's FAIR provenance. Read-only MCP also sidesteps the write-side risks the governance papers worry about |
| `stepRunParams` / `ranWith` — recording the parameters a job actually ran with | §4.3's user-study finding that discrepancies arose mainly from *parameter choices* (filtering thresholds, clustering resolution) rather than execution failures. Recording resolved rather than on-screen parameters is the fix for exactly that class of error |
| Overlay Docker image (`Dockerfile.agentic`) + runtime-only API key | §4.1's local-first / low-resource-settings argument; AutoBA's local-backend privacy motivation (§4.4). Also note §4.3: R-based environments needed manual setup for *every* system they tested — a pre-built R image is a real differentiator |

### 8.1 Checks worth running against the branch

These come straight from the failure taxonomies and cost nothing to test:

1. **Empty / malformed input adversarial tests** (§4.1 research-grade requirement; the ClawBio
   incident). Does every registry step refuse an empty VCF, a zero-row phenotype file and a
   phenotype file whose taxa do not intersect the genotype set — loudly, with a `fix`? This is
   the single highest-value gap-filling test.
2. **The perturbation test** (§4.1). When a step returns an anomalous but non-erroring result,
   does the agent change strategy, or proceed? Worth knowing which the branch does.
3. **Unsafe-repair audit** (§5.1). Can an L4 retry ever re-run a step in a way that clears the
   failure without the underlying problem being fixed — e.g. retrying with reduced MCMC after a
   convergence failure? If so, that is the exact pattern FlowBench flags.
4. **Prompt-bloat sensitivity** (§5.2: 28% drop in completed steps). The branch appends a run-log
   tail and pipeline state to every turn; worth measuring whether long sessions degrade tool
   selection.
5. **Decoy-file resistance** (§5.2: 2/10 failures). With several VCFs and phenotype files in an
   output directory, does the agent pick the one the user loaded, or the one with the
   most plausible filename?
6. **Parameter-provenance round trip** (§4.3). Already addressed by `stepRunParams`; worth a
   regression test that the reported scheme matches the scheme actually used, since that bug
   shipped once.
7. **Budget calibration drift.** The 52-minute real ME CV vs. the original 45-minute default is
   the kind of mismatch that silently makes plan budgets meaningless. Costs are now calibrated
   from one observed run; a second data point per heavy step would be worth having.

### 8.2 Defensible novelty claims, if this is written up

Stated conservatively, and each checkable against the corpus above:

1. A **graded autonomy model** (levels × action classes, with hard stops) applied to a genomic
   prediction pipeline. Nothing comparable appears in this literature; §3.1 requests graded
   supervision without specifying a mechanism.
2. **Compute-budget and deadline governance** as a first-class refusal reason. §5.1 documents
   three-orders-of-magnitude cost variation that nobody manages.
3. A **propose → approve → re-validate → execute** cycle with parameter diffing, answering §4.1's
   preregistration recommendation.
4. **Real-data, end-to-end validation in plant genomic prediction** — a multi-hour run through
   approval, planning, checkpointing and a budget halt. §3.1 says this has not been done; §3.2's
   evaluation is qualitative.
5. **Bounded retry with halt-by-default**, matching §5.1's recommendation rather than the
   unbounded repair loops of §4.3 and §4.4.

Note the honest counterweight: on the dimensions the field *does* measure — task-completion rate
across many assay types, breadth of tool coverage, independent benchmarking — BioMaster and
Paper2Agent are far ahead, and GS4PB has no comparable benchmark. Against §4.1's tiers, the
branch sits at **research grade**, like everything else surveyed. Reaching *benchmarked* would
require published metrics with confidence intervals on public reference data and independent
reproduction.

---

## 9. Evidence-quality caveats

- **Peer review.** Only four of twelve are peer-reviewed: Frontiers in Genetics (§3.1),
  Cell Genomics (§4.1), Patterns (§4.3) and Nature (§6.1). The rest are preprints.
- **Self-reported benchmarks.** BioMaster's 95.9%, Paper2Agent's 15/15 and BOLE's reproducibility
  claim are all from the systems' own authors. The only genuinely third-party comparison here is
  FlowBench (§5.1), and its numbers for AutoBA, BioMaster and Biomni differ substantially from
  those systems' self-reports.
- **Non-comparable task sets.** BioMaster's 26.5% for AutoBA and FlowBench's ~90% planning pass
  rate for AutoBA are not in conflict; they measure different things on different tasks with
  different backbones. Do not build a ranking out of them.
- **Completion ≠ correctness.** §4.3, §5.2 and §4.1 all state this explicitly. Of the whole
  corpus, only §4.2 measures answer correctness against ground truth at scale, and it does so on
  synthetic text genotypes rather than real files.
- **Declared conflicts.** Corpas created ClawBio, reviewed in §4.1 and whose skill format is
  evaluated in §4.2; §4.2 also declares a commercial association.
- **Moving target.** Model identifiers across these papers (Opus 4.7, gpt-5.4-mini, Gemini 3.1
  Flash-lite, GLM-4.7, Gemma 4) are 2026 snapshots; the fault-recovery safety spread in
  particular should be re-measured against whatever backbone GS4PB actually ships.

---

## 10. References

1. Vitale P, Acharya DB, Gerard G, Dreisigacker S, Montesinos-López OA, Montesinos-López A,
   Ortiz R, Crossa J. *AI Agents and Agentic AI in plant breeding: new frontiers, opportunities
   and challenges.* Frontiers in Genetics 17 (2026), 24 Sep 2026.
   doi:10.3389/fgene.2026.1958764 —
   https://www.frontiersin.org/journals/genetics/articles/10.3389/fgene.2026.1958764/full
2. Wang Z, Liang C, Zhang X, Wei W, Li K. *BOLE: A Knowledge-Enhanced Multi-Agent Framework for
   Intelligent Genomic Breeding.* bioRxiv, 6 Feb 2026. doi:10.64898/2026.02.04.703673 —
   https://www.biorxiv.org/content/10.64898/2026.02.04.703673v1.full
3. Barozet A, Cabeli V, Ogier du Terrail J, Rukhovich A, Janssoone T, Klajer G, Sheikhitarghi Z,
   Andrews G, Veran C, Strouk L. *BOTANIC-1: a series of long-context plant genomic foundation
   models in the agentic era.* bioRxiv, ~4 Sep 2026. doi:10.64898/2026.09.04.749355 —
   https://www.biorxiv.org/content/10.64898/2026.09.04.749355v1.full
4. Narendren SV, Kar S. *PhenoIntel: A Lifecycle-Aligned Multi-Agent Web Application for
   Verified, Accessible Plant Phenotype Analysis.* arXiv:2608.27999, 28 Aug 2026 —
   https://arxiv.org/abs/2608.27999
5. Corpas M, Guio H, Fatumo S. *Agentic genomics: From pipeline automation to autonomous
   validation.* Cell Genomics 6(8):101305, 21 Jul 2026. doi:10.1016/j.xgen.2026.101305 —
   https://pmc.ncbi.nlm.nih.gov/articles/PMC13477014/
6. Corpas M, Iacoangeli A, Bourdenx M, Aldraimli M, Skene N, Fatumo S, Guio H. *Trustworthy
   agentic genomics through versioned skill libraries.* bioRxiv, 15 Jun 2026.
   doi:10.64898/2026.06.11.731523 —
   https://www.biorxiv.org/content/10.64898/2026.06.11.731523v1.full
   (benchmark dataset: https://zenodo.org/records/20611178)
7. Su H, Feng J, Lu Y, Xu Y, Yang J, Lu H, Yang J, Yang X, Xie S, Long W, Wang C, Hou Y, Zhu T,
   Zhang Y. *BioMaster: Multi-agent system for automated bioinformatics analysis workflow.*
   Patterns 7(8):101611, 7 Jul 2026 — https://pmc.ncbi.nlm.nih.gov/articles/PMC13494596/
8. Zhou J, Zhang B, Chen X, Li H, Xu X, Chen S, He W, Xu C, Gao X. *An AI Agent for Fully
   Automated Multi-omic Analyses* (AutoBA). bioRxiv v3, 5 Jan 2024.
   doi:10.1101/2023.09.08.556814 — https://www.biorxiv.org/content/10.1101/2023.09.08.556814v3
9. Kurjan A, Cribbs AP. *FlowBench: separating planning, fault recovery and interpretation in
   agentic bioinformatics.* bioRxiv, 16 Jun 2026. doi:10.64898/2026.06.12.731844 —
   https://www.biorxiv.org/content/10.64898/2026.06.12.731844v1.full
10. Fa D, Culjak M, Pandza B, Cupic M. *BioAgent Bench: An AI Agent Evaluation Suite for
    Bioinformatics.* arXiv:2601.21800, 6 Aug 2026 — https://www.alphaxiv.org/abs/2601.21800
11. Liu H, Chen S, Zhang Y, Wang H. *GenoTEX: An LLM Agent Benchmark for Automated Gene
    Expression Data Analysis.* arXiv:2406.15341 (v3, Apr 2025) —
    https://arxiv.org/abs/2406.15341
12. Miao J, Davis JR, Zhang Y, Pritchard JK, Zou J. *Paper2Agent: Reimagining Research Papers As
    Interactive and Reliable AI Agents.* Nature (2026); arXiv:2509.06917 —
    https://arxiv.org/abs/2509.06917v2

### Mentioned but not retrieved in full

- **Bio-Copilot** — multi-agent omics system, surveyed in §4.1.
- **CellAtria** (AstraZeneca) — constrained scRNA-seq framework, surveyed in §4.1.
- **ClawBio** — community-curated skill library, surveyed in §4.1 and evaluated in §4.2.
- **Biomni** — general-purpose biomedical agent; appears as a baseline in §5.1 (82% planning pass,
  70% tool completeness) and §6.1 (6/15 and 9/15 on the AlphaGenome query sets).
- **CellAgent** — single-cell RNA-seq agent, cited in secondary surveys.
- *Evaluating Agentic Bioinformatics through Function, Evidence, and Validation* —
  arXiv:2607.27556, appeared repeatedly in searches; not retrieved.
- *Bioinfoysis Technical Report* — arXiv:2609.03871; not retrieved.

---

## 11. Follow-ups (not actioned here)

- Retrieve arXiv:2607.27556 (*Evaluating Agentic Bioinformatics through Function, Evidence, and
  Validation*) and the Bio-Copilot and CellAtria primaries, to complete the §4.1 survey from
  source rather than through Corpas et al.'s characterisation.
- Run BOLE's public web server against a GS4PB test dataset for a concrete feature-by-feature
  comparison — the nearest thing to a competitive baseline that exists.
- Consider whether §8.1's seven checks should become test files under
  `App/tests/testthat/`; items 1, 3 and 5 look like the highest-value additions.
- Decide whether to approach the CIMMYT group (§3.1), who already cite GS4PB and state the
  agentic layer has not been built. Their proposed validation design — in-silico human-led vs.
  human-supervised comparison, then single-cycle pilots — is close to what the branch could
  support today.
