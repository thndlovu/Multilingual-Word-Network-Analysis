# Quantifying Multilingual Word Relationships Using Network Science
A Large-Scale Linguistic Network Analysis Across Five Indo-European Languages

## Overview
This project explores how shared morphological roots connect English, French, German, Italian, and Spanish. Using large-scale word lists and network-science methods, we investigate which roots are most productive, which ones are most influential, how cognates form, and how linguistic structure is preserved across Indo-European languages.

## What We Did
- Collected and cleaned word lists for all five languages
- Extracted morphological roots using SnowballC
- Built a bipartite graph linking each word to its root
- Generated a one-mode projection to examine word-to-word relationships

## We Applied
- Degree centrality (root productivity)
- Eigenvector centrality (root influence)
- Louvain community detection
- Levenshtein & Jaro-Winkler similarity for cognate analysis
- Measured how many languages each root appears in to identify cross-language stems
- Integrated all results into a full written report and presentation

## What We Found
1. Certain roots (e.g., sal, color, oper) form the largest modern word families across languages
2. Structurally influential roots are not always the most frequent; many derive their importance from the connectivity of their neighborhoods
3. Strong cognates overwhelmingly appear between English and French, especially in scientific and technical vocabulary
4. Most roots are language-specific, but a small shared set persists across all five languages
5. Community detection reveals clear morphological clusters, validating root-based nesting across Indo-European languages

## Why It Matters
This project demonstrates how computational methods can uncover linguistic structure that traditional approaches may overlook. By treating language as a network, we can quantify:
- how roots spread,
- how languages diverge or preserve shared ancestry, and
- how morphology shapes modern vocabulary.

These insights help bridge historical linguistics with modern data science, offering a replicable approach for future research in multilingual morphology, cognates, and linguistic evolution.

## Future Work
There are several natural extensions to deepen and broaden this analysis:

**1. Multiplex or Multilayer Networks:**

Representing phonology, morphology, and semantics as separate layers could reveal how different linguistic features interact across languages.

**2. Temporal Linguistic Modeling:**

Applying the same analysis to historical corpora would allow us to track how root productivity and cognate structures evolve over time.

**3. Expanded Language Families:**

Including additional Indo-European branches—or unrelated languages—would help test whether the structural patterns we observed remain consistent across broader linguistic systems.

**4. Agent-Based or Generative Models:**

Simulating how roots spread and transform within a vocabulary could produce new insights into how languages change and compete.

## Contributors 
Adam Badry | Samuel Alexander| Tawana Ndlovu | Andreas Hoffbauer


Presentation Video Link:

https://youtu.be/oO8oJOwW5Jo
