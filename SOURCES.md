# Sources for the Writing tab measures

Cite the software (see `CITATION.cff`) **and** the source of each measure you report. The Writing tab's *Cite & methods* page writes this for you.

| Measure (CSV column) | Cite |
|---|---|
| Words, types, sentences (`n_words`, `n_types`, `n_sentences`) | None: plain counts |
| TTR (`ttr`) | Templin (1957) |
| Guiraud's index (`guiraud`) | Guiraud (1954) |
| MATTR, 50-word window (`mattr50`) | Covington & McFall (2010) |
| HD-D, 42-word sample (`hdd`) | McCarthy & Jarvis (2007, 2010) |
| MTLD (`mtld`) | McCarthy & Jarvis (2010); add Kyle et al. (2021) for the TAALED setting |
| Mean length of sentence (`mls`) | Wolfe-Quintero et al. (1998) |
| Subordinators / coordinators per sentence (`sub_per_sent`, `coord_per_sent`) | None: this app's own surface counts. Cite the software |
| Clause and T-unit measures (`n_clauses`, `n_tunits`, `mlt`, `mlc`, `c_s`, `c_t`, `ct_t`, `dc_c`, `dc_t`, `cp_c`, `cp_t`, `t_s`, `cn_c`, `cn_t`, `vp_t`) | Lu (2010); Hunt (1965) for the T-unit. Parser: Straka & Straková (2017), Wijffels (2026), Silveira et al. (2014) |
| Signposts (`signpost_words`, `mlt_no_signposts`) | None: this app's own word list. Cite the software |
| Articles and a/an flags (`art_*`) | None: this app's own counts and spelling rules. Cite the software |
| Causal connectives (`causal_hh*`, `c_*`) | Halliday & Hasan (1976). The rules for ambiguous words are this app's own |
| Extended connectives (`causal_ext`) | None: this app's own list. Cite the software |
| "I think" (`i_think*`) | None: plain count |
| NGSL / TSL profile (`ngsl_*`) | Browne et al. (2013); Browne & Culligan (2016); Měchura (n.d.) |
| CEFR-J profile (`cefr_*`) | Tono (n.d.); Octanove Labs (n.d.) for C1/C2; Měchura (n.d.) |

## References

- Templin, M. C. (1957). *Certain language skills in children: Their development and interrelationships*. University of Minnesota Press.
- Guiraud, P. (1954). *Les caractères statistiques du vocabulaire*. Presses Universitaires de France.
- Covington, M. A., & McFall, J. D. (2010). Cutting the Gordian knot: The moving-average type–token ratio (MATTR). *Journal of Quantitative Linguistics, 17*(2), 94–100. https://doi.org/10.1080/09296171003643098
- McCarthy, P. M., & Jarvis, S. (2007). vocd: A theoretical and empirical evaluation. *Language Testing, 24*(4), 459–488.
- McCarthy, P. M., & Jarvis, S. (2010). MTLD, vocd-D, and HD-D: A validation study of sophisticated approaches to lexical diversity assessment. *Behavior Research Methods, 42*(2), 381–392. https://doi.org/10.3758/BRM.42.2.381
- Kyle, K., Crossley, S. A., & Jarvis, S. (2021). Assessing the validity of lexical diversity indices using direct judgements. *Language Assessment Quarterly, 18*(2), 154–170. https://doi.org/10.1080/15434303.2020.1844205
- Wolfe-Quintero, K., Inagaki, S., & Kim, H.-Y. (1998). *Second language development in writing: Measures of fluency, accuracy, & complexity*. University of Hawai‘i, Second Language Teaching & Curriculum Center.
- Hunt, K. W. (1965). *Grammatical structures written at three grade levels* (NCTE Research Report No. 3). National Council of Teachers of English.
- Lu, X. (2010). Automatic analysis of syntactic complexity in second language writing. *International Journal of Corpus Linguistics, 15*(4), 474–496. https://doi.org/10.1075/ijcl.15.4.02lu
- Straka, M., & Straková, J. (2017). Tokenizing, POS tagging, lemmatizing and parsing UD 2.0 with UDPipe. In *Proceedings of the CoNLL 2017 Shared Task: Multilingual Parsing from Raw Text to Universal Dependencies* (pp. 88–99). Association for Computational Linguistics. https://doi.org/10.18653/v1/K17-3009
- Wijffels, J. (2026). *udpipe: Tokenization, parts of speech tagging, lemmatization and dependency parsing with the 'UDPipe' 'NLP' toolkit* [R package]. https://doi.org/10.32614/CRAN.package.udpipe
- Silveira, N., Dozat, T., de Marneffe, M.-C., Bowman, S. R., Connor, M., Bauer, J., & Manning, C. D. (2014). A gold standard dependency corpus for English. In *Proceedings of the Ninth International Conference on Language Resources and Evaluation (LREC'14)* (pp. 2897–2904). European Language Resources Association. https://aclanthology.org/L14-1067/
- Halliday, M. A. K., & Hasan, R. (1976). *Cohesion in English*. Longman.
- Browne, C., Culligan, B., & Phillips, J. (2013). *The New General Service List* (Version 1.01) [Word list]. https://www.newgeneralservicelist.com
- Browne, C., & Culligan, B. (2016). *The TOEIC Service List* (Version 1.1) [Word list]. https://www.newgeneralservicelist.com/toeic-service-list
- Tono, Y. (n.d.). *The CEFR-J Wordlist* (Version 1.5) [Word list]. Tokyo University of Foreign Studies. http://www.cefr-j.org/download.html
- Octanove Labs. (n.d.). *Octanove Vocabulary Profile C1/C2* (Version 1.0) [Word list]. https://github.com/openlanguageprofiles/olp-en-cefrj
- Měchura, M. (n.d.). *Lemmatization lists* [Data set]. GitHub. https://github.com/michmech/lemmatization-lists

## Notes

- The TOEIC Service List site gives two years: 2016 in its description and 2013 in its sample citation. This list uses 2016.
- The CEFR-J, Octanove and lemma lists show no publication year, so they are marked n.d.
