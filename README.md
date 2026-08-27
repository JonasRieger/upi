# UPI - Uncertainty Perception Indicator
see also [IPI](https://github.com/JonasRieger/ipi/)

## Citation & References

The repository provides selected data and scripts related to the following papers.

If you're using data from this repository or want to refer to the general methodology of the UPI, please cite our paper
* [Rieger, J., Hornig, N., Schmidt, T. & Müller, H. (2023).](https://github.com/JonasRieger/mufin23/blob/master/paper.pdf) Early Warning Systems? Building Time Consistent Perception Indicators for Economic Uncertainty and Inflation Using Efficient Dynamic Modeling. Proceedings of the 3rd Workshop on Modelling Uncertainty in the Financial World ([MUFin’23](https://sites.google.com/view/w-mufin)). [GitHub](https://github.com/JonasRieger/mufin23).

Instead, if you wish to refer to a particular interpretation, please cite the follwowing paper

* [Müller, H., Blagov, B., Schmidt, T., Rieger, J. & Jentsch, C. (2025).](https://doi.org/10.1016/j.jeca.2025.e00410) The macroeconomic impact of asymmetric uncertainty shocks. The Journal of Economic Asymmetries 31(e00410).

or the corresponding working paper

* [Müller, H., Schmidt, T., Schmidt, T., Rieger, J. & Jentsch, C. (2026).](http://dx.doi.org/10.17877/DE290R-26916) When the Whip Comes Down: Updating Our Indicators Capturing Inflation and Uncertainty Perception - a Research Note. *DoCMA Working Paper #15*.
* [Müller, H., Rieger. J. & Hornig, N. (2022).](http://dx.doi.org/10.17877/DE290R-22780) Vladimir vs. the Virus - a Tale of two Shocks. An Update on our Uncertainty Perception Indicator (UPI) to April 2022 - a Research Note. *DoCMA Working Paper #11*.
* [Müller, H., Rieger. J. & Hornig, N. (2021).](http://dx.doi.org/10.17877/DE290R-22177) "Riders on the Storm". The Uncertainty Perception Indicator (UPI) in Q1 2021. *DoCMA Working Paper #7*.
* [Müller, H., Rieger. J. & Hornig, N. (2021).](http://dx.doi.org/10.17877/DE290R-21974) "We’re rolling". Our Uncertainty Perception Indicator (UPI) in Q4 2020: introducing RollingLDA, a new Method for the Measurement of Evolving Economic Narratives. *DoCMA Working Paper #6*.

## Parameters
* 14 topics modeled with ``alpha=eta=1/14``
* monthly updates with three quarters memory
* words are taken into account as soon as they pass a threshold of five appearances in an update month
* for more details, please refer to the given scripts

## Related Software
* [rollinglda](https://github.com/JonasRieger/rollinglda) to model the rolling version of LDA.
* [ldaPrototype](https://github.com/JonasRieger/ldaPrototype) to determine a prototype from a number of runs of Latent Dirichlet Allocation.
* [tosca](https://github.com/Docma-TU/tosca) to manage and manipulate the corpora to a structure requested by ``ldaPrototype`` and to plot the corpora.
* [tmT](https://github.com/Docma-TU/tmT) to read the raw XML files of the articles and create the ``textmeta`` objects of the corpus.
* [tm](https://CRAN.R-project.org/package=tm) to preprocess the text data.
* [data.table](https://github.com/Rdatatable/data.table) to manage data tables.
* [lubridate](https://lubridate.tidyverse.org/) to handle dates.
* [ggplot2](https://ggplot2.tidyverse.org/) and
* [GGally](https://github.com/ggobi/ggally) to visualize some statistics.

## Usage
Please note: For legal reasons the repository cannot provide all data. Please [let us know](https://github.com/JonasRieger/upi/issues) if you feel that there is anything missing that we could add. For bug reports, comments and questions please also use the [issue tracker](https://github.com/JonasRieger/upi/issues).
