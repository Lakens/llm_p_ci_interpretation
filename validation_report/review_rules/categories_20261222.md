# Categories

## ci_prob_of_parameter
Treats the confidence level as the probability that the true (fixed) population parameter lies within the realised interval, stated as a definitional claim about what the CI itself means -- signalled by phrasing like 'X% CI means there is an X% chance...' or 'X% CI, i.e. an X% chance...', where the claim explains/defines the interval rather than reasoning onward from it. E.g. 'the 95% CI = [0.12, 0.45] means there is a 95% probability that the true effect size falls within this range' (still this category even though it names the interval's own bounds -- 'CI means...' is definitional phrasing, not an inference drawn from a separately-stated result). Wrong because a frequentist confidence interval cannot assign a probability to a fixed parameter -- only to the procedure across repeated sampling. Compare ci_confidence_in_realized_interval, the same underlying error but signalled by inferential phrasing ('therefore'/'so'/'thus') drawing a conclusion from an already-stated result, not a 'CI means...' definition.

## ci_confidence_in_realized_interval
Treats the confidence level as attaching to this one already-computed interval specifically, stated as an inference drawn from an already-reported result rather than as a definition of what a CI means -- signalled by phrasing like '...[result stated]; therefore/so/thus there is an X% chance/we can be X% confident...' (e.g. 'we can be 95% confident that this interval contains the true value'; or 'the 95% CI was [1.2, 3.8]; there is therefore a 95% chance the true mean lies between 1.2 and 3.8'). Wrong because the confidence level describes the long-run behaviour of the procedure across repeated samples, not a probability statement about any single realised interval. Disambiguation from ci_prob_of_parameter (the two are the same underlying error; the wording pattern -- not whether numeric bounds are present, both categories often include them -- decides which applies): 'CI means X% chance...' (definitional) -> ci_prob_of_parameter; '[a result]; therefore/so X% chance/confident...' (inferential, drawing a conclusion from a separately-reported finding) -> ci_confidence_in_realized_interval; if genuinely indistinguishable, default to ci_prob_of_parameter as the more general category. Not a misinterpretation, by contrast: a sentence that only reports the interval itself with no probability/confidence claim about it at all (e.g. 'the 95% CI was [1.2, 3.8]' alone, or '... M = 0.49, 95% CI [0.40, 0.58]' as part of listing results) -- reporting the numbers is not interpreting them.

## ci_representativeness
Treats the confidence level as measuring how representative the sample is of the population (e.g. 'a 95% confidence level means there is a 95% chance the sample is representative'). Wrong because the confidence level says nothing about sample representativeness.

## ci_property_of_sample
Treats the confidence interval as describing a property of the sample itself (e.g. its variability), rather than an inference about the population parameter -- e.g. 'the narrow 95% CI shows the sample had low variability'.

## ci_vague
Defines or describes the confidence interval in a way that is vague or incomplete -- it does not clearly state that the confidence level refers to the repeated-sampling procedure that generated the interval, for all possible values of the parameter -- e.g. 'a confidence interval gives a plausible range for the parameter' (never mentions the repeated-sampling procedure at all).

## p_null_true
Treats the p value as the probability that the null hypothesis itself is true (e.g. 'p = .03 means there is only a 3% chance the null hypothesis is correct'). The same error is also phrased the other way round, as a probability that the alternative hypothesis is correct instead (e.g. 'a p-value of .03 indicates a 97% probability that the alternative hypothesis is correct') -- both are p_null_true, since '(100 - p*100)% chance the alternative is right' and 'p*100% chance the null is right' assert the identical (wrong) claim from opposite sides of the same complementary probability.

## p_due_to_chance
Treats the p value as the probability that the observed result occurred by chance or is a mere coincidence (e.g. 'such a small p-value strongly suggests the observed correlation is not a coincidence'). Wrong because the p value already conditions on the null hypothesis being true; it cannot separately quantify the probability that chance alone produced the result.

## p_data_given_null_incomplete
Defines the p value as simply the probability of the observed data given the null hypothesis, omitting that it is the probability of the observed data or more extreme data. This drops the 'or more extreme' component that makes the definition technically complete.

## p_alpha_error_of_result
Treats alpha (or the p value) as the probability that this specific significant finding is itself wrong/a false positive (e.g. 'p < .05 means there is less than a 5% chance this result is a false positive', or 'we can be 95% confident this specific effect is real'). Wrong because alpha is the long-run Type I error rate of the testing procedure under the null hypothesis, not a probability that any one particular already-obtained result is incorrect -- the same procedure-vs-single-instance confusion as ci_confidence_in_realized_interval, applied to significance rather than a confidence interval.

## nonsig_absence
Treats a nonsignificant p value (p > alpha, e.g. p > .05) as showing that the effect is absent or effectively zero, or that conditions or groups are the same or almost exactly the same -- i.e. treats 'failed to reject the null' as equivalent to 'the null is true'. The same applies to a confidence interval that includes the null value (0 for a difference, 1 for a ratio).

## p_no_evidence
Treats a nonsignificant p value as showing that the data provide no evidence or no support for a hypothesis (e.g. 'there was no evidence for an effect (p = .21)', 'hypothesis 2 was not supported (p = .21)', 'did not receive support'). A nonsignificant p value does not mean there is no evidence: the data can still provide some evidence or support for a hypothesis, and p values are not measures of evidence.

## p_other
Any other incorrect statement of what the p value itself is or means, not covered by the categories above (e.g. defining it as the probability of incorrectly rejecting the null hypothesis). Conclusions about the size or importance of an effect are not p_other.

## nonsig_not_found
The study, authors, analysis or test is said not to have found, observed, shown, revealed or detected the effect, without a word such as significant (see rule 5 of the instructions). A mild case, but counted as misinterpreted.
