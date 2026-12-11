# Did Australia's Under-16 Social Media Ban Spark a Shift to Bluesky?

## Key Findings
- **No Significant Migration Shock:** Following the December 2025 enforcement of Australia's under-16 social media ban, Google search interest for Bluesky showed no statistically significant surge compared to control peers (NZ, CA, IE), yielding a DiD estimate of **-1.61 index points (p = 0.407)**.
- **Placebo Validation:** A placebo test set six months prior (June 2025) produces a null effect (**-0.58 points, p = 0.852**), confirming parallel pre-trends.
- **Synthetic Control Check:** Comparing Australia against a weighted Synthetic Australia counterfactual yields **-6.27 points**, showing that search interest declined across all Anglosphere markets after early 2025.

## Visual Evidence
![Main Chart](visuals/01_au_bluesky_editorial_main.png)
![Event Study](visuals/02_au_bluesky_event_study.png)
![Country Grid](visuals/03_au_country_small_multiples.png)

## Methodology
$$Y_{it} = \alpha_i + \lambda_t + \beta (\text{AU}_i \times \text{Post}_t) + \epsilon_{it}$$