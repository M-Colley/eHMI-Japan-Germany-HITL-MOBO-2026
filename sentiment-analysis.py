import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
from statannotations.Annotator import Annotator
import pingouin as pg
from itertools import combinations

from textblob import TextBlob

def get_textblob_sentiment(text):
    if pd.isna(text):
        return None
    # TextBlob returns a tuple (polarity, subjectivity); polarity is what we need
    polarity = TextBlob(str(text)).sentiment.polarity   # range -1 to +1
    return polarity



# ======================
#  Load & prepare data
# ======================
df = pd.read_csv("final-japan-germany.csv")

# Map country code to full name
df["CountryResidency"] = df["CountryResidency"].apply(
    lambda x: "Germany" if x == "DE" else "Japan"
)

# Ensure a participant ID (each row = one participant)
if "ParticipantID" not in df.columns:
    df["ParticipantID"] = df.index

text_cols = ["Interactivity", "general", "improvement"]

for col in text_cols:
    df[col + "_sentiment"] = df[col].apply(get_textblob_sentiment)

# Keep only complete cases (participants with all three sentiment scores)
df = df.dropna(subset=[f"{c}_sentiment" for c in text_cols])

# Reshape to long format
conditions = ["Interactivity", "general", "improvement"]
value_vars = [f"{c}_sentiment" for c in conditions]

long_df = df.melt(
    id_vars=["CountryResidency", "ParticipantID"],
    value_vars=value_vars,
    var_name="Condition",
    value_name="Sentiment"
)
long_df["Condition"] = long_df["Condition"].str.replace("_sentiment", "")

# ======================
#  Inferential statistics (mixed ANOVA)
# ======================
print("=== Mixed ANOVA ===")
aov = pg.mixed_anova(
    data=long_df,
    dv="Sentiment",
    between="CountryResidency",
    within="Condition",
    subject="ParticipantID"
)
print(aov)
print()

# ======================
#  Prepare annotation pairs (within each country)
# ======================
country_levels = long_df["CountryResidency"].unique()

pairs_graph = []
for country in country_levels:
    for cond1, cond2 in combinations(conditions, 2):
        pairs_graph.append(((cond1, country), (cond2, country)))

# ======================
#  Styling & Plot
# ======================
# 1. Use a cleaner background style
sns.set_style("ticks")
sns.set_context("paper", font_scale=1.5)
color_palette = {"Germany": "#D55E00", "Japan": "#0072B2"}   # colourblind‑friendly

fig, ax = plt.subplots(figsize=(8, 5.5))

# Add a faint grid behind the plots
ax.yaxis.grid(True, linestyle='-', alpha=0.4, color='lightgray')
ax.set_axisbelow(True)

# 2. Soft Violins (background distribution)
sns.violinplot(
    data=long_df,
    x="Condition",
    y="Sentiment",
    hue="CountryResidency",
    inner=None,
    cut=0,
    palette=color_palette,
    linewidth=1.5,
    linecolor="white",  # White outlines on the violins look very modern
    alpha=0.3,          # Make them translucent
    ax=ax
)

# 3. Crisp Individual Points
sns.stripplot(
    data=long_df,
    x="Condition",
    y="Sentiment",
    hue="CountryResidency",
    dodge=True,
    jitter=0.15,        # Spread them out slightly
    alpha=0.7,          # Slightly opaque
    size=4.5,
    linewidth=0.5,      # Tiny white outline separates overlapping points
    edgecolor="white",
    palette=color_palette,
    legend=False,
    ax=ax
)

# 4. Standout Summary Statistics (Mean & CI)
sns.pointplot(
    data=long_df,
    x="Condition",
    y="Sentiment",
    hue="CountryResidency",
    dodge=0.4,          # Aligns with the violin/strip dodge
    errorbar=("ci", 95),
    markers="D",
    linestyles="",
    color="#333333",    # Dark gray/black so it stands out from the colors
    err_kws={'linewidth': 1.5},
    capsize=0.05,
    legend=False,
    ax=ax
)

# Reference line at Neutral (0)
ax.axhline(0, color="#FF0000", linewidth=1.5, alpha=0.5, linestyle=":") # Soft red dotted line

# 5. Axis Labels & Legend Cleanup
ax.set_xlabel("Question Type", labelpad=10, fontsize=14, fontweight='bold')
ax.set_ylabel("TextBlob Sentiment Polarity\n(−1 negative to +1 positive)", labelpad=10, fontsize=10)
ax.tick_params(axis='y', labelsize=10)

# Create a clean legend
handles, labels = ax.get_legend_handles_labels()
# The violins are the first two handles
leg = ax.legend(
    handles[:2], labels[:2], 
    title="Country of Residence", 
    loc="upper right", 
    bbox_to_anchor=(1, 1.15), # Pushes the legend slightly up so it doesn't cover data
    ncol=2,                   # Make it horizontal
    frameon=False             # Remove the ugly box around the legend
)
leg.get_title().set_fontweight('bold')

sns.despine(trim=False)

# ======================
#  Statistical annotations
# ======================
annotator = Annotator(
    ax,
    pairs_graph,
    data=long_df,
    x="Condition",
    y="Sentiment",
    hue="CountryResidency"
)

annotator.configure(
    test="Wilcoxon",                  
    text_format="star",
    loc="inside",
    verbose=2,
    comparisons_correction="holm-bonferroni", 
    hide_non_significant=True  
)
annotator.apply_and_annotate()

plt.tight_layout()
plt.savefig("plots/sentiment_figure_beautiful.pdf", dpi=300, bbox_inches="tight")


import scipy.stats

# ==========================================
# 1. Helper function for APA p-value format
# ==========================================
def format_p(p):
    if p < 0.001:
        return "p < .001"
    else:
        # Remove leading zero for APA style
        return f"p = {p:.3f}".replace("0.", ".")

# ==========================================
# 2. Extract ANOVA Results
# ==========================================
# Pingouin labels the sources based on your inputs
between_row = aov[aov['Source'] == 'CountryResidency'].iloc[0]
within_row = aov[aov['Source'] == 'Condition'].iloc[0]
int_row = aov[aov['Source'] == 'Interaction'].iloc[0]

def effect_text(row, name):
    # Safely get p-value whether pingouin uses p_unc or p-unc
    p_val = row.get('p_unc', row.get('p-unc'))
    sig = "significant" if p_val < 0.05 else "non-significant"
    return (f"a {sig} main effect of {name}, "
            f"F({int(row['DF1'])}, {int(row['DF2'])}) = {row['F']:.2f}, "
            f"{format_p(p_val)}, partial eta-squared = {row['np2']:.2f}")

int_p = int_row.get('p_unc', int_row.get('p-unc'))
anova_text = (
    f"The Mixed ANOVA revealed {effect_text(within_row, 'Question Type on sentiment')}. "
    f"There was {effect_text(between_row, 'Country of Residency')}. "
    f"Furthermore, the interaction between Question Type and Country of Residency was "
    f"{'significant' if int_p < 0.05 else 'non-significant'}, "
    f"F({int(int_row['DF1'])}, {int(int_row['DF2'])}) = {int_row['F']:.2f}, "
    f"{format_p(int_p)}, partial eta-squared = {int_row['np2']:.2f}.\n"
)

# ==========================================
# 3. Calculate Descriptives & Run Post-Hocs
# ==========================================
# Get means and standard deviations
desc = long_df.groupby(['CountryResidency', 'Condition'])['Sentiment'].agg(['mean', 'std']).reset_index()

def get_desc_str(country, cond):
    row = desc[(desc['CountryResidency'] == country) & (desc['Condition'] == cond)].iloc[0]
    return f"(M = {row['mean']:.2f}, SD = {row['std']:.2f})"

# Run the exact same Wilcoxon post-hocs that statannotations ran
post_hocs = []
for country in country_levels:
    df_country = long_df[long_df['CountryResidency'] == country]
    pt = pg.pairwise_tests(
        data=df_country, 
        dv="Sentiment", 
        within="Condition", 
        subject="ParticipantID", 
        parametric=False,  # Wilcoxon
        padjust="holm"     # Holm-Bonferroni correction
    )
    pt['Country'] = country
    post_hocs.append(pt)

ph_df = pd.concat(post_hocs, ignore_index=True)

# Safely check for corrected p-value column name in pingouin output
p_corr_col = 'p-corr' if 'p-corr' in ph_df.columns else 'p_corr'
sig_ph = ph_df[ph_df[p_corr_col] < 0.05] # Keep ONLY significant results

# ==========================================
# 4. Generate Post-Hoc Sentences
# ==========================================
posthoc_text = "Post-hoc Wilcoxon signed-rank tests (Holm-Bonferroni corrected) were utilized to examine differences between question types within each country. "

if sig_ph.empty:
    posthoc_text += "These tests revealed no significant differences across conditions after adjusting for multiple comparisons."
else:
    for country in country_levels:
        country_sigs = sig_ph[sig_ph['Country'] == country]
        if country_sigs.empty:
            continue
            
        posthoc_text += f"\nFor participants residing in {country}, "
        comparisons_text = []
        
        for _, row in country_sigs.iterrows():
            condA, condB = row['A'], row['B']
            # Determine direction
            meanA = desc[(desc['CountryResidency'] == country) & (desc['Condition'] == condA)]['mean'].values[0]
            meanB = desc[(desc['CountryResidency'] == country) & (desc['Condition'] == condB)]['mean'].values[0]
            direction = "higher" if meanA > meanB else "lower"
            
            # W-stat column name in Pingouin is usually 'W-val' for Wilcoxon
            w_stat = row.get('W-val', row.get('T', 'N/A')) 
            
            comp_str = (
                f"sentiment regarding {condA} {get_desc_str(country, condA)} was significantly "
                f"{direction} than {condB} {get_desc_str(country, condB)}, "
                f"W = {w_stat}, {format_p(row[p_corr_col])}"
            )
            comparisons_text.append(comp_str)
            
        posthoc_text += "; ".join(comparisons_text) + "."

    posthoc_text += "\nComparisons that are not explicitly mentioned did not reach statistical significance (p > .05)."

# ==========================================
# 5. Print the Final Report
# ==========================================
print("\n" + "="*60)
print("📚 AUTO-GENERATED RESULTS SECTION (APA STYLE) 📚")
print("="*60 + "\n")
print(anova_text)
print(posthoc_text)
print("\n" + "="*60)