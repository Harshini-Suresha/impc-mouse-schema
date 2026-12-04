"""Streamlit app: IMPC Mouse Phenotype Atlas (static content showing key Dashboards)."""
import streamlit as st
import os

st.set_page_config(page_title="IMPC Mouse Phenotype Atlas", layout="wide")

st.title("🧬 IMPC Mouse Phenotype Atlas")
st.markdown("**Data‑cleaning, MySQL schema & dashboard (static view)**")

# ---- ER diagram ----
st.subheader("Entity‑Relationship Diagram")
er_path = os.path.join("docs", "ER_diagram.png")
if os.path.exists(er_path):
    st.image(er_path, use_container_width=True, caption="ER diagram of IMPC_Group11 database")
else:
    st.info("ER diagram not found at `docs/ER_diagram.png`")

# ---- Dashboard overview ----
st.subheader("Dashboard Overview")
ov_path = os.path.join("results", "figures", "dashboard", "dash_overview.png")
if os.path.exists(ov_path):
    st.image(ov_path, use_container_width=True, caption="High‑level dashboard overview")
else:
    st.info("Overview image not found")

# ---- Gene‑of‑interest plots ----
st.subheader("Gene‑of‑Interest Example Plots")
genes = ["Cog2", "Ifng", "Lpcat2b", "Myof", "Tspyl2"]
gene_cols = {
    "Cog2": "results/figures/dashboard/dash_gene_Cog2.png",
    "Ifng": "results/figures/dashboard/dash_gene_Ifng.png",
    "Lpcat2b": "results/figures/dashboard/dash_gene_Lpcat2b.png",
    "Myof": "results/figures/dashboard/dash_gene_Myof.png",
    "Tspyl2": "results/figures/dashboard/dash_gene_Tspyl2.png",
}
cols = st.columns(3)
for i, (gene, ppath) in enumerate(gene_cols.items()):
    if os.path.exists(ppath):
        with cols[i % 3]:
            st.image(ppath, use_container_width=True, caption=f"Dashboard plot – {gene}")
    else:
        st.info(f"Plot for {gene} not found")

# ---- Additional figures ----
st.subheader("Other Key Figures")
fig_cols = st.columns(3)
fig_map = {
    "Clusters": "results/figures/dashboard/dash_clusters.png",
    "Disease": "results/figures/dashboard/dash_disease.png",
    "Quality": "results/figures/dashboard/dash_quality.png",
}
for i, (label, ppath) in enumerate(fig_map.items()):
    if os.path.exists(ppath):
        with fig_cols[i]:
            st.image(ppath, use_container_width=True, caption=label)

# ---- Quickstart guide ----
st.subheader("Quickstart Guide")
quickstart = os.path.join("docs", "Group11_Dashboard_Quickstart_Guide.pdf")
if os.path.exists(quickstart):
    with open(quickstart, "rb") as f:
        st.download_button("Download PDF", f, file_name="Group11_Dashboard_Quickstart_Guide.pdf")
else:
    st.info("Quickstart PDF not found")

# ---- GitHub source link ----
st.markdown(
    "[Source code on GitHub](https://github.com/Harshini-Suresha/impc-mouse-schema)",
    help="View the full project on GitHub",
)