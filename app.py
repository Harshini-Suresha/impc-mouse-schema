"""Streamlit app for IMPC Mouse Phenotype Atlas (static content)."""
import streamlit as st
import os

st.set_page_config(page_title="IMPC Mouse Phenotype Atlas", layout="wide")

st.title("🧬 IMPC Mouse Phenotype Atlas")
st.markdown("**Data‑cleaning, MySQL schema & dashboard for Group 11**")

# ---- ER diagram ----
st.subheader("Entity‑Relationship Diagram")
er_path = os.path.join("docs", "ER_diagram.png")
if os.path.exists(er_path):
    st.image(er_path, use_container_width=True)
else:
    st.info("ER diagram not found at `docs/ER_diagram.png`")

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