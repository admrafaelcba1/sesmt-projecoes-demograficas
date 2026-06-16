import streamlit as st


def painel_status_bases(bases: dict) -> None:
    status = bases.get("_status", {})
    faltantes = status.get("faltantes", [])
    carregados = status.get("carregados", [])

    with st.sidebar.expander("Status das bases R", expanded=False):
        st.write(f"CSV carregados: {len(carregados)}")
        if faltantes:
            st.warning("Há bases processadas ausentes. Rode o pipeline em R.")
            for nome in faltantes[:8]:
                st.caption(f"• {nome}")
            if len(faltantes) > 8:
                st.caption(f"... e mais {len(faltantes) - 8} arquivo(s).")
        else:
            st.success("Todas as bases processadas foram localizadas.")


def exigir_base(df, nome: str) -> bool:
    if df is None or df.empty:
        st.warning(
            f"A base `{nome}` ainda não foi encontrada em data/processed/. "
            "Execute: `Rscript r_modelagem/99_pipeline_completo.R`."
        )
        return False
    return True
