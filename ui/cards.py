import streamlit as st


def formatar_numero(valor, casas=0):
    try:
        if casas == 0:
            return f"{float(valor):,.0f}".replace(",", ".")
        return f"{float(valor):,.{casas}f}".replace(",", "X").replace(".", ",").replace("X", ".")
    except Exception:
        return str(valor)


def card(label: str, valor, dica: str = "", casas=0):
    valor_fmt = formatar_numero(valor, casas) if isinstance(valor, (int, float)) else valor
    st.markdown(
        f"""
        <div class="metric-card">
            <div class="label">{label}</div>
            <div class="value">{valor_fmt}</div>
            <div class="hint">{dica}</div>
        </div>
        """,
        unsafe_allow_html=True,
    )


def alerta(texto: str, nivel: str = "high"):
    css = {
        "critical": "alert-critical",
        "high": "alert-high",
        "moderate": "alert-moderate",
    }.get(nivel, "alert-high")
    st.markdown(f'<div class="alert-card {css}">{texto}</div>', unsafe_allow_html=True)
