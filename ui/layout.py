import streamlit as st
from ui.styles import aplicar_estilo


def configurar_pagina():
    st.set_page_config(
        page_title="Projeções Demográficas e Pressão Assistencial — SES/MT",
        page_icon="📈",
        layout="wide",
        initial_sidebar_state="expanded",
    )
    aplicar_estilo()


def cabecalho(titulo: str, subtitulo: str):
    st.markdown(
        f"""
        <div class="main-title">
            <h1>{titulo}</h1>
            <p>{subtitulo}</p>
        </div>
        """,
        unsafe_allow_html=True,
    )


def titulo_secao(texto: str):
    st.markdown(f'<div class="section-title">{texto}</div>', unsafe_allow_html=True)
