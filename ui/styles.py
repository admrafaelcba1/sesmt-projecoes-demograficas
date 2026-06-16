import streamlit as st


def aplicar_estilo():
    st.markdown(
        """
        <style>
        :root {
            --primary: #123c69;
            --secondary: #2a9d8f;
            --accent: #f4a261;
            --danger: #c1121f;
            --warning: #e9c46a;
            --bg: #f6f8fb;
            --card: #ffffff;
            --muted: #64748b;
        }
        .stApp { background: linear-gradient(180deg, #f6f8fb 0%, #eef3f8 100%); }
        [data-testid="stSidebar"] { background: #0b253f; }
        [data-testid="stSidebar"] * { color: #ffffff !important; }
        .main-title {
            padding: 1.2rem 1.4rem;
            border-radius: 18px;
            background: linear-gradient(135deg, #123c69 0%, #0b253f 55%, #2a9d8f 100%);
            color: white;
            margin-bottom: 1rem;
            box-shadow: 0 10px 30px rgba(18,60,105,.18);
        }
        .main-title h1 { margin: 0; font-size: 2rem; line-height: 1.15; }
        .main-title p { margin: .45rem 0 0 0; opacity: .9; font-size: 1rem; }
        .section-title {
            font-size: 1.45rem;
            color: #123c69;
            font-weight: 800;
            margin: 1.2rem 0 .6rem 0;
        }
        .metric-card {
            background: white;
            border: 1px solid #e7edf3;
            border-radius: 16px;
            padding: 1rem;
            min-height: 120px;
            box-shadow: 0 6px 18px rgba(15, 23, 42, .06);
        }
        .metric-card .label { color: #64748b; font-size: .86rem; font-weight: 700; text-transform: uppercase; letter-spacing: .035em; }
        .metric-card .value { color: #123c69; font-size: 1.6rem; font-weight: 900; margin-top: .35rem; }
        .metric-card .hint { color: #64748b; font-size: .82rem; margin-top: .35rem; }
        .alert-card {
            background: white;
            border-left: 6px solid #f4a261;
            border-radius: 14px;
            padding: .9rem 1rem;
            box-shadow: 0 6px 16px rgba(15, 23, 42, .05);
            margin-bottom: .7rem;
        }
        .alert-critical { border-left-color: #c1121f; }
        .alert-high { border-left-color: #f4a261; }
        .alert-moderate { border-left-color: #2a9d8f; }
        .pill {
            display: inline-block;
            padding: .22rem .55rem;
            border-radius: 999px;
            font-size: .75rem;
            font-weight: 800;
            background: #e7f6f3;
            color: #0b6b61;
        }
        div[data-testid="stDataFrame"] { border-radius: 14px; overflow: hidden; }
        .small-muted { color:#64748b; font-size:.9rem; }
        </style>
        """,
        unsafe_allow_html=True,
    )
