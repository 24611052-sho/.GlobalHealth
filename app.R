# ============================================================
# GLOBAL HEALTH & ENVIRONMENT
# RShiny Dashboard - Panel Dataset 2014-2021
# ============================================================

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(tidyr)
library(plotly)
library(ggplot2)
library(DT)
library(scales)
library(countrycode)

# ------------------------------------------------------------
# 1. DATA
# ------------------------------------------------------------
# Keep the original dataset unchanged.
# Put panel_data_fix.xlsx in the same folder as app.R.
data_path <- file.path(getwd(), "panel_data_fix.xlsx")

if (!file.exists(data_path)) {
  stop(
    paste0(
      "Dataset tidak ditemukan. Pastikan panel_data_fix.xlsx berada satu folder dengan app.R.\n",
      "Folder yang sedang dibaca: ", getwd()
    )
  )
}

raw <- read_excel(data_path)

# Only standardize names internally for easier coding.
# The original Excel file is NOT modified.
names(raw) <- trimws(names(raw))

required_cols <- c(
  "Country", "Year", "le", "re", "pol", "se", "he", "gdp", "Country Code"
)

missing_cols <- setdiff(required_cols, names(raw))
if (length(missing_cols) > 0) {
  stop(
    paste(
      "Kolom berikut tidak ditemukan:",
      paste(missing_cols, collapse = ", ")
    )
  )
}

df <- raw %>%
  mutate(
    Year = as.integer(Year),
    across(c(le, re, pol, se, he, gdp), as.numeric),
    iso3 = toupper(`Country Code`),
    Region = countrycode(
      iso3,
      origin = "iso3c",
      destination = "continent",
      warn = FALSE
    ),
    Region = ifelse(is.na(Region), "Other", Region)
  )

# Friendly continent names
df$Region <- recode(
  df$Region,
  "Africa" = "Africa",
  "Americas" = "Americas",
  "Asia" = "Asia",
  "Europe" = "Europe",
  "Oceania" = "Oceania",
  .default = "Other"
)

year_min <- min(df$Year, na.rm = TRUE)
year_max <- max(df$Year, na.rm = TRUE)

# ------------------------------------------------------------
# 2. HELPERS
# ------------------------------------------------------------
safe_mean <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

fmt_num <- function(x, digits = 1) {
  ifelse(is.na(x), "NA", formatC(x, format = "f", digits = digits, big.mark = ","))
}

# ------------------------------------------------------------
# 3. UI
# ------------------------------------------------------------
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(
    title = span(class = "brand-title", "LIFE • ENVIRONMENT"),
    titleWidth = 280
  ),
  dashboardSidebar(
    width = 285,
    collapsed = TRUE,
    sidebarMenu(
      id = "tabs",
      menuItem("Overview", tabName = "overview", icon = icon("globe")),
      menuItem("Environment", tabName = "environment", icon = icon("leaf")),
      menuItem("Drivers of Health", tabName = "drivers", icon = icon("chart-line")),
      menuItem("Time Trends", tabName = "temporal", icon = icon("clock")),
      menuItem("Policy Lens", tabName = "policy", icon = icon("compass")),
      menuItem("Statistical Evidence", tabName = "stats", icon = icon("flask")),
      menuItem("Data Explorer", tabName = "data", icon = icon("table"))
    ),
    div(class = "sidebar-note",
        strong("About this dashboard"),
        p("A visual exploration of life expectancy and its environmental, economic, educational, and health-related context."),
        div(class = "sidebar-meta", "Study period  •  2014–2021"),
        div(class = "sidebar-meta", "Source  •  Provided panel dataset")
    )
  ),
  dashboardBody(
    tags$button(
      id = "custom-menu",
      class = "custom-hamburger",
      type = "button",
      title = "Open navigation",
      onclick = "$('.main-header .sidebar-toggle').trigger('click');",
      tags$span(class = "hamb-line"),
      tags$span(class = "hamb-line"),
      tags$span(class = "hamb-line")
    ),
    tags$head(
      tags$meta(name="viewport", content="width=device-width, initial-scale=1"),
      tags$link(rel="preconnect", href="https://fonts.googleapis.com"),
      tags$link(rel="preconnect", href="https://fonts.gstatic.com", crossorigin="anonymous"),
      tags$link(href="https://fonts.googleapis.com/css2?family=DM+Sans:wght@400;500;600;700&family=Playfair+Display:wght@500;600&display=swap", rel="stylesheet"),
      tags$style(HTML("
        :root{
          --ink:#14211f;
          --ink-soft:#34423e;
          --muted:#68746f;
          --paper:#f6f7f5;
          --card:#ffffff;
          --line:#e1e6e3;
          --accent:#0d5b50;
          --accent-soft:#edf5f2;
          --navy:#102c2a;
          --red:#a94b45;
        }

        html,body{
          font-family:'DM Sans',sans-serif;
          background:var(--paper);
          color:var(--ink);
          scroll-behavior:auto!important;
          overscroll-behavior:auto!important;
        }
        body{
          overflow-x:hidden!important;
          overflow-y:visible!important;
        }
        .content-wrapper,.right-side{
          overflow:visible!important;
          scroll-behavior:auto!important;
        }
        .content-wrapper,.right-side{background:var(--paper)!important;}
        /* Single native page scrollbar. Do not create nested scrolling containers. */
        html{
          height:auto!important;
          min-height:100%!important;
          overflow-y:scroll!important;
          overflow-x:hidden!important;
        }
        body{
          min-height:100%!important;
          height:auto!important;
          overflow-y:visible!important;
          overflow-x:hidden!important;
        }
        .content-wrapper,
        .right-side,
        .main-sidebar,
        .main-sidebar .sidebar{
          overflow:visible!important;
          max-height:none!important;
        }
        .dataTables_wrapper,
        .dataTables_scroll,
        .dataTables_scrollBody{
          overflow:visible!important;
          max-height:none!important;
        }
        table.dataTable{
          width:100%!important;
        }
        
        .content-wrapper{padding-top:50px!important;}
        .main-sidebar{
          top:50px!important;
          overflow:visible!important;
          max-height:none!important;
        }
        .main-sidebar .sidebar{
          overflow:visible!important;
          height:auto!important;
          max-height:none!important;
        }

        /* ---------------- HEADER / HAMBURGER ---------------- */
        .main-header{
          position:fixed!important;
          top:0!important;
          left:0!important;
          right:0!important;
          z-index:4000!important;
        }
        .main-header .navbar{
          background:#fff!important;
          border-bottom:1px solid var(--line)!important;
          box-shadow:0 1px 12px rgba(16,44,42,.045);
        }
        .main-header .logo{
          width:280px!important;
          background:#fff!important;
          color:var(--navy)!important;
          border:0!important;
          padding-left:72px!important;
          text-align:left!important;
        }
        .brand-title{font-size:12px;font-weight:700;letter-spacing:2.1px;}

        /* Hide the native shinydashboard toggle. The custom control below is the real visible button. */
        .main-header .sidebar-toggle{display:none!important;}
        .custom-hamburger{
          position:fixed!important;
          left:0!important;
          top:0!important;
          width:56px!important;
          height:50px!important;
          padding:0!important;
          margin:0!important;
          border:0!important;
          border-radius:0!important;
          background:#ffffff!important;
          color:#102c2a!important;
          z-index:5000!important;
          display:flex!important;
          flex-direction:column!important;
          align-items:center!important;
          justify-content:center!important;
          gap:5px!important;
          cursor:pointer!important;
          box-shadow:0 1px 8px rgba(16,44,42,.08)!important;
          outline:none!important;
          -webkit-appearance:none!important;
          appearance:none!important;
        }
        .custom-hamburger:hover,
        .custom-hamburger:focus,
        .custom-hamburger:active{
          background:#ffffff!important;
          color:#102c2a!important;
          outline:none!important;
          box-shadow:none!important;
        }
        .hamb-line{
          display:block;
          width:19px;
          height:1.6px;
          background:#102c2a!important;
          border-radius:2px;
          transition:none!important;
        }

        /* ---------------- SIDEBAR ---------------- */
        .main-sidebar{
          background:var(--navy)!important;
          box-shadow:8px 0 24px rgba(16,44,42,.08);
          z-index:3000!important;
        }
        .sidebar-menu{padding-top:10px;}
        .sidebar-menu>li>a{
          color:#c9d6d2!important;
          border-radius:7px;
          margin:3px 12px;
          padding:12px 14px;
          font-size:12px;
        }
        .sidebar-menu>li>a{
          color:#c9d6d2!important;
          border-radius:0!important;
          margin:0!important;
          padding:14px 22px!important;
          font-size:12px;
          border-left:0!important;
          box-shadow:none!important;
        }
        .sidebar-menu>li.active>a{
          background:#ffffff!important;
          color:#102c2a!important;
          font-weight:700!important;
          box-shadow:none!important;
        }
        .sidebar-menu>li:hover>a{
          background:rgba(255,255,255,.08)!important;
          color:#ffffff!important;
        }
        .sidebar-menu>li.active>a:before{display:none!important;}
        .sidebar-note{
          margin:22px 18px;padding:16px;border:1px solid #2c4a46;border-radius:9px;
          color:#aebfba;font-size:11px;line-height:1.7;background:rgba(255,255,255,.025);
        }
        .sidebar-note strong{display:block;color:#fff;font-size:9px;text-transform:uppercase;letter-spacing:1.4px;margin-bottom:7px;}
        .sidebar-note p{margin:0 0 12px;}
        .sidebar-meta{font-size:9px;color:#8ea39d;margin-top:5px;letter-spacing:.2px;}

        /* ---------------- MAIN CANVAS ---------------- */
        .content{padding:36px 38px 50px;}
        .page-kicker{font-size:9px;letter-spacing:2.1px;text-transform:uppercase;color:var(--accent);font-weight:700;margin-bottom:10px;}
        .page-title{font-family:'Playfair Display',serif;font-size:36px;line-height:1.13;font-weight:600;color:var(--ink);margin:0 0 10px;}
        .page-desc{max-width:920px;color:var(--muted);font-size:12.5px;line-height:1.75;margin:0 0 22px;}
        .trust-strip{
          display:flex;gap:22px;flex-wrap:wrap;align-items:center;
          padding:10px 0 16px;margin-bottom:20px;border-bottom:1px solid var(--line);
          color:#7a8580;font-size:9px;text-transform:uppercase;letter-spacing:1px;
        }
        .trust-strip strong{color:var(--ink-soft);font-weight:700;}

        /* ---------------- CONTROLS ---------------- */
        .control-panel{
          background:#fff;border:1px solid var(--line);border-radius:9px;padding:17px 19px;margin-bottom:20px;
          box-shadow:0 2px 12px rgba(18,33,31,.025);
        }
        .control-panel label{font-size:9px;text-transform:uppercase;letter-spacing:1.2px;color:var(--muted);font-weight:700;}
        .selectize-input,.form-control{border:1px solid #d7dfdc!important;border-radius:6px!important;box-shadow:none!important;min-height:36px!important;}
        .quick-guide{padding-top:2px;}
        .quick-guide .guide-title{font-size:11px;font-weight:700;color:var(--ink-soft);margin-bottom:3px;}
        .quick-guide .guide-text{font-size:11px;color:var(--muted);line-height:1.65;}

        /* ---------------- CARDS ---------------- */
        .box{
          border:1px solid var(--line)!important;border-radius:9px!important;background:#fff!important;
          box-shadow:0 3px 16px rgba(18,33,31,.03)!important;margin-bottom:20px!important;
        }
        .box-header{border-bottom:1px solid var(--line)!important;padding:15px 18px!important;}
        .box-title{font-size:12px!important;font-weight:700!important;color:var(--ink-soft)!important;}
        .box-body{padding:18px!important;}
        .small-box{
          min-height:108px!important;border-radius:9px!important;background:#fff!important;color:var(--ink)!important;
          border:1px solid var(--line)!important;box-shadow:0 3px 16px rgba(18,33,31,.03)!important;
        }
        .small-box h3{font-size:24px!important;font-weight:700!important;margin-bottom:5px!important;}
        .small-box p{color:var(--muted)!important;font-size:9px!important;text-transform:uppercase;letter-spacing:1px;}
        .small-box .icon{color:#e1efeb!important;opacity:1!important;}
        .small-box.bg-aqua,.small-box.bg-green,.small-box.bg-yellow,.small-box.bg-red{background:#fff!important;}

        /* ---------------- EXPLANATION / TRUST ---------------- */
        .chart-explainer{
          margin:-8px 0 20px;padding:13px 16px;border-left:3px solid var(--accent);
          background:#fbfcfb;border-top:1px solid var(--line);border-right:1px solid var(--line);border-bottom:1px solid var(--line);
          border-radius:0 7px 7px 0;
        }
        .chart-explainer .ex-label{font-size:8px;text-transform:uppercase;letter-spacing:1.2px;color:var(--accent);font-weight:700;margin-bottom:4px;}
        .chart-explainer p{font-size:11px;color:#596660;line-height:1.7;margin:0;}
        .insight-card{
          background:var(--accent-soft);border:1px solid #d5e8e2;border-radius:9px;padding:16px 18px;margin:0 0 20px;
        }
        .insight-card .label{font-size:8px;text-transform:uppercase;letter-spacing:1.2px;color:var(--accent);font-weight:700;margin-bottom:5px;}
        .insight-card p{margin:0;color:#30433f;font-size:11.5px;line-height:1.75;}
        .method-note{font-size:10px;color:#7c8782;line-height:1.7;margin-top:-8px;margin-bottom:18px;}
        .method-note strong{color:#4e5d58;}
        .source-line{font-size:9px;color:#8a9490;margin-top:4px;}

        /* ---------------- TABLES / PLOTS ---------------- */
        .leaflet-container,.plotly{border-radius:7px;}
        .dataTables_wrapper{font-size:11px;}
        .dataTables_wrapper .dataTables_filter input{border:1px solid #d7dfdc!important;border-radius:5px!important;}
        .dataTables_wrapper .dataTables_paginate .paginate_button{font-size:10px!important;}
        .nav-tabs-custom{box-shadow:none;border:1px solid var(--line);border-radius:9px;}

        @media(max-width:767px){
          .content{padding:26px 18px 38px;}
          .page-title{font-size:29px;}
          .main-header .logo{width:100%!important;padding-left:66px!important;}
          .trust-strip{gap:10px;}
        }
      "))
    ),

    tabItems(
      tabItem(tabName="overview",
        div(class="page-kicker","GLOBAL HEALTH & ENVIRONMENT"),
        h1(class="page-title","Where health meets the environment"),
        p(class="page-desc","Dashboard ini membaca ketimpangan life expectancy antarnegara melalui lima lensa: pollution, renewable energy, income, education, dan health spending. Tujuannya sederhana: membuat pola global yang kompleks terasa cepat dibaca dan mudah dipertanggungjawabkan."),
        div(class="trust-strip",
            span(strong("Study period"), " 2014–2021"),
            span(strong("Unit of analysis"), " Country × Year"),
            span(strong("Source"), " Provided panel dataset"),
            span(strong("Reading rule"), " Association ≠ causation")
        ),
        div(class="control-panel",
          fluidRow(
            column(5, sliderInput("year","Tahun",min=min(df$Year,na.rm=TRUE),max=max(df$Year,na.rm=TRUE),value=min(max(df$Year,na.rm=TRUE),2021),step=1,sep="")),
            column(7, div(class="quick-guide",
              div(class="guide-title","Quick guide · cara membaca"),
              div(class="guide-text","Merah menunjukkan kondisi relatif lebih berat pada peta life expectancy, hijau menunjukkan renewable energy lebih tinggi, dan biru menunjukkan life expectancy lebih tinggi. Klik negara untuk melihat detail.")))
          )
        ),
        fluidRow(
          valueBoxOutput("kpi_countries",width=3),valueBoxOutput("kpi_le",width=3),valueBoxOutput("kpi_pol",width=3),valueBoxOutput("kpi_re",width=3)
        ),
        fluidRow(
          box(width=8,title="Life Expectancy · Global Overview",status="primary",solidHeader=FALSE,plotlyOutput("map_le",height="510px")),
          box(width=4,title="Highest & Lowest",status="primary",DTOutput("top_bottom"))
        ),
        div(class="chart-explainer",div(class="ex-label","Cara baca peta"),p("Warna yang lebih biru berarti life expectancy lebih tinggi, sedangkan merah menunjukkan nilai yang lebih rendah. Fokus pada pola antarwilayah, bukan hanya satu negara. Tabel di samping membantu melihat extreme values secara cepat.")),
        div(class="insight-card",div(class="label","What should you take away?"),p("Life expectancy remains globally unequal. Perbedaan ini muncul dalam konteks yang juga berbeda: pollution exposure, economic capacity, renewable energy, education, dan health investment.")),
        div(class="source-line","Source: panel dataset provided for this study. No source columns are modified by the application.")
      ),

      tabItem(tabName="environment",
        div(class="page-kicker","ENVIRONMENTAL BURDEN"),
        h1(class="page-title","The environmental health gap"),
        p(class="page-desc","Dua peta ini membaca environmental burden dari dua arah. PM2.5 menunjukkan exposure terhadap polusi udara, sedangkan renewable energy menunjukkan porsi energi terbarukan. Bersama-sama, keduanya memberi konteks lingkungan di balik perbedaan kesehatan."),
        div(class="trust-strip",span(strong("Lens 01")," PM2.5 exposure"),span(strong("Lens 02")," Renewable energy"),span(strong("Lens 03")," Pollution × health × wealth")),
        fluidRow(
          box(width=6,title="PM2.5 Exposure",plotlyOutput("map_pol",height="430px")),
          box(width=6,title="Renewable Energy Share",plotlyOutput("map_re",height="430px"))
        ),
        fluidRow(
          column(6,div(class="chart-explainer",div(class="ex-label","Cara baca · PM2.5"),p("Semakin tinggi PM2.5, semakin besar exposure terhadap particulate pollution. Peta ini membantu menemukan concentration of environmental burden antarnegara."))),
          column(6,div(class="chart-explainer",div(class="ex-label","Cara baca · renewable energy"),p("Nilai yang lebih tinggi berarti porsi renewable energy lebih besar. Ini bukan ukuran langsung kualitas udara, tetapi memberi konteks tentang energy transition.")))
        ),
        fluidRow(
          box(width=12,title="Pollution × Health × Wealth",p(style="color:#6f7782;font-size:11px;margin:0 0 10px;","X = PM2.5 · Y = life expectancy · Bubble size = GDP per capita · Color = region"),plotlyOutput("scatter_main",height="510px"))
        ),
        div(class="chart-explainer",div(class="ex-label","Cara baca scatter plot"),p("Jika titik cenderung bergerak turun dari kiri ke kanan, terdapat negative association antara PM2.5 dan life expectancy. Bubble yang lebih besar menunjukkan GDP per capita lebih tinggi. Garis tren adalah ringkasan pola, bukan bukti causal effect.")),
        div(class="insight-card",div(class="label","Why this matters"),p("Air pollution is not distributed evenly. Membandingkan pollution dengan income dan longevity membantu melihat apakah economic resources berjalan bersama perbedaan health outcomes."))
      ),

      tabItem(tabName="drivers",
        div(class="page-kicker","DRIVERS OF HEALTH"),
        h1(class="page-title","What is associated with longer life?"),
        p(class="page-desc","Pilih satu faktor untuk melihat hubungannya dengan life expectancy. Halaman ini menjawab lima hipotesis teoritis secara visual sebelum kita masuk ke statistical evidence."),
        div(class="trust-strip",span(strong("H1")," Pollution ↓"),span(strong("H2")," Renewable energy ↑"),span(strong("H3")," GDP ↑, diminishing"),span(strong("H4")," Health spending ↑"),span(strong("H5")," Education ↑")),
        div(class="control-panel",selectInput("driver","Faktor yang ingin dilihat",choices=c("Pollution / PM2.5"="pol","Renewable Energy"="re","GDP per Capita"="gdp","Health Expenditure"="he","School Enrolment"="se"),selected="pol")),
        fluidRow(box(width=12,title="Relationship Explorer",plotlyOutput("driver_scatter",height="530px"))),
        div(class="chart-explainer",div(class="ex-label","Cara baca relationship explorer"),p("Sumbu X adalah faktor yang dipilih dan sumbu Y adalah life expectancy. Titik menunjukkan negara. Garis tren membantu membaca arah hubungan: naik = positive association, turun = negative association. Pola ini bersifat descriptive.")),
        div(class="insight-card",div(class="label","Interpretation"),p("Visual evidence memberi gambaran awal. Untuk menilai apakah pola tetap terlihat setelah memperhitungkan country dan year effects, lanjutkan ke Statistical Evidence."))
      ),

      tabItem(tabName="temporal",
        div(class="page-kicker","TEMPORAL DYNAMICS"),
        h1(class="page-title","How the global picture changed"),
        p(class="page-desc","Periode analisis mengikuti study window 2014–2021. Peta dan trend chart dipakai bersama agar kita tidak hanya melihat snapshot, tetapi juga arah perubahan dari waktu ke waktu."),
        div(class="trust-strip",span(strong("Study window")," 2014–2021"),span(strong("View")," Year-by-year"),span(strong("Purpose")," Detect persistent patterns")),
        fluidRow(box(width=12,title="Life Expectancy Through Time",plotlyOutput("map_le_year",height="540px"))),
        div(class="chart-explainer",div(class="ex-label","Cara baca animated map"),p("Tekan play untuk melihat perubahan antar-tahun. Warna menunjukkan life expectancy pada masing-masing tahun. Perhatikan apakah pergeseran terlihat luas secara global atau hanya terkonsentrasi di wilayah tertentu.")),
        fluidRow(
          box(width=6,title="Global PM2.5 Trend",plotlyOutput("trend_pol",height="360px")),
          box(width=6,title="Global Life Expectancy Trend",plotlyOutput("trend_le",height="360px"))
        ),
        fluidRow(
          column(6,div(class="chart-explainer",div(class="ex-label","Cara baca · PM2.5 trend"),p("Garis menunjukkan rata-rata PM2.5 per tahun. Arah turun berarti average exposure menurun dalam periode tersebut."))),
          column(6,div(class="chart-explainer",div(class="ex-label","Cara baca · life expectancy trend"),p("Garis menunjukkan rata-rata life expectancy. Arah naik berarti rata-rata umur harapan hidup meningkat.")))
        ),
        div(class="insight-card",div(class="label","Why time matters"),p("Perubahan antar-tahun membantu membedakan kondisi yang persistent dari perubahan yang hanya muncul pada satu periode. Namun trend global tidak otomatis menjelaskan mekanisme kausal."))
      ),

      tabItem(tabName="policy",
        div(class="page-kicker","POLICY LENS"),
        h1(class="page-title","Environmental health efficiency"),
        p(class="page-desc","Satu visual untuk melihat empat dimensi sekaligus: pollution, life expectancy, health expenditure, dan renewable energy. Fokusnya adalah comparison, bukan membuat ranking kebijakan secara kausal."),
        div(class="trust-strip",span(strong("X")," PM2.5"),span(strong("Y")," Life expectancy"),span(strong("Size")," Health expenditure"),span(strong("Color")," Renewable energy")),
        fluidRow(box(width=12,title="Environmental Health Efficiency · Country Profiles",plotlyOutput("bubble_policy",height="540px"))),
        div(class="chart-explainer",div(class="ex-label","Cara baca bubble chart"),p("Profil yang berada lebih ke kanan memiliki PM2.5 lebih tinggi; yang lebih ke atas memiliki life expectancy lebih tinggi. Bubble besar berarti health expenditure lebih besar, sedangkan warna menunjukkan renewable energy share. Cari kombinasi profil yang menarik untuk dibandingkan.")),
        div(class="insight-card",div(class="label","Policy reading"),p("Negara dengan low pollution dan high life expectancy menjadi useful benchmark profiles. Tetapi benchmark bukan berarti causal proof: faktor institusional, demografis, dan faktor lain di luar model tetap dapat berperan.")),
        fluidRow(box(width=12,title="Five Drivers · At a Glance",htmlOutput("driver_cards")))
      ),

      tabItem(tabName="stats",
        div(class="page-kicker","STATISTICAL EVIDENCE"),
        h1(class="page-title","What does the panel model tell us?"),
        p(class="page-desc",
          "Bagian ini menerjemahkan hasil model ke bahasa yang lebih sederhana. Tujuannya bukan mencari angka yang paling besar, tetapi melihat apakah hubungan antara faktor lingkungan, ekonomi, sosial, dan kesehatan tetap terlihat setelah perbedaan antarnegara dan perubahan umum antar-tahun diperhitungkan."
        ),

        div(class="trust-strip",
          span(strong("Outcome")," Life expectancy"),
          span(strong("Predictors")," 5 health-related factors"),
          span(strong("Controls")," Country + Year"),
          span(strong("Reading")," Association, not causation")
        ),

        div(class="chart-explainer",
          div(class="ex-label","Sebelum membaca tabel"),
          p(
            strong("Life expectancy"),
            " adalah variabel yang ingin kita jelaskan. ",
            strong("Predictor"),
            " adalah faktor yang kita lihat hubungannya dengan life expectancy. ",
            strong("Coefficient"),
            " menunjukkan arah hubungan, sedangkan ",
            strong("p-value"),
            " menunjukkan seberapa kuat statistical evidence yang kita punya. ",
            "Model ini tidak membuktikan bahwa satu faktor menyebabkan faktor lain."
          )
        ),

        fluidRow(
          box(
            width=12,
            title="Variable dictionary · apa yang diukur dan bagaimana membacanya?",
            div(
              style="display:grid;grid-template-columns:repeat(auto-fit,minmax(220px,1fr));gap:10px;padding:4px 0 2px;",
              div(style="padding:13px 14px;border:1px solid #e1e7e4;border-radius:8px;",
                  strong(style="font-size:12px;color:#102c2a;","Life expectancy (LE)"),
                  p(style="margin:5px 0 0;font-size:11px;color:#68746f;","Harapan hidup rata-rata. Ini adalah outcome yang ingin dijelaskan oleh model.")),
              div(style="padding:13px 14px;border:1px solid #e1e7e4;border-radius:8px;",
                  strong(style="font-size:12px;color:#102c2a;","PM2.5 exposure"),
                  p(style="margin:5px 0 0;font-size:11px;color:#68746f;","Paparan polusi udara partikulat halus. Satuan mengikuti dataset; semakin tinggi nilainya berarti paparan polusi lebih besar.")),
              div(style="padding:13px 14px;border:1px solid #e1e7e4;border-radius:8px;",
                  strong(style="font-size:12px;color:#102c2a;","Renewable energy"),
                  p(style="margin:5px 0 0;font-size:11px;color:#68746f;","Persentase/shares energi terbarukan dalam konsumsi energi. Nilai lebih tinggi berarti porsi energi terbarukan lebih besar.")),
              div(style="padding:13px 14px;border:1px solid #e1e7e4;border-radius:8px;",
                  strong(style="font-size:12px;color:#102c2a;","GDP per capita"),
                  p(style="margin:5px 0 0;font-size:11px;color:#68746f;","Pendapatan ekonomi per orang. Model memakai log GDP dan kuadrat log GDP untuk mengecek kemungkinan diminishing returns.")),
              div(style="padding:13px 14px;border:1px solid #e1e7e4;border-radius:8px;",
                  strong(style="font-size:12px;color:#102c2a;","Health expenditure"),
                  p(style="margin:5px 0 0;font-size:11px;color:#68746f;","Pengeluaran kesehatan per orang. Nilai lebih tinggi berarti belanja kesehatan per capita lebih besar.")),
              div(style="padding:13px 14px;border:1px solid #e1e7e4;border-radius:8px;",
                  strong(style="font-size:12px;color:#102c2a;","School enrolment"),
                  p(style="margin:5px 0 0;font-size:11px;color:#68746f;","Tingkat partisipasi/enrolment pendidikan. Nilai lebih tinggi berarti partisipasi pendidikan lebih besar."))
            )
          )
        ),

        fluidRow(
          box(
            width=12,
            title="Fixed-effects panel regression · hasil model",
            p(style="color:#6f7782;font-size:11px;margin:0 0 10px;",
              "Outcome = life expectancy. Model menguji PM2.5, renewable energy, GDP, health expenditure, dan school enrolment sambil mengontrol country + year fixed effects."
            ),
            DTOutput("reg_table")
          )
        ),

        div(class="chart-explainer",
          div(class="ex-label","Cara membaca hasil"),
          p(
            strong("Coefficient positif"),
            " berarti predictor berkaitan dengan life expectancy yang lebih tinggi, sedangkan ",
            strong("coefficient negatif"),
            " menunjukkan arah sebaliknya. ",
            strong("P-value kecil"),
            " berarti data memberikan statistical evidence yang lebih kuat terhadap adanya hubungan dalam model. ",
            strong("Significant bukan berarti causal.")
          )
        ),

        div(class="insight-card",
          div(class="label","Interpretasi utama"),
          p(
            "Jangan membaca tabel ini sebagai daftar 'penyebab' umur panjang. ",
            "Yang kita baca adalah hubungan conditional setelah perbedaan tetap antarnegara dan perubahan umum antar-tahun diperhitungkan. ",
            "Karena itu, hasil yang berlawanan dengan hipotesis teoritis tetap merupakan temuan yang valid dan perlu dijelaskan, bukan disembunyikan."
          )
        ),

        div(style="margin-top:14px;", uiOutput("stat_interpretation")),

        div(class="insight-card",
          div(class="label","Trust note"),
          p(
            "Model statistik melengkapi visualisasi, bukan menggantikannya. ",
            "Hasil ini berasal dari observational panel data, sehingga interpretasinya dibatasi pada association dan statistical evidence."
          )
        )
      ),

      tabItem(tabName="data",
        div(class="page-kicker","DATA EXPLORER"),
        h1(class="page-title","Explore the underlying data"),
        p(class="page-desc","Gunakan tabel ini untuk memeriksa observasi dasar yang menjadi sumber seluruh visualisasi. Dataset sumber tidak diubah oleh aplikasi."),
        div(class="trust-strip",span(strong("Rows")," 1,390*"),span(strong("Columns")," 9*"),span(strong("Unit")," Country × Year"),span(strong("Period")," 2014–2021 study window")),
        fluidRow(box(width=12,title="Panel Dataset · Source View",DTOutput("data_table"))),
        div(class="method-note","* Angka rows/columns mengikuti dataset yang dimuat. Study window dashboard mengikuti brief penelitian dan tidak mengubah file sumber."))
    )
  )
)

server <- function(input, output, session) {

  # ----------------------------------------------------------
  # OVERVIEW DATA
  # ----------------------------------------------------------
  overview_data <- reactive({
    df %>% filter(Year == input$year)
  })

  output$kpi_countries <- renderValueBox({
    valueBox(
      value = n_distinct(overview_data()$Country),
      subtitle = "Countries",
      icon = icon("globe"),
      color = "aqua"
    )
  })

  output$kpi_le <- renderValueBox({
    valueBox(
      value = paste0(fmt_num(safe_mean(overview_data()$le), 1), " yrs"),
      subtitle = "Average Life Expectancy",
      icon = icon("heart"),
      color = "green"
    )
  })

  output$kpi_pol <- renderValueBox({
    valueBox(
      value = fmt_num(safe_mean(overview_data()$pol), 1),
      subtitle = "Average PM2.5",
      icon = icon("cloud"),
      color = "red"
    )
  })

  output$kpi_re <- renderValueBox({
    valueBox(
      value = paste0(fmt_num(safe_mean(overview_data()$re), 1), "%"),
      subtitle = "Average Renewable Energy",
      icon = icon("leaf"),
      color = "yellow"
    )
  })

  # ----------------------------------------------------------
  # GENERIC WORLD MAP FUNCTION
  # ----------------------------------------------------------
  make_map <- function(dat, variable, title, colorscale = "Viridis") {

    dat <- dat %>%
      filter(!is.na(iso3), iso3 != "", !is.na(.data[[variable]]))

    plot_ly(
      dat,
      type = "choropleth",
      locations = ~iso3,
      z = as.formula(paste0("~", variable)),
      text = ~paste0(
        "<b>", Country, "</b>",
        "<br>Year: ", Year,
        "<br>Value: ", round(.data[[variable]], 2)
      ),
      hoverinfo = "text",
      colorscale = colorscale,
      marker = list(line = list(color = "white", width = 0.3))
    ) %>%
      layout(
        title = list(text = title),
        geo = list(
          showframe = FALSE,
          showcoastlines = TRUE,
          projection = list(type = "natural earth"),
          bgcolor = "rgba(0,0,0,0)"
        ),
        margin = list(l = 0, r = 0, b = 0, t = 45)
      )
  }

  # ----------------------------------------------------------
  # LIFE EXPECTANCY MAP
  # ----------------------------------------------------------
  output$map_le <- renderPlotly({

    dat <- overview_data() %>%
      filter(!is.na(iso3), iso3 != "", !is.na(le))

    p <- plot_ly(
      dat,
      type = "choropleth",
      locations = ~iso3,
      z = ~le,
      text = ~paste0(
        "<b>", Country, "</b>",
        "<br>Life expectancy: ", round(le, 2), " years",
        "<br>PM2.5: ", round(pol, 2),
        "<br>Renewable energy: ", round(re, 2), "%",
        "<br>GDP/capita: ", dollar(gdp, accuracy = 1)
      ),
      hoverinfo = "text",
      colorscale = list(
        c(0, "#8B0000"),
        c(0.25, "#D95F59"),
        c(0.5, "#F2E5B8"),
        c(0.75, "#6BAED6"),
        c(1, "#08306B")
      ),
      marker = list(line = list(color = "white", width = 0.35))
    ) %>%
      layout(
        title = list(
          text = paste0(
            "Life Expectancy, ", input$year,
            "<br><sup>Lower = red | Higher = blue</sup>"
          )
        ),
        geo = list(
          showframe = FALSE,
          showcoastlines = TRUE,
          projection = list(type = "natural earth"),
          bgcolor = "rgba(0,0,0,0)"
        ),
        margin = list(l = 0, r = 0, b = 0, t = 60)
      )

    # Top 5 and bottom 5 are displayed separately in the table.
    p
  })

  # ----------------------------------------------------------
  # RANKING TABLE
  # ----------------------------------------------------------
  output$top_bottom <- renderDT({

    dat <- overview_data() %>%
      filter(!is.na(le)) %>%
      select(Country, le) %>%
      arrange(desc(le))

    top5 <- dat %>%
      slice_head(n = 5) %>%
      mutate(Group = "TOP 5")

    bottom5 <- dat %>%
      slice_tail(n = 5) %>%
      arrange(le) %>%
      mutate(Group = "BOTTOM 5")

    bind_rows(top5, bottom5) %>%
      select(Group, Country, le) %>%
      mutate(le = round(le, 2)) %>%
      datatable(
        rownames = FALSE,
        colnames = c("Group", "Country", "Life expectancy"),
        options = list(
          dom = "t",
          pageLength = 10
        )
      )
  })

  # ----------------------------------------------------------
  # ENVIRONMENTAL MAPS
  # ----------------------------------------------------------
  output$map_pol <- renderPlotly({
    make_map(
      overview_data(),
      "pol",
      paste0("PM2.5 Exposure — ", input$year),
      "Reds"
    )
  })

  output$map_re <- renderPlotly({
    make_map(
      overview_data(),
      "re",
      paste0("Renewable Energy Share — ", input$year),
      "Greens"
    )
  })

  output$overview_insight <- renderText({

    dat <- overview_data()

    avg_le <- safe_mean(dat$le)
    avg_pol <- safe_mean(dat$pol)
    avg_re <- safe_mean(dat$re)

    paste0(
      "In ", input$year, ", the dataset contains ",
      n_distinct(dat$Country), " countries. ",
      "Average life expectancy is ", fmt_num(avg_le, 1),
      " years, while average PM2.5 exposure is ",
      fmt_num(avg_pol, 1),
      " and renewable energy share is ",
      fmt_num(avg_re, 1),
      "%. These figures provide a snapshot of global differences in health ",
      "and environmental conditions."
    )
  })

  # ----------------------------------------------------------
  # POLLUTION SCATTER
  # ----------------------------------------------------------
  output$scatter_main <- renderPlotly({

    dat <- df %>%
      filter(
        Year == input$year,
        !is.na(pol),
        !is.na(le),
        !is.na(gdp)
      )

    p <- ggplot(
      dat,
      aes(
        x = pol,
        y = le,
        size = gdp,
        color = Region,
        text = paste0(
          "<b>", Country, "</b>",
          "<br>PM2.5: ", round(pol, 2),
          "<br>Life expectancy: ", round(le, 2),
          "<br>GDP/capita: ", dollar(gdp, accuracy = 1),
          "<br>Region: ", Region
        )
      )
    ) +
      geom_point(alpha = 0.70) +
      geom_smooth(
        aes(group = 1),
        method = "lm",
        se = TRUE,
        color = "black",
        linewidth = 0.8
      ) +
      scale_size_continuous(
        labels = dollar_format(),
        range = c(3, 18)
      ) +
      labs(
        x = "PM2.5 Exposure",
        y = "Life Expectancy (years)",
        size = "GDP per capita",
        color = "Region",
        title = paste0(
          "Pollution–Income–Health Nexus, ",
          input$year
        )
      ) +
      theme_minimal(base_size = 13)

    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h"))
  })

  # ----------------------------------------------------------
  # DRIVER SCATTER
  # ----------------------------------------------------------
  driver_labels <- c(
    pol = "PM2.5 Exposure",
    re = "Renewable Energy Share",
    gdp = "GDP per Capita",
    he = "Health Expenditure per Capita",
    se = "School Enrolment"
  )

  output$driver_scatter <- renderPlotly({

    v <- input$driver

    dat <- df %>%
      filter(
        Year == input$year,
        !is.na(.data[[v]]),
        !is.na(le)
      )

    p <- ggplot(
      dat,
      aes(
        x = .data[[v]],
        y = le,
        color = Region,
        text = paste0(
          "<b>", Country, "</b>",
          "<br>", driver_labels[[v]], ": ",
          round(.data[[v]], 2),
          "<br>Life expectancy: ", round(le, 2)
        )
      )
    ) +
      geom_point(alpha = 0.65, size = 3) +
      geom_smooth(
        aes(group = 1),
        method = "lm",
        se = TRUE,
        color = "black",
        linewidth = 0.9
      ) +
      labs(
        x = driver_labels[[v]],
        y = "Life Expectancy (years)",
        color = "Region",
        title = paste0(
          driver_labels[[v]],
          " vs Life Expectancy — ",
          input$year
        )
      ) +
      theme_minimal(base_size = 13)

    ggplotly(p, tooltip = "text")
  })

  # ----------------------------------------------------------
  # HYPOTHESIS TABLE
  # ----------------------------------------------------------
  output$hypothesis_table <- renderDT({

    data.frame(
      Hypothesis = c(
        "H1",
        "H2",
        "H3",
        "H4",
        "H5"
      ),
      Theoretical_relationship = c(
        "Higher PM2.5 → lower life expectancy",
        "Higher renewable energy → higher life expectancy",
        "Higher GDP → higher life expectancy, with diminishing effect",
        "Higher health expenditure → higher life expectancy",
        "Higher school enrolment → higher life expectancy"
      ),
      Variable = c(
        "pol",
        "re",
        "gdp",
        "he",
        "se"
      ),
      Expected_sign = c(
        "Negative",
        "Positive",
        "Positive; GDP² negative",
        "Positive",
        "Positive"
      )
    ) %>%
      datatable(
        rownames = FALSE,
        options = list(
          pageLength = 5,
          dom = "t"
        )
      )
  })

  # ----------------------------------------------------------
  # POLICY / DRIVER CARDS
  # ----------------------------------------------------------
  output$driver_cards <- renderUI({
    cards <- list(
      list(title="Pollution", var="PM2.5", desc="Exposure yang lebih tinggi diharapkan berkaitan dengan life expectancy yang lebih rendah."),
      list(title="Renewable Energy", var="Renewable energy", desc="Porsi energi terbarukan yang lebih tinggi diharapkan berjalan bersama environmental health yang lebih baik."),
      list(title="Income", var="GDP per capita", desc="Pendapatan yang lebih tinggi umumnya berkaitan dengan longevity, dengan potensi diminishing returns."),
      list(title="Education", var="School enrolment", desc="Partisipasi pendidikan yang lebih tinggi dapat mendukung health literacy dan long-term health outcomes."),
      list(title="Health Spending", var="Health expenditure", desc="Investasi kesehatan yang lebih besar diharapkan berkaitan dengan life expectancy yang lebih tinggi.")
    )

    div(
      style="display:grid;grid-template-columns:repeat(auto-fit,minmax(210px,1fr));gap:12px;",
      lapply(cards, function(x){
        div(
          style="border:1px solid #dfe5e2;border-radius:9px;padding:16px 17px;background:#fff;",
          div(style="font-size:10px;text-transform:uppercase;letter-spacing:1px;color:#0d5b50;font-weight:700;", x$title),
          div(style="font-size:13px;font-weight:700;color:#24322f;margin:7px 0 6px;", x$var),
          div(style="font-size:11px;line-height:1.65;color:#68746f;", x$desc)
        )
      })
    )
  })

  # ----------------------------------------------------------
  # TEMPORAL LIFE EXPECTANCY
  # ----------------------------------------------------------
  output$trend_le <- renderPlotly({

    dat <- df %>%
      group_by(Year) %>%
      summarise(
        Life_Expectancy = safe_mean(le),
        .groups = "drop"
      )

    p <- ggplot(
      dat,
      aes(
        x = Year,
        y = Life_Expectancy,
        text = paste0(
          "Year: ", Year,
          "<br>Average life expectancy: ",
          round(Life_Expectancy, 2)
        )
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      labs(
        x = "Year",
        y = "Average Life Expectancy (years)",
        title = "Global Average Life Expectancy"
      ) +
      scale_x_continuous(breaks = year_min:year_max) +
      theme_minimal(base_size = 13)

    ggplotly(p, tooltip = "text")
  })

  # ----------------------------------------------------------
  # TEMPORAL ENVIRONMENT
  # ----------------------------------------------------------
  output$trend_pol <- renderPlotly({

    dat <- df %>%
      group_by(Year) %>%
      summarise(
        PM25 = safe_mean(pol),
        Renewable = safe_mean(re),
        .groups = "drop"
      ) %>%
      pivot_longer(
        cols = c(PM25, Renewable),
        names_to = "Indicator",
        values_to = "Value"
      )

    p <- ggplot(
      dat,
      aes(
        x = Year,
        y = Value,
        color = Indicator,
        text = paste0(
          "Year: ", Year,
          "<br>Indicator: ", Indicator,
          "<br>Value: ", round(Value, 2)
        )
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2.8) +
      facet_wrap(~Indicator, scales = "free_y", ncol = 2) +
      labs(
        x = "Year",
        y = "Average value",
        title = "Environmental Indicators Over Time"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")

    ggplotly(p, tooltip = "text")
  })

  # ----------------------------------------------------------
  # TEMPORAL MAP
  # ----------------------------------------------------------
  output$map_le_year <- renderPlotly({

    dat <- df %>%
      filter(!is.na(iso3), iso3 != "", !is.na(le))

    plot_ly(
      dat,
      type = "choropleth",
      locations = ~iso3,
      z = ~le,
      frame = ~Year,
      text = ~paste0(
        "<b>", Country, "</b>",
        "<br>Year: ", Year,
        "<br>Life expectancy: ", round(le, 2)
      ),
      hoverinfo = "text",
      colorscale = list(
        c(0, "#8B0000"),
        c(0.25, "#D95F59"),
        c(0.5, "#F2E5B8"),
        c(0.75, "#6BAED6"),
        c(1, "#08306B")
      ),
      marker = list(line = list(color = "white", width = 0.25))
    ) %>%
      layout(
        title = "Life Expectancy Through Time",
        geo = list(
          showframe = FALSE,
          showcoastlines = TRUE,
          projection = list(type = "natural earth")
        ),
        margin = list(l = 0, r = 0, b = 0, t = 45)
      ) %>%
      animation_opts(
        frame = 1000,
        transition = 500,
        redraw = FALSE
      )
  })

  # ----------------------------------------------------------
  # POLICY BUBBLE
  # ----------------------------------------------------------
  output$bubble_policy <- renderPlotly({

    dat <- df %>%
      filter(
        Year == input$year,
        !is.na(pol),
        !is.na(le),
        !is.na(he),
        !is.na(re)
      )

    p <- ggplot(
      dat,
      aes(
        x = pol,
        y = le,
        size = he,
        color = re,
        text = paste0(
          "<b>", Country, "</b>",
          "<br>PM2.5: ", round(pol, 2),
          "<br>Life expectancy: ", round(le, 2),
          "<br>Health expenditure: ", round(he, 2),
          "<br>Renewable energy: ", round(re, 2), "%"
        )
      )
    ) +
      geom_point(alpha = 0.70) +
      scale_size_continuous(
        range = c(3, 22),
        labels = comma
      ) +
      scale_color_viridis_c(
        option = "viridis",
        name = "Renewable\nenergy (%)"
      ) +
      labs(
        x = "PM2.5 Exposure",
        y = "Life Expectancy (years)",
        size = "Health expenditure",
        title = paste0(
          "Environmental Health Efficiency — ",
          input$year
        )
      ) +
      theme_minimal(base_size = 13)

    ggplotly(p, tooltip = "text")
  })

  output$policy_insight <- renderText({

    dat <- df %>%
      filter(
        Year == input$year,
        !is.na(pol),
        !is.na(le),
        !is.na(re)
      )

    if (nrow(dat) == 0) {
      return("No complete observations are available for this year.")
    }

    low_poll_high_le <- dat %>%
      filter(
        pol <= median(pol, na.rm = TRUE),
        le >= median(le, na.rm = TRUE)
      )

    paste0(
      "In ", input$year, ", ",
      nrow(low_poll_high_le),
      " countries fall into the combined profile of below-median PM2.5 ",
      "and above-median life expectancy. Bubble size represents health ",
      "expenditure, while color represents renewable energy share. ",
      "This visualization is descriptive and should not be interpreted as ",
      "causal evidence by itself."
    )
  })

  # ----------------------------------------------------------
  # PANEL REGRESSION
  # ----------------------------------------------------------
  regression_model <- reactive({

    model_data <- df %>%
      filter(
        complete.cases(
          le, pol, re, gdp, he, se, Country, Year
        )
      ) %>%
      mutate(
        log_gdp = log(pmax(gdp, 1))
      )

    # Country + year fixed effects using base R.
    # This avoids requiring an additional panel-regression package.
    lm(
      le ~ pol + re + log_gdp + I(log_gdp^2) + he + se +
        factor(Country) + factor(Year),
      data = model_data
    )
  })

  output$reg_table <- renderDT({

    model <- regression_model()

    ct <- as.data.frame(
      summary(model)$coefficients,
      stringsAsFactors = FALSE
    )

    ct$Variable <- rownames(ct)
    rownames(ct) <- NULL

    names(ct) <- c(
      "Coefficient",
      "Std. Error",
      "t value",
      "p-value",
      "Variable"
    )

    # Keep only the substantive predictors, not country/year fixed-effect dummies.
    ct <- ct %>%
      filter(
        Variable %in% c(
          "pol", "re", "log_gdp", "I(log_gdp^2)", "he", "se"
        )
      )

    ct %>%
      select(
        Variable,
        Coefficient,
        `Std. Error`,
        `t value`,
        `p-value`
      ) %>%
      mutate(
        Variable = recode(
          Variable,
          pol = "PM2.5 exposure (air pollution)",
          re = "Renewable energy share",
          log_gdp = "GDP per capita (log)",
          `I(log_gdp^2)` = "GDP per capita squared (log²)",
          he = "Health expenditure per capita",
          se = "School enrolment"
        ),
        Coefficient = round(Coefficient, 5),
        `Std. Error` = round(`Std. Error`, 5),
        `t value` = round(`t value`, 3),
        `p-value` = format.pval(`p-value`, digits = 3, eps = 0.001)
      ) %>%
      datatable(
        rownames = FALSE,
        options = list(
          pageLength = 10,
          dom = "t"
        )
      )
  })

  output$regression_insight <- renderText({

    model <- regression_model()
    ct <- as.data.frame(coeftable(model))

    get_coef <- function(name) {
      if (name %in% rownames(ct)) {
        return(ct[name, "Estimate"])
      }
      NA_real_
    }

    get_p <- function(name) {
      if (name %in% rownames(ct)) {
        return(ct[name, "Pr(>|t|)"])
      }
      NA_real_
    }

    b_pol <- get_coef("pol")
    p_pol <- get_p("pol")
    b_re <- get_coef("re")
    p_re <- get_p("re")
    b_he <- get_coef("he")
    p_he <- get_p("he")
    b_se <- get_coef("se")
    p_se <- get_p("se")
    b_gdp2 <- get_coef("I(log_gdp^2)")

    paste0(
      "The fixed-effects model controls for time-invariant country ",
      "characteristics and common year effects. ",
      "PM2.5 has an estimated coefficient of ",
      round(b_pol, 4),
      " (p = ",
      format.pval(p_pol, digits = 3),
      "), while renewable energy has an estimated coefficient of ",
      round(b_re, 4),
      " (p = ",
      format.pval(p_re, digits = 3),
      "). ",
      "Health expenditure and school enrolment coefficients are ",
      round(b_he, 4), " and ", round(b_se, 4),
      ", respectively. ",
      "The GDP-squared coefficient is ",
      round(b_gdp2, 4),
      "; a negative value is consistent with diminishing returns ",
      "to income. These are associations, not causal effects."
    )
  })

  # ----------------------------------------------------------
  # PLAIN-LANGUAGE STATISTICAL INTERPRETATION
  # ----------------------------------------------------------
  output$stat_interpretation <- renderUI({

    model <- regression_model()
    coef_df <- as.data.frame(summary(model)$coefficients, stringsAsFactors = FALSE)
    coef_df$Variable <- rownames(coef_df)
    rownames(coef_df) <- NULL
    names(coef_df)[1:4] <- c("Coefficient","Std. Error","t value","p-value")

    coef_df <- coef_df %>%
      filter(Variable %in% c("pol","re","log_gdp","I(log_gdp^2)","he","se"))

    get_row <- function(v) {
      x <- coef_df[coef_df$Variable == v, , drop = FALSE]
      if (nrow(x) == 0) return(NULL)
      x[1, ]
    }

    fmt_p <- function(x) {
      if (is.null(x)) return("NA")
      if (x < 0.001) "<0.001" else sprintf("%.4f", x)
    }

    fmt_b <- function(x) sprintf("%0.5f", x)

    pol <- get_row("pol")
    re  <- get_row("re")
    lg  <- get_row("log_gdp")
    lg2 <- get_row("I(log_gdp^2)")
    he  <- get_row("he")
    se  <- get_row("se")

    interpretation_card <- function(title, code, definition, result, meaning, verdict) {
      div(
        style="padding:18px 0;border-top:1px solid #e1e7e4;",
        div(
          style="display:flex;justify-content:space-between;align-items:flex-start;gap:16px;",
          div(
            strong(style="font-size:13px;color:#102c2a;", title),
            p(style="margin:4px 0 0;font-size:10px;color:#7a8580;",
              paste0("Dataset variable: ", code))
          ),
          span(
            style="font-size:10px;font-weight:700;letter-spacing:.6px;color:#0d5b50;text-transform:uppercase;",
            verdict
          )
        ),
        p(style="margin:10px 0 5px;font-size:11px;color:#5f6d68;", definition),
        p(style="margin:0 0 7px;font-size:11.5px;line-height:1.7;color:#30433f;",
          strong("Hasil model. "), result),
        p(style="margin:0;font-size:11.5px;line-height:1.7;color:#30433f;",
          strong("Artinya. "), meaning)
      )
    }

    pol_b <- pol$Coefficient
    pol_p <- pol$`p-value`
    re_b <- re$Coefficient
    re_p <- re$`p-value`
    lg_b <- lg$Coefficient
    lg_p <- lg$`p-value`
    lg2_b <- lg2$Coefficient
    lg2_p <- lg2$`p-value`
    he_b <- he$Coefficient
    he_p <- he$`p-value`
    se_b <- se$Coefficient
    se_p <- se$`p-value`

    cards <- tagList(

      interpretation_card(
        "PM2.5 exposure",
        "pol",
        "Paparan polusi udara partikulat halus. Hipotesis teoritis: semakin tinggi paparan PM2.5, semakin rendah life expectancy.",
        paste0(
          "Coefficient = ", fmt_b(pol_b), " dan p-value = ", fmt_p(pol_p),
          ". Arahnya negatif, tetapi p-value jauh di atas 0.05."
        ),
        paste0(
          "Secara arah, kenaikan PM2.5 berkaitan dengan sedikit penurunan life expectancy. ",
          "Namun, data pada model ini belum memberikan statistical evidence yang cukup untuk membedakan hubungan tersebut dari nol. ",
          "Jadi kita tidak boleh menyimpulkan bahwa PM2.5 terbukti menurunkan life expectancy dalam spesifikasi ini."
        ),
        "Belum cukup bukti"
      ),

      interpretation_card(
        "Renewable energy share",
        "re",
        "Proporsi energi terbarukan dalam konsumsi energi. Hipotesis teoritis mengharapkan hubungan positif dengan life expectancy.",
        paste0(
          "Coefficient = ", fmt_b(re_b), " dan p-value ", fmt_p(re_p),
          ". Hubungannya negatif dan statistically significant."
        ),
        paste0(
          "Dalam model, kenaikan 1 unit renewable energy share berkaitan dengan penurunan sekitar ",
          sprintf("%.5f", abs(re_b)), " unit life expectancy, dengan variabel lain dan fixed effects diperhitungkan. ",
          "Arah ini berlawanan dengan hipotesis teoritis. ",
          "Ini adalah hasil empiris dari model, bukan bukti bahwa renewable energy menyebabkan life expectancy turun. ",
          "Perbedaan ini dapat muncul karena karakteristik negara, komposisi energi, periode pengamatan, atau faktor lain yang tidak tertangkap sepenuhnya oleh model."
        ),
        "Signifikan · berlawanan hipotesis"
      ),

      interpretation_card(
        "GDP per capita",
        "log_gdp + log_gdp²",
        "Pendapatan ekonomi per orang. GDP dimasukkan dalam bentuk log dan kuadrat log untuk menguji kemungkinan diminishing returns, yaitu tambahan income yang efeknya makin kecil pada tingkat pendapatan tinggi.",
        paste0(
          "Coefficient log GDP = ", fmt_b(lg_b), " (p = ", fmt_p(lg_p),
          ") dan coefficient log GDP² = ", fmt_b(lg2_b),
          " (p = ", fmt_p(lg2_p), "). Keduanya tidak significant pada level 5%."
        ),
        paste0(
          "Model ini belum memberikan cukup statistical evidence bahwa pola hubungan GDP dan life expectancy yang diuji benar-benar berbeda dari nol. ",
          "Karena kedua komponen GDP tidak significant, hipotesis bahwa income berhubungan positif dengan life expectancy dengan efek yang semakin melemah pada income tinggi ",
          "tidak memperoleh dukungan kuat dari spesifikasi model ini."
        ),
        "Belum cukup bukti"
      ),

      interpretation_card(
        "Health expenditure per capita",
        "he",
        "Pengeluaran kesehatan per kapita. Hipotesis teoritis mengharapkan hubungan positif karena investasi kesehatan seharusnya mendukung outcome kesehatan.",
        paste0(
          "Coefficient = ", fmt_b(he_b), " dan p-value ", fmt_p(he_p),
          ". Hubungannya negatif dan statistically significant."
        ),
        paste0(
          "Dalam dataset ini, kenaikan 1 unit health expenditure berkaitan dengan penurunan sekitar ",
          sprintf("%.5f", abs(he_b)), " unit life expectancy, conditional pada variabel lain dan fixed effects. ",
          "Arah ini berlawanan dengan hipotesis teoritis. ",
          "Karena data bersifat observational, hasil tersebut tidak berarti bahwa meningkatkan pengeluaran kesehatan akan menurunkan harapan hidup. ",
          "Hubungan negatif dapat mencerminkan reverse causality atau fakta bahwa negara dengan kebutuhan kesehatan lebih berat justru mengeluarkan lebih banyak untuk kesehatan."
        ),
        "Signifikan · berlawanan hipotesis"
      ),

      interpretation_card(
        "School enrolment",
        "se",
        "Tingkat partisipasi pendidikan. Hipotesis teoritis mengharapkan hubungan positif dengan life expectancy.",
        paste0(
          "Coefficient = ", fmt_b(se_b), " dan p-value = ", fmt_p(se_p),
          ". Hubungannya positif dan statistically significant."
        ),
        paste0(
          "Secara sederhana, kenaikan 1 unit school enrolment berkaitan dengan kenaikan sekitar ",
          sprintf("%.5f", se_b), " unit life expectancy, setelah variabel lain serta country dan year fixed effects diperhitungkan. ",
          "Arah ini sejalan dengan hipotesis teoritis. ",
          "Jadi, dibandingkan variabel lain dalam model, school enrolment memberikan evidence yang mendukung adanya hubungan positif dengan life expectancy."
        ),
        "Signifikan · sejalan hipotesis"
      )
    )

    div(
      style="background:#ffffff;border:1px solid #dfe5e2;border-radius:9px;padding:6px 22px 12px;",
      div(
        style="padding:14px 0 6px;",
        div(style="font-size:10px;text-transform:uppercase;letter-spacing:1.4px;color:#0d5b50;font-weight:700;",
            "Interpretasi per variabel"),
        p(style="margin:7px 0 0;font-size:11px;line-height:1.65;color:#68746f;",
          "Baca bagian ini setelah melihat tabel. Setiap card menjawab tiga pertanyaan: variabel ini apa, apa hasil modelnya, dan apa arti hasil tersebut terhadap hipotesis.")
      ),
      cards
    )
  })

  # ----------------------------------------------------------
  # DATA TABLE
  # ----------------------------------------------------------
  output$data_table <- renderDT({

    datatable(
      raw,
      rownames = FALSE,
      filter = "top",
      extensions = "Buttons",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel")
      )
    )
  })
}

# ------------------------------------------------------------
# 5. RUN APP
# ------------------------------------------------------------
shinyApp(ui = ui, server = server)
