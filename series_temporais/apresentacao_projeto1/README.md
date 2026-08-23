# Template de Apresentação — UEPB Estatística

Template Quarto (RevealJS) que replica fielmente o design visual dos slides da Graduação em Estatística da UEPB.

---

## Estrutura dos Arquivos

```
estatistica-template/
├── apresentacao.qmd        ← Arquivo principal (edite aqui)
├── uepb-estatistica.scss   ← Tema CSS completo (cores, fontes, layouts)
├── svg-elementos.html      ← Biblioteca de elementos SVG reutilizáveis
└── README.md               ← Este arquivo
```

---

## Como Usar

### 1. Pré-requisitos

Instale o [Quarto](https://quarto.org/docs/get-started/):

```bash
# macOS
brew install quarto

# Windows — baixe o instalador em https://quarto.org

# Linux (Ubuntu/Debian)
wget https://github.com/quarto-dev/quarto-cli/releases/latest/download/quarto-linux-amd64.deb
sudo dpkg -i quarto-linux-amd64.deb
```

### 2. Renderizar a Apresentação

```bash
cd estatistica-template
quarto render apresentacao.qmd
```

Isso gera `apresentacao.html` — abra no navegador.

Para visualização ao vivo enquanto edita:

```bash
quarto preview apresentacao.qmd
```

---

## Personalização

### Dados do Estudante (Slide Capa)

No `apresentacao.qmd`, localize o slide de capa e edite:

```html
<span class="student-name">SEU NOME AQUI</span>
<span class="student-course">GRADUAÇÃO EM ESTATÍSTICA</span>
<!-- e -->
MAIO · 2024  →  MÊS · ANO
```

### E-mail e Campus (Slide Obrigado)

```html
UEPB — CAMPUS I        →  seu campus
JOAO.PESSOA@UEPB.EDU.BR  →  seu e-mail
```

### Título da Apresentação (YAML)

```yaml
---
title: "Seu Título Aqui"
---
```

---

## O "A" Especial nos Títulos

O design original usa um triângulo (△) no lugar do "A" em palavras de destaque.  
No template, use o caractere **`&#9651;`** (triângulo Unicode) com a classe `.delta-a`:

```html
<!-- Correto: -->
ESTAT<span class="delta-a">&#9651;</span>STIC<span class="delta-a">&#9651;</span>

<!-- Em outros títulos: -->
T<span class="delta-a">&#9651;</span>BELAS
PRINCIP<span class="delta-a">&#9651;</span>IS CONCLUSÕES
OBRIG<span class="delta-a">&#9651;</span>DO!
```

O CSS `.delta-a` aplica a cor azul (`#2563eb`) automaticamente.

---

## Adicionar Novos Slides

Copie o padrão de qualquer slide existente. Todo slide usa:

```html
## {.nome-do-slide}

```{=html}
<div class="slide-inner">
  
  <!-- Logo UEPB (canto sup dir) -->
  <div class="slide-logo"> ... </div>

  <!-- Heading do slide -->
  <div class="z2">
    <h2 class="slide-heading">TÍTULO DO SLIDE</h2>
    <div class="slide-heading-line"></div>
  </div>

  <!-- Conteúdo principal aqui -->
  <div class="z2"> ... </div>

  <!-- Footer -->
  <div class="slide-footer-bar">
    <span class="footer-title">Graduação em Estatística</span>
  </div>

  <!-- Número decorativo (mude conforme o slide) -->
  <div class="slide-num-bg">10</div>

</div>
```
```

---

## Layouts Disponíveis (classes CSS)

| Classe | Uso |
|--------|-----|
| `.slide-inner` | Container padrão de todo slide |
| `.slide-heading` | Título do slide (grande, negrito) |
| `.slide-heading-line` | Linha azul decorativa sob o título |
| `.topicos-grid` | Grid 4 colunas para tópicos |
| `.sumario-list` | Lista numerada do sumário |
| `.discussao-layout` | Layout 2 colunas (texto + visual) |
| `.exemplo-layout` | Layout 2 colunas (código + gráfico) |
| `.graficos-grid` | Grid 3 colunas para gráficos |
| `.tabela-layout` | Layout 2 colunas (tabela + desc) |
| `.conclusoes-grid` | Grid 4 colunas para conclusões |
| `.slide-table` | Tabela estilizada no tema UEPB |
| `.code-block` | Bloco de código estilizado |
| `.delta-a` | "A" especial em azul (triângulo) |
| `.slide-num-bg` | Número decorativo transparente |

---

## Paleta de Cores

| Variável CSS | Valor | Uso |
|---|---|---|
| `--uepb-blue` | `#2563eb` | Cor principal, destaques |
| `--uepb-dark-blue` | `#1e3a8a` | Azul escuro, gradientes |
| `--uepb-navy` | `#0f172a` | Texto principal |
| `--uepb-gray` | `#64748b` | Texto secundário |
| `--uepb-light-gray` | `#94a3b8` | Elementos sutis |
| `--uepb-bg` | `#f2f2f0` | Fundo dos slides |
| `--uepb-red` | `#dc2626` | Chama do logo UEPB |
| `--slide-num-color` | `rgba(37,99,235,0.12)` | Número decorativo |

---

## Fonte

O template usa **Barlow Condensed** (títulos) e **Barlow** (corpo), carregadas via Google Fonts.  
São fontes open-source e funcionam offline após o primeiro carregamento.

Para embutir fontes localmente (apresentação offline):
1. Baixe em https://fonts.google.com/specimen/Barlow+Condensed
2. Coloque os arquivos `.woff2` na pasta `fonts/`
3. Substitua o `@import` no SCSS por `@font-face` local

---

## Exportar para PDF

```bash
quarto render apresentacao.qmd --to pdf
```

Ou, para melhor qualidade visual, use o navegador:
- Abra `apresentacao.html` no Chrome/Edge
- Pressione **E** para entrar no modo de impressão
- `Ctrl+P` → Salvar como PDF → Tamanho: A4 Paisagem

---

## Dicas

- **Slides de conteúdo com R/Python**: use chunks de código normais dentro dos slides — o Quarto renderiza os gráficos automaticamente e você pode substituir os SVGs pelos plots reais.
- **Animações**: adicione `data-auto-animate` no atributo do slide para transições suaves entre elementos com mesmo ID.
- **Tela cheia**: pressione **F** durante a apresentação.
- **Visão geral**: pressione **O** para ver todos os slides em grade.
