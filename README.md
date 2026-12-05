# Seminário - Grupo 7 (Estatística Multivariada Computacional - UFMG)

Trabalho em **R/Python + Quarto** para análise multivariada do conjunto de dados [Credit Card Dataset for Clustering (Kaggle)](https://www.kaggle.com/datasets/arjunbhasin2013/ccdata).

Utilizei LLMs pra estruturar o projeto, pensando em desenvolver de forma colaborativa um relatório usando Quarto. Para *renderizar* o relatório é necessário ter instalado R, Python, Quarto, pacotes etc.

## Estrutura do Projeto

```text
ufmg-multivariada/
├── _quarto.yml            # Configurações compartilhadas do Quarto
├── data/
│   └── raw/               # CSV baixado
├── python/
│   └── download_data.py   # Baixa o CSV do Kaggle via kagglehub
├── R/
│   ├── download_data.R    # Alternativa em R base para baixar o CSV (opcional)
│   └── eda.R              # Script "rascunho" de limpeza e EDA em R
├── outputs/
│   └── figures/           # Figuras exportadas
├── sections/              # Seções modulares do relatório (editar separadamente)
│   ├── intro.qmd
│   ├── exploratoria.qmd
│   └── analise.qmd
├── report.qmd             # Relatório principal (reúne os arquivos de sections/)
└── report.html            # Relatório HTML autocontido gerado pelo Quarto
```

## Primeiros Passos

Cada um pode adicionar scripts R/Python "pontuais" nas respectivas pastas, e o desenvolvimento de sua parte do relatório na pasta `sections`. A renderização do relatório vou fazer localmente, então cada integrante desenvolve e renderiza apenas sua própria seção.

### 1. Clonar o repositório
```bash
git clone https://github.com/abcdemian/ufmg-multivariada.git
cd ufmg-multivariada
```

### 2. Baixar os dados brutos (não precisa de conta no Kaggle)
Usando Python:
```bash
pip install kagglehub pandas
python python/download_data.py
```
*(Alternativa em R base, caso não tenha Python instalado: `Rscript R/download_data.R`)*

### 3. Renderizar o relatório (opcional)
```bash
quarto render report.qmd
```

## Como Colaborar no GitHub

1. **Crie uma branch própria** para a sua tarefa (evite dar push direto na `main`):
   ```bash
   git checkout main
   git pull
   git checkout -b minha-secao
   ```
2. **Edite ou crie arquivos** em `sections/`, `R/` ou `python/` na linguagem que preferir.
   - Se criar uma nova seção (ex.: `sections/pca.qmd`), inclua `{{< include sections/pca.qmd >}}` em `report.qmd` ou avise no Pull Request.

3. **Envie sua branch e abra um Pull Request:**
   ```bash
   git add sections/ R/ python/
   git commit -m "Adiciona seção de PCA"
   git push -u origin minha-secao
   ```
   No GitHub, clique em **"Compare & pull request"** para enviar as alterações para revisão e merge.

### Boas Práticas para Evitar Conflitos
- **Não faça commit de `data/raw/`** — os dados são regenerados facilmente via `python/download_data.py`.
- **Não inclua `report.html` nem `_freeze/` no seu Pull Request** — o relatório final (`report.html`) é re-renderizado na `main` após o merge dos PRs, evitando conflitos de merge.
- **Trabalhe preferencialmente em arquivos separados** dentro de `sections/`.
