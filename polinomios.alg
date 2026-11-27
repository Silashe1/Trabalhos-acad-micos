algoritmo "polinomios"
// Metodo das raizes: Durand-Kerner (acha raizes reais e complexas)
// Polinomios: 1=p  2=q  3=r  4=s  5=f  6=g  7=h
// O coeficiente de x^e fica guardado na posicao e+1 (indices comecam em 1)
var
  POL: vetor[1..7,1..7] de real
  GR: vetor[1..7] de inteiro
  NOME: vetor[1..7] de caractere
  C: vetor[1..7] de real
  RR, RI: vetor[1..6] de real
  k, i, j: inteiro
  val: real

// Mostra o polinomio idx na tela.
procedimento mostra(idx: inteiro)
var
  i: inteiro
  v: real
  primeiro: logico
inicio
  escreva(NOME[idx], "(x) = ")
  primeiro <- VERDADEIRO
  para i de GR[idx] ate 0 passo -1 faca
    v <- POL[idx, i+1]
    se v <> 0 entao
      se v < 0 entao
        se primeiro entao
          escreva("-")
        senao
          escreva(" - ")
        fimse
        v <- -v
      senao
        se nao primeiro entao
          escreva(" + ")
        fimse
      fimse
      se (v <> 1) ou (i = 0) entao
        se v = Int(v) entao
          escreva(v:0:0)
        senao
          escreva(v:0:2)
        fimse
      fimse
      se i >= 1 entao
        escreva("x")
      fimse
      se i >= 2 entao
        escreva("^", i)
      fimse
      primeiro <- FALSO
    fimse
  fimpara
  escreval("")
fimprocedimento

// Multiplica os polinomios pa e pb e guarda o resultado em pc.
procedimento multiplica(pa, pb, pc: inteiro)
var
  x, y: inteiro
inicio
  GR[pc] <- GR[pa] + GR[pb]
  para x de 1 ate 7 faca
    POL[pc, x] <- 0
  fimpara
  para x de 0 ate GR[pa] faca
    para y de 0 ate GR[pb] faca
      POL[pc, x+y+1] <- POL[pc, x+y+1] + POL[pa, x+1] * POL[pb, y+1]
    fimpara
  fimpara
fimprocedimento

// Escreve o numero sem casas decimais se ele for inteiro.
procedimento numero(v: real)
var
  arr: real
inicio
  se v >= 0 entao
    arr <- Int(v + 0.5)
  senao
    arr <- Int(v - 0.5)
  fimse
  se arr = 0 entao
    arr <- 0
  fimse
  se Abs(v - arr) < 0.00005 entao
    escreva(arr:0:0)
  senao
    escreva(v:0:4)
  fimse
fimprocedimento

// Calcula e mostra as raizes do polinomio idx.
procedimento raizes(idx: inteiro)
var
  a, b, n, it: inteiro
  an, raio, ang: real
  zr, zi, pr, pim, dr, di, ar, ai, tr, ti, den, qr, qi: real
inicio
  n <- GR[idx]
  an <- POL[idx, n+1]

  // Deixa o polinomio monico: divide tudo pelo coeficiente do maior grau.
  para a de 0 ate n faca
    C[a+1] <- POL[idx, a+1] / an
  fimpara

  // Raio inicial para os chutes.
  raio <- 0
  para a de 0 ate n-1 faca
    se Abs(C[a+1]) > raio entao
      raio <- Abs(C[a+1])
    fimse
  fimpara
  raio <- 1 + raio

  // Chutes iniciais das raizes espalhados em um circulo.
  para a de 1 ate n faca
    ang <- 2 * Pi / n * (a - 1) + 0.4
    RR[a] <- raio * 0.5 * Cos(ang)
    RI[a] <- raio * 0.5 * Sen(ang)
  fimpara

  // Iteracoes possiveis.
  para it de 1 ate 150 faca
    para a de 1 ate n faca
      zr <- RR[a]
      zi <- RI[a]

      // Valor do polinomio em z (metodo de Horner).
      pr <- 1
      pim <- 0
      para b de n-1 ate 0 passo -1 faca
        tr <- pr*zr - pim*zi + C[b+1]
        ti <- pr*zi + pim*zr
        pr <- tr
        pim <- ti
      fimpara

      // Produto de (z_a - z_b) para todos os outros chutes.
      dr <- 1
      di <- 0
      para b de 1 ate n faca
        se b <> a entao
          ar <- zr - RR[b]
          ai <- zi - RI[b]
          tr <- dr*ar - di*ai
          ti <- dr*ai + di*ar
          dr <- tr
          di <- ti
        fimse
      fimpara

      den <- dr*dr + di*di
      // Evita divisao por zero.
      se den < 0.000000000001 entao
        den <- 0.000000000001
      fimse
      qr <- (pr*dr + pim*di) / den
      qi <- (pim*dr - pr*di) / den
      RR[a] <- zr - qr
      RI[a] <- zi - qi
    fimpara
  fimpara

  // Mostra as raizes.
  para a de 1 ate n faca
    zr <- RR[a]
    zi <- RI[a]
    escreva("   x", a, " = ")
    numero(zr)
    se Abs(zi) >= 0.001 entao
      se zi > 0 entao
        escreva(" + ")
      senao
        escreva(" - ")
      fimse
      numero(Abs(zi))
      escreva("i")
    fimse
    escreval("")
  fimpara
fimprocedimento

// PROGRAMA PRINCIPAL
inicio
  NOME[1] <- "p"
  NOME[2] <- "q"
  NOME[3] <- "r"
  NOME[4] <- "s"
  NOME[5] <- "f"
  NOME[6] <- "g"
  NOME[7] <- "h"

  para k de 1 ate 7 faca
    para i de 1 ate 7 faca
      POL[k, i] <- 0
    fimpara
    GR[k] <- 0
  fimpara

  // Entrada dos dados.
  escreval(" -_-_-_ POLINOMIOS COM COEFICIENTES REAIS -_-_-_ ")
  escreval("Exemplo: p(x) = x^2 + 3x - 10 -> grau 2; coef: 1, 3, -10")
  escreval("Grau de P = expoente de X")
  escreval("")

  para k de 1 ate 4 faca
    escreval("~~~~~ Polinomio ", NOME[k], "(x) ~~~~~")
    repita
      escreva("Grau de ", NOME[k], " (1 a 4): ")
      leia(GR[k])
    ate (GR[k] >= 1) e (GR[k] <= 4)
    escreval("   -> Grau de ", NOME[k], " escolhido = ", GR[k])

    para i de GR[k] ate 0 passo -1 faca
      repita
        escreva("Coeficiente de x^", i, ": ")
        leia(val)
      ate (i <> GR[k]) ou (val <> 0)
      POL[k, i+1] <- val
      escreval("   -> Coeficiente de x^", i, " escolhido = ", val:0:2)
    fimpara

    escreval("")
    escreva("Voce digitou: ")
    mostra(k)
    escreval("Raizes de ", NOME[k], ":")
    raizes(k)
    escreval("")
  fimpara

  // Item b) f = p*q.
  escreval(" <><><><> ITEM B: f = p . q  <><><><> ")
  multiplica(1, 2, 5)
  mostra(5)
  raizes(5)
  escreval("")

  // Item c) g = p*r.
  escreval(" <><><><> ITEM C: g = p . r  <><><><> ")
  multiplica(1, 3, 6)
  mostra(6)
  raizes(6)
  escreval("")

  // Item d) h = p*s.
  escreval(" <><><><> ITEM D: h = p . s  <><><><> ")
  multiplica(1, 4, 7)
  mostra(7)
  raizes(7)
  escreval("")

  escreval("Fim da conta.")
fimalgoritmo
