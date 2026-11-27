algoritmo "a mais velha das velhas"
var
  jogos: vetor[1..9,1..9] de caractere
  principal: vetor[1..9] de caractere
  // vetor A para verificar e o visual
  tmp: vetor[1..9] de caractere

  jogador, vencedor: caractere
  g, c, i, j: inteiro // g = jogo interno em andamento
  valido, fim: logico

// Copia o jogo interno n para o vetor A
procedimento copiaInterno(n: inteiro)
  var
    k: inteiro
  inicio
    para k de 1 ate 9 faca
      tmp[k] <- jogos[n,k]
    fimpara
fimprocedimento

// Copia o tabuleiro principal para o vetor A
procedimento copiaPrincipal()
  var
    k: inteiro
  inicio
    para k de 1 ate 9 faca
      tmp[k] <- principal[k]
    fimpara
fimprocedimento

// Verifica se tem uma sequencia de tres simbolos no vetor tmp
funcao venceu(s: caractere): logico
  inicio
    se (tmp[1] = s) e (tmp[2] = s) e (tmp[3] = s) entao
      retorne verdadeiro
    fimse
    se (tmp[4] = s) e (tmp[5] = s) e (tmp[6] = s) entao
      retorne verdadeiro
    fimse
    se (tmp[7] = s) e (tmp[8] = s) e (tmp[9] = s) entao
      retorne verdadeiro
    fimse
    se (tmp[1] = s) e (tmp[4] = s) e (tmp[7] = s) entao
      retorne verdadeiro
    fimse
    se (tmp[2] = s) e (tmp[5] = s) e (tmp[8] = s) entao
      retorne verdadeiro
    fimse
    se (tmp[3] = s) e (tmp[6] = s) e (tmp[9] = s) entao
      retorne verdadeiro
    fimse
    se (tmp[1] = s) e (tmp[5] = s) e (tmp[9] = s) entao
      retorne verdadeiro
    fimse
    se (tmp[3] = s) e (tmp[5] = s) e (tmp[7] = s) entao
      retorne verdadeiro
    fimse
    retorne falso
fimfuncao

// Verifica se todas as casas estao ocupadas
funcao cheio(): logico
  var
    k: inteiro
  inicio
    para k de 1 ate 9 faca
      se tmp[k] = " " entao
        retorne falso
      fimse
    fimpara
    retorne verdadeiro
fimfuncao

procedimento desenhaTmp()
  var
    lin, col, p: inteiro
  inicio
    para lin de 0 ate 2 faca
      escreval("          ", "     |     |     ")
      escreva("          ")
      para col de 1 ate 3 faca
        p <- lin * 3 + col
        se tmp[p] = " " entao
          escreva("  ", p, "  ")
        senao
          escreva("  ", tmp[p], "  ")
        fimse
        se col < 3 entao
          escreva("|")
        fimse
      fimpara
      escreval("")
      escreval("          ", "     |     |     ")
      se lin < 2 entao
        escreval("          ", "-----+-----+-----")
      fimse
    fimpara
fimprocedimento

procedimento mostrarPrincipal()
  inicio
    escreval("  ****    TABULEIRO PRINCIPAL    **** ")
    escreval("")
    copiaPrincipal()
    desenhaTmp()
fimprocedimento

procedimento mostrarInterno(n: inteiro)
  inicio
    escreval("")
    escreval("")
    escreval(" ~~~~~~~~ jogo selecionado  ", n, " ~~~~~~~~ ")
    copiaInterno(n)
    desenhaTmp()
fimprocedimento

inicio
  para i de 1 ate 9 faca
    principal[i] <- " "
    para j de 1 ate 9 faca
      jogos[i,j] <- " "
    fimpara
  fimpara

  jogador <- "X"
  vencedor <- " "
  fim <- falso
  g <- 0

  repita
    se g = 0 entao
      mostrarPrincipal()
    fimse
    escreval("")
    escreval("  ~~~~~~~~~ JOGADA DO  ", jogador, " ~~~~~~~~~")
    se g = 0 entao
      valido <- falso
      enquanto nao valido faca
        escreva("Escolha um jogo para iniciar (de 1 a 9): ")
        leia(g)
        se (g < 1) ou (g > 9) entao
          escreval("Somente casas entre 1 e 9.")
          g <- 0
        senao
          se principal[g] <> " " entao
            escreval("Esse jogo ja aconteceu, escolha outro.")
            g <- 0
          senao
            valido <- verdadeiro
          fimse
        fimse
      fimenquanto
    senao
      escreval("  O jogo ", g, " ainda nao terminou, continue jogando.")
    fimse

    mostrarInterno(g)
    escreval("")
    valido <- falso
    enquanto nao valido faca
      escreva("  ", jogador, " escolha a casa (de 1 a 9): ")
      leia(c)
      se (c < 1) ou (c > 9) entao
        escreval("Somente casas entre 1 e 9.")
      senao
        se jogos[g,c] <> " " entao
          escreval("Essa casa ja foi ocupada.")
        senao
          valido <- verdadeiro
        fimse
      fimse
    fimenquanto
    jogos[g,c] <- jogador
    mostrarInterno(g)
    copiaInterno(g)
    se venceu(jogador) entao
      escreval("")
      escreval("  O jogador ", jogador, " conquistou a casa ", g, "!")
      principal[g] <- jogador
      g <- 0

      copiaPrincipal()
      se venceu(jogador) entao
        vencedor <- jogador
        fim <- verdadeiro
      senao
        se cheio() entao
          fim <- verdadeiro
        fimse
      fimse
    senao
      se cheio() entao
        escreval("")
        escreval("      Jogo ", g, " deu VELHA!")
        escreval("  Ele sera zerado e podera ser jogado de novo.")
        para j de 1 ate 9 faca
          jogos[g,j] <- " "
        fimpara
        g <- 0
      fimse
    fimse
    se nao fim entao
      se jogador = "X" entao
        jogador <- "0"
      senao
        jogador <- "X"
      fimse
    fimse
  ate fim

  mostrarPrincipal()
  escreval("")
  se vencedor <> " " entao
    escreval(" ~~~~~~~~ O campeao ", vencedor, " e a VELHA DAS VELHAS, haha! ~~~~~~~~ ")
  senao
    escreval(" ~~~~~~~~ O jogo terminou em velha. Mais paciencia para uma proxima! ~~~~~~~~ ")
  fimse
fimalgoritmo
