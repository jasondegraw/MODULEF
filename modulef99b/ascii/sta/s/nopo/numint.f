      SUBROUTINE NUMINT(NBRE,NOP5,NUM)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                            SP NUMINT
C                            ---------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : NUMEROTER LES NOEUDS INTERNES A L' ELEMENT
C ---
C IN :
C --
C NBRE   : NOMBRE DE NOEUDS INTERNE
C NOP5   : TABLEAU NOP5 ( ADRESSE  : DECALAGE EFFECTUE )
C NUM    : PREMIER NUMERO DISPONIBLE ( - 1 )
C OUT :
C ---
C NOP5   : REMPLI
C NUM    : MIS A JOUR
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL. GEORGE JUIN 1983
C ...................................................................
      DIMENSION NOP5(*)
      DO 1 I=1,NBRE
         NOP5(I) = NUM + I
    1 CONTINUE
      NUM = NUM + NBRE
      END
