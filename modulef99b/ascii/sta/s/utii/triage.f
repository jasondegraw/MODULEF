      SUBROUTINE TRIAGE(XX,NUME,LNUM,LPOIN,NUMES,NUSAV)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : TRIER DANS L ORDRE DECROISSANT LE TABLEAU XX
C  ---     DONNER LES NUMEROS DES POINTS AINSI TRIES
C  ENTREE  :
C  ------
C   XX(.)       : TABLEAU A TRIER
C   NUME(.)     : NUMEROS DES POINTS A TRIER ( INDICE INDIRECT DE XX )
C   LPOIN       : NOMBRE DE POINTS TOTAL ( LONGUEUR DE XX )
C   LNUM        : NOMBRE DE POINTS A TRIER (LNUM = 2 AU MINIMUM)
C  SORTIE  :
C  ------
C   NUMES(.)    : NUMEROS DES POINTS APRES TRI : ORDRE DECROISSANT
C  .................................................................
C  PROGRAMMEUR :  PL. GEORGE  . AOUT 81
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION XX(*),NUME(*),NUMES(*),NUSAV(*)
         CALL TRTATA(NUME,NUSAV,LPOIN)
      LPOINS = LPOIN
      LNUMS = LNUM
      LNUMS  = MIN(LNUMS,LPOINS-1)
      DO 3 J=1,LNUMS
         CALL XYZMAX(XX,NUME,LPOINS,NUMERO)
         DO 2 JJ=1,LPOINS
            IF ( NUME(JJ) .EQ. NUMERO) KK = JJ
    2    CONTINUE
         NUMES(J) = NUMERO
         NUME(KK) = -100
         CALL COMPR2(NUME,LPOINS,NCOMPR)
    3 CONTINUE
      NUMES(LPOIN) = NUME(1)
         CALL TRTATA(NUSAV,NUME,LPOIN)
      END
