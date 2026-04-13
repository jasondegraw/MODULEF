      SUBROUTINE TRMSQ3(XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX,NUMERO)
C *******************************************UTILITAIRE GRAPHIQUE*******
C     BUT : RETOURNER LES CARACTERISTIQUES DU MASQUE DE L'OBJET NUMERO
C     ----  SI NUMERO EST SUPERIEUR A 0 OU DE L'OBJET EN TRAITEMENT
C           SINON
C **********************************************************************
C    EN ENTREE :
C                NUMERO : NUMERO DE L'OBJET OU 0
C    EN SORTIE :
C       XMIN,XMAX,YMIN,YMAX,ZMIN,ZMAX  :CARACTERISTIQUE DU MASQUE
C                 NUMERO               : NUMERO DE L'OBJET
C **********************************************************************
C    PROGRAMMEUR : A.GOLGOLAB  INRIA 1987
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
C
  100 FORMAT(' %% ERREUR TRMSQ3 : NOMBRE D''OBJET = ',I6,' > 10')
      IF (NUMERO.GT.10  .OR.  NUMERO.LT.0 ) THEN
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,100) NUMERO
        STOP
      ELSE IF (NUMERO .GT. 0) THEN
        CONTINUE
      ELSE
        NUMERO = NUMBER
      ENDIF
      XMIN = XMIO(NUMERO)
      XMAX = XMAO(NUMERO)
      YMIN = YMIO(NUMERO)
      YMAX = YMAO(NUMERO)
      ZMIN = ZMIO(NUMERO)
      ZMAX = ZMAO(NUMERO)
      END
