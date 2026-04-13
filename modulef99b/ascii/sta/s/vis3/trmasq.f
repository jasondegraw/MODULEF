      SUBROUTINE TRMASQ(XMIN,XMAX,YMIN,YMAX,NUMERO)
C *******************************************UTILITAIRE GRAPHIQUE*******
C     BUT : RETOURNER LES CARACTERISTIQUES DU MASQUE DE L'OBJET NUMERO
C     ----  SI NUMERO EST SUPERIEUR A 0 OU DE L'OBJET EN TRAITEMENT
C           SINON
C **********************************************************************
C    EN ENTREE :
C                NUMERO : NUMERO DE L'OBJET OU 0
C    EN SORTIE :
C                XMIN,XMAX,YMIN,YMAX  :CARACTERISTIQUE DU MASQUE
C                NUMERO               : NUMERO DE L'OBJET
C **********************************************************************
C    PROGRAMMEUR : B. MULLER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER PILE
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XYZ(60)
  100 FORMAT(' %% ERREUR TRMASQ : NOMBRE D''OBJET = ',I6,' > 10')
      IF (NUMERO .GT. 10) THEN
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,100) NUMERO
        STOP
      ELSE IF (NUMERO .GT. 0) THEN
        NUMMA = PILE(NUMERO)
      ELSE
        NUMMA = PILE(NUMBER)
        NUMERO = NUMBER
      ENDIF
      XMIN = XMIM(NUMERO,NUMMA)
      XMAX = XMAM(NUMERO,NUMMA)
      YMIN = YMIM(NUMERO,NUMMA)
      YMAX = YMAM(NUMERO,NUMMA)
      END
