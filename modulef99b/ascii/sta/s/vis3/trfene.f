      SUBROUTINE TRFENE(XMIN,XMAX,YMIN,YMAX,NUMERO)
C *************************************UTILITAIRE GRAPHIQUE*************
C     BUT : RETOURNER LES CARACTERISTIQUES DE LA FENETRE NUMERO
C     ----   SI NUMERO EST SUPERIEUR A 0 OU DE LA FENETRE PRINCIPALE
C            LA FENETRE PRINCIPALE EST LA 1
C **********************************************************************
C    EN ENTREE : NUMERO : NUMERO DE LA FENETRE OU 0
C    EN SORTIE : XMIN,XMAX,YMIM,YMAX CARACTERISTIQUE DE LA FENETRE
C **********************************************************************
C    PROGRAMMEUR : B. MULLER     INRIA 87
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
  100 FORMAT(' %% ERREUR TRFENE : NUMERO DE FENETRE = ',I6,' > 6')
  200 FORMAT(' %% ERREUR TRFENE : '/ (' FENETRE ',I6,' : ',4G11.4))
      NUMER1 = NUMERO
      IF (NUMERO .GT. 6) THEN
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,100) NUMERO
        STOP
      ELSE IF (NUMERO .LE. 0) THEN
         IF ( IELEG .EQ. 1 ) THEN
            NUMER1 = 1 
         ELSE
            NUMER1 = 5 
         END IF
      ENDIF 
C
      XMIN = XMIF(NUMER1)
      XMAX = XMAF(NUMER1)
      YMIN = YMIF(NUMER1)
      YMAX = YMAF(NUMER1) 
      IF ( XMAX - XMIN .EQ. 0. .OR. YMAX - YMIN .EQ. 0 ) THEN 
          DO 1 K=1,6
             WRITE (IMPRIM,200) K,
     +             XMIF(K),XMAF(K),YMIF(K),YMAF(K)
  1       CONTINUE
          CALL TILT
      END IF
      END
