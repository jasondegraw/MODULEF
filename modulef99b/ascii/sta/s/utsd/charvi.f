      SUBROUTINE CHARVI(B4,DB4,NDSM,NDSMT,ND,NOEB,NDIM,SOL,MODMAX,
     +                MODMIN,NTYP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LE MODULE MAX ET MIN DE LA VITESSE CONTENU DANS B4
C  ---   (OU BD4 SUIVANT NTYP) POUR LE CAS NDSMT , ET LES NDIM PREMIERS
C         D.L ET CHARGER SOL POUR CES CHOIX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  B4(,DB4) LTAB: LE TABLEAU DES VALEURS
C  NDSM,NDSMT : NOMBRE DE CAS DE CHARGE ET CAS CONSIDERE
C  ND         : NOMBRE DE D.L. PAR NOEUD
C  NTYP       : TYPE DU TABLEAU DES VALEURS
C  NDIM       : DIMENSION DE L'ESPACE
C  SOL,MODMAX,MODMIN : LES RESULTATS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER  INRIA  1987
C  ...................................................................
      DIMENSION B4(NDSM,ND,NOEB),SOL(NDIM,NOEB)
      DOUBLE PRECISION DB4(NDSM,ND,NOEB)
      REAL MODMAX,MODMIN
  100 FORMAT(' %% ERREUR CHARB4 : ND = 0 , CAS NON TRAITE , STOP',/)
  200 FORMAT(' %% ERREUR CHARB4 :TYPE INCONNU ',I6)
      IF ( ND .EQ. 0 ) GO TO 2
        MODMAX = 0.
        MODMIN = 0.
      IF (NTYP .EQ. 2) THEN
        DO 4 I = 1 , NDIM
          MODMIN = MODMIN + B4(NDSMT,I,1) * B4(NDSMT,I,1)
    4     MODMAX = MODMAX + B4(NDSMT,I,1) * B4(NDSMT,I,1)
        DO 1 I = 1,NOEB
          VMOD = 0.
          DO 3 K = 1 , NDIM
            SOL(K,I) = B4(NDSMT,K,I)
            VMOD     = VMOD + SOL(K,I) * SOL(K,I)
    3     CONTINUE
          IF ( VMOD .LT. MODMIN ) MODMIN = VMOD
          IF ( VMOD .GT. MODMAX ) MODMAX = VMOD
    1   CONTINUE
      ELSE IF (NTYP .EQ. 5) THEN
        DO 7 I = 1 , NDIM
          MODMIN = MODMIN + DB4(NDSMT,I,1) * DB4(NDSMT,I,1)
    7     MODMAX = MODMAX + DB4(NDSMT,I,1) * DB4(NDSMT,I,1)
        DO 6 I = 1,NOEB
          VMOD = 0.
          DO 5 K = 1 , NDIM
            SOL(K,I) = DB4(NDSMT,K,I)
            VMOD     = VMOD + SOL(K,I) * SOL(K,I)
    5     CONTINUE
          IF ( VMOD .LT. MODMIN ) MODMIN = VMOD
          IF ( VMOD .GT. MODMAX ) MODMAX = VMOD
    6   CONTINUE
      ELSE
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,200) NTYP
      ENDIF
      MODMAX = SQRT(MODMAX)
      MODMIN = SQRT(MODMIN)
      RETURN
    2 IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
      STOP
      END
