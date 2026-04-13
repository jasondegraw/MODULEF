      SUBROUTINE CHARB4(LTAB,TAB,DTAB,NTYP,NDSM,NDSMT,ND,NDT,SOL,VMIN,
     +  VMAX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LE MIN ET LE MAX DES VALEURS DU TABLEAU TAB
C  ---   POUR LE CAS NDSMT , LE DEGRE NDT
C        ET CHARGER SOL POUR CES CHOIX
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  DTAB,TAB,LTAB   : LE TABLEAU DES VALEURS (EN SIMPLE OU D.P) ET SA
C                    LONGUEUR
C  NTYP       : TYPE DU CALCUL (2 OU 5)
C  NDSM,NDSMT : NOMBRE DE CAS DE CHARGE ET CAS CONSIDERE
C  ND,NDT     : NOMBRE DE D.L. PAR NOEUD ET NUMERO TRAITE
C  SOL,VMIN,VMAX  : LES RESULTATS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE  INRIA  1987
C  ...................................................................
      DIMENSION TAB(NDSM,ND,*),SOL(*)
      DOUBLE PRECISION DTAB(NDSM,ND,*)
  100 FORMAT(' %% ERREUR CHARB4 : ND = 0 , CAS NON TRAITE , STOP',/)
      IF ( ND .EQ. 0 ) GO TO 2
      IF (NTYP .EQ. 2) THEN
        VMIN = TAB(NDSMT,NDT,1)
      ELSE
        VMIN = DTAB(NDSMT,NDT,1)
       ENDIF
      VMAX = VMIN
      LTAB1 = LTAB / ( NDSM * ND )
      IF (NTYP .EQ. 2) THEN
        DO 1 I = 1,LTAB1
           SOL(I) = TAB(NDSMT,NDT,I)
           IF ( VMAX .LT. SOL(I) ) VMAX = SOL(I)
           IF ( VMIN .GT. SOL(I) ) VMIN = SOL(I)
    1 CONTINUE
      ELSE
        DO 3 I = 1,LTAB1
           SOL(I) = DTAB(NDSMT,NDT,I)
           IF ( VMAX .LT. SOL(I) ) VMAX = SOL(I)
           IF ( VMIN .GT. SOL(I) ) VMIN = SOL(I)
    3 CONTINUE
      ENDIF
      RETURN
    2 IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
      STOP
      END
