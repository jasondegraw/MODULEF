      SUBROUTINE MINMAX(LTAB,TAB,NDSM,NDSMT,ND,NDT,VMIN,VMAX)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P. MINMAX
C                       -----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LE MIN ET LE MAX DES VALEURS DU TABLEAU TAB
C  ---
C  PARAMETRES :
C  ----------
C  TAB,LTAB   : LE TABLEAU DES VALEURS ET SA LONGUEUR
C  NDSM,NDSMT : NOMBRE DE CAS DE CHARGE ET CAS CONSIDERE
C  ND,NDT     : NOMBRE DE D.L. PAR NOEUD ET NUMERO TRAITE
C  VMIN,VMAX  : LES RESULTATS
C  ....................................................................
C   PROGRAMMEUR : PL GEORGE  INRIA  02/83
C  ....................................................................
C
C
      DIMENSION TAB(NDSM,ND,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(4X,' SP MINMAX : ND = 0 , CAS NON TRAITE , STOP',/)
      IF ( ND .EQ. 0 ) GO TO 2
      VMIN = TAB(NDSMT,NDT,1)
      VMAX = VMIN
      LTAB1 = LTAB / ( NDSM * ND )
      DO 1 I = 1,LTAB1
         IF ( VMAX .LT. TAB(NDSMT,NDT,I) ) VMAX = TAB(NDSMT,NDT,I)
         IF ( VMIN .GT. TAB(NDSMT,NDT,I) ) VMIN = TAB(NDSMT,NDT,I)
    1 CONTINUE
      RETURN
    2 WRITE (IMPRIM,100)
      STOP
      END
