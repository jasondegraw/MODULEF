      SUBROUTINE DFM1R3( DF , DELTA , DF1 )
C /UPDATE ADD NAME=DFM1R3,SSI=82121623
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P. DFM1R3
C                          -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU DETERMINANT D UNE MATRICE 3 * 3 ET DE SON INVERSE
C ----- METHODE DE GAUSS A PIVOT TOTAL
C
C PARAMETRE D ENTREE PUIS MODIFIE :
C ---------------------------------
C DF     : MATRICE 3 * 3
C
C PARAMETRES RESULTATS :
C ----------------------
C DELTA  : DETERMINANT DE LA MATRICE DF
C DF1    : INVERSE DE LA MATRICE DF
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA   AOUT 1981
C ......................................................................
      DOUBLE PRECISION DF(3,3),DELTA,DF1(3,3),EPS,DET3D
      COMMON / UNITES / LECTEU,IMPRIM,NUNITE(30)
10000 FORMAT('0ERREUR DFM1R3:MATRICE NON INVERSIBLE'/)
C
C     LE DETERMINANT
C     --------------
C
      DELTA = DET3D ( DF )
C
C     LA MATRICE IDENTITE SECONDS MEMBRES DU SYSTEME LINEAIRE A RESOUDRE
C     ------------------------------------------------------------------
C
           DO 20 I=1,3
                DO 10 J=1,I
                DF1(I,J) = 0D0
                DF1(J,I) = 0D0
   10           CONTINUE
           DF1(I,I) = 1D0
   20      CONTINUE
C
C     INVERSION DE LA MATRICE PAR GAUSS PIVOT TOTAL
C     ---------------------------------------------
C
      EPS = 1D-10
      CALL GAUSPT(DF1,DF,3,3,EPS,I)
C
C     TEST SI LA MATRICE EST BIEN INVERSIBLE
C     --------------------------------------
      IF( I .EQ. 0 ) GOTO 1000
C
C     MATRICE NON INVERSIBLE
C     ----------------------
C
      WRITE (IMPRIM,10000)
      CALL ARRET(100)
C
 1000 RETURN
      END
