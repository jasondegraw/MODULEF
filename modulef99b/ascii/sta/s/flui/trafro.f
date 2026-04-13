      SUBROUTINE TRAFRO (NFR,COO4,NOEB)
C *****************************************************************
C
C                       SP TRAFRO
C                       ---------
C
C BUT : TRACER LA FRONTIERE DU DOMAINE POUR LA VISUALISATION DES
C ----- RESULTATS DU MODULE NSPOAX
C
C PARAMETRES D'ENTREE :
C ---------------------
C     NFR : TAB. CONTENANT LA LISTE DES NOS DES NOEUDS FRONTALIERS
C     COO4 : TAB. DES COORDONNEES DES NOEUDS DU MAILLAGE
C     NOEB : NB DE NOEUDS FRONTALIERS
C *****************************************************************
C     PH. CAUSSIGNAC , EPFL , MARS 82 .
C *****************************************************************
      DIMENSION NFR(*),COO4(2,*)
C
      DO 10 I=1,NOEB
      I1=NFR(I)
      IF (I.EQ.NOEB)  GOTO  1
      I2=NFR(I+1)
      GOTO  2
    1 I2=NFR(1)
    2 X1=COO4(1,I1)
      Y1=COO4(2,I1)
      X2=COO4(1,I2)
      Y2=COO4(2,I2)
C
      CALL TRAS (X1,Y1,0)
      CALL TRAS (X2,Y2,1)
   10 CONTINUE
      END
