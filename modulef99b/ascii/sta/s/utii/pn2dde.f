      SUBROUTINE PN2DDE(NODERI,N1,P, DP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECHERCHE DES COEFFICIENTS DU POLYNOME DERIVE DP DE P
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  NODERI : 1 DP EST LE POLYNOME DERIVE PAR RAPPORT A X DU POLYNOME P
C           2 DP EST LE POLYNOME DERIVE PAR RAPPORT A Y DU POLYNOME P
C  N1     : DEGRE + 1 DU POLYNOME P EN CHACUNE DES VARIABLES
C  P      : TABLEAU A 2 INDICES CONTENANT LES COEFFICIENTS DU POLYNOME P
C           P(I,J) = COEFFICIENT DE X**(I-1) Y**(J-1)
C  PARAMETRE RESULTAT :
C  ------------------
C  DP     : LE POLYNOME DERIVE DE P PAR RAPPORT A X(NODERI)
C  ATTENTION : DP DOIT ETRE DIFFERENT DE P
C  ---------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C  ....................................................................
      DOUBLE PRECISION P(N1,N1),DP(N1,N1)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' %% ERREUR PN2DDE : P DE DIMENSION N1=',I12,' **2 AU LIEU
     +DE > 0'/)
C
      IF ( N1 .LE. 1)  GO TO 8
      IF ( NODERI-2 ) 1,4,4
C
C    DERIVATION SELON X
C
    1 DO 3 J=1,N1
         DO 2 I=2,N1
            I1 = I - 1
            DP(I1,J) = I1 * P(I,J)
    2    CONTINUE
         DP(N1,J) = 0.D0
    3 CONTINUE
      GO TO 7
C
C    DERIVATION SELON Y
C
    4 DO 6 I=1,N1
         DO 5 J=2,N1
            I1 = J - 1
            DP(I,I1) = I1 * P(I,J)
    5    CONTINUE
         DP(I,N1) = 0.D0
    6 CONTINUE
C
    7 RETURN
C
C    ERREURS
C
    8 WRITE (IMPRIM,100) N1
      STOP
      END
