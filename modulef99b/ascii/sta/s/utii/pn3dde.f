      SUBROUTINE PN3DDE(NODERI,N1,P, DP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECHERCHE DES COEFFICIENTS DU POLYNOME DERIVE DP DE P
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  NODERI : 1 DP EST LE POLYNOME DERIVE PAR RAPPORT A X DU POLYNOME P
C           2 DP EST LE POLYNOME DERIVE PAR RAPPORT A Y DU POLYNOME P
C           3 DP EST LE POLYNOME DERIVE PAR RAPPORT A Z DU POLYNOME P
C  N1     : DEGRE + 1 DU POLYNOME P EN CHACUNE DES VARIABLES
C  P      : TABLEAU A 3 INDICES CONTENANT LES COEFFICIENTS DU POLYNOME
C           P(I,J,K) = COEFFICIENT DE X**(I-1) Y**(J-1) Z**(K-1)
C  PARAMETRES RESULTATS :
C  --------------------
C  DP     : LE POLYNOME DERIVE DE P PAR RAPPORT A X(NODERI)
C  ATTENTION : DP DOIT ETRE DIFFERENT DE P
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C  ....................................................................
      DOUBLE PRECISION P(N1,N1,N1),DP(N1,N1,N1)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' %% ERREUR PN3DDE : P DE DIMENSION N1=',I12,' **3 AU LIEU
     +DE > 0'/)
C
      IF ( N1 .LE. 1 ) GO TO 13
      IF ( NODERI-2 ) 1,5,9
C     ------   DERIVATION SELON X   ------
    1 DO 4 K=1,N1
         DO 3 J=1,N1
            DO 2 I=2,N1
               I1 = I - 1
               DP(I1,J,K) = I1 * P(I,J,K)
    2       CONTINUE
            DP(N1,J,K) = 0.D0
    3    CONTINUE
    4 CONTINUE
      RETURN
C     ------   DERIVATION SELON Y   ------
    5 DO 8 K=1,N1
         DO 7 I=1,N1
            DO 6 J=2,N1
               I1 = J - 1
               DP(I,I1,K) = I1 * P(I,J,K)
    6       CONTINUE
            DP(I,N1,K) = 0.D0
    7    CONTINUE
    8 CONTINUE
      RETURN
C     ------   DERIVATION SELON Z   ------
    9 DO 12 J=1,N1
         DO 11 I=1,N1
            DO 10 K=2,N1
               I1 = K - 1
               DP(I,J,I1) = I1 * P(I,J,K)
   10       CONTINUE
            DP(I,J,N1) = 0.D0
   11    CONTINUE
   12 CONTINUE
C
      RETURN
C     ------   ERREURS   ------
   13 WRITE (IMPRIM,100) N1
      STOP
      END
