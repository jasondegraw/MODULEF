      SUBROUTINE PN3LAP(N1,P,DXXP,DYYP,DZZP,DXYP,DXZP,DYZP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECHERCHE DES COEFFICIENTS DE LA DIFFERENTIELLE SECONDE DE P
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  N1     : DEGRE + 1 DU POLYNOME P EN CHACUNE DES VARIABLES
C  P      : TABLEAU A 3 INDICES CONTENANT LES COEFFICIENTS DU POLYNOME
C           P(I,J,K) = COEFFICIENT DE X**(I-1) Y**(J-1) Z**(K-1)
C  PARAMETRES RESULTATS :
C  --------------------
C  DXXP-DYYP-DZZP-DXYP-DXZP-DYZP    : DIFFERENTIELLE SECONDE DE P.
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. D'HENNEZEL MARS 1992
C  ....................................................................
      DOUBLE PRECISION P(N1,N1,N1),DXXP(N1,N1,N1),DYYP(N1,N1,N1),
     &   DZZP(N1,N1,N1),DXYP(N1,N1,N1),DXZP(N1,N1,N1),DYZP(N1,N1,N1)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' %% ERREUR PN3LAP : P DE DEGRES',I12,' **3 TROP PETIT'/)
C
      IF ( N1 .GT. 2 ) THEN
C     ------   DERIVATION SELON XX   ------
      DO 4 K=1,N1
         DO 3 J=1,N1
            DO 2 I=3,N1
               I1 = I - 1
               I2 = I - 2
               DXXP(I2,J,K) = I1 * I2 * P(I,J,K)
    2       CONTINUE
            DXXP(N1,J,K)   = 0.D0
            DXXP(N1-1,J,K) = 0.D0
    3    CONTINUE
    4 CONTINUE
C     ------   DERIVATION SELON YY   ------
      DO 8 K=1,N1
         DO 7 I=1,N1
            DO 6 J=3,N1
               I1 = J - 1
               I2 = J - 2
               DYYP(I,I2,K) =  I1 * I2 * P(I,J,K)
    6       CONTINUE
            DYYP(I,N1,K)   = 0.D0
            DYYP(I,N1-1,K) = 0.D0
    7    CONTINUE
    8 CONTINUE
C     ------   DERIVATION SELON ZZ   ------
      DO 12 J=1,N1
         DO 11 I=1,N1
            DO 10 K=3,N1
               I1 = K - 1
               I2 = K - 2
               DZZP(I,J,I2) = I1 * I2  * P(I,J,K)
   10       CONTINUE
            DZZP(I,J,N1)   = 0.D0
            DZZP(I,J,N1-1) = 0.D0
   11    CONTINUE
   12 CONTINUE
      ELSE
      DO 22 I=1,N1
      DO 22 J=1,N1
      DO 22 K=1,N1
         DXXP(I,J,K) = 0.D0
         DYYP(I,J,K) = 0.D0
         DZZP(I,J,K) = 0.D0
   22 CONTINUE
      ENDIF
C
      IF (N1.GT.1) THEN
C
C     ------   DERIVATION SELON XY   ------
      DO 15 K=1,N1
         DO 14 I=2,N1
            DO 13 J=2,N1
               I1 = I - 1
               J1 = J - 1
               DXYP(I1,J1,K) = I1 * J1  * P(I,J,K)
 13         CONTINUE
 14      CONTINUE
         DXYP(N1,N1,K)   = 0.D0
         DXYP(N1,N1-1,K)   = 0.D0
         DXYP(N1-1,N1,K)   = 0.D0
 15   CONTINUE
C     ------   DERIVATION SELON XZ   ------
      DO 18 J=1,N1
         DO 17 I=2,N1
            DO 16 K=2,N1
               I1 = I - 1
               K1 = K - 1
               DXZP(I1,J,K1) = I1 * K1  * P(I,J,K)
 16         CONTINUE
 17      CONTINUE
         DXZP(N1,J,N1)   = 0.D0
         DXZP(N1,J,N1-1)   = 0.D0
         DXZP(N1-1,J,N1)   = 0.D0
 18   CONTINUE
C
C     ------   DERIVATION SELON YZ   ------
      DO 21 I=1,N1
         DO 20 J=2,N1
            DO 19 K=2,N1
               J1 = J - 1
               K1 = K - 1
               DYZP(I,J1,K1) = J1 * K1  * P(I,J,K)
 19         CONTINUE
 20      CONTINUE
         DYZP(I,N1,N1) = 0.D0
         DYZP(I,N1-1,N1) = 0.D0
         DYZP(I,N1,N1-1) = 0.D0
 21   CONTINUE
C
      ENDIF
      RETURN
      END
