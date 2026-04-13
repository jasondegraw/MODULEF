      SUBROUTINE PN2RDE(NODERI,N1,P, DP)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   SP PN2RDE
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECHERCHE DES COEFFICIENTS DU POLYNOME DERIVE DP DE P
C ---
C      VOIR COMMENTAIRES DE PN2DDE .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C ......................................................................
      DIMENSION P(N1,N1),DP(N1,N1)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT('0ERREUR PN2RDE : P DE DIMENSION N1=',I12,' **2 AU LIEU DE
     +> 0'/)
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
         DP(N1,J) = 0.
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
         DP(I,N1) = 0.
    6 CONTINUE
C
    7 RETURN
C
C    ERREURS
C
    8 WRITE (IMPRIM,100) N1
      STOP
      END
