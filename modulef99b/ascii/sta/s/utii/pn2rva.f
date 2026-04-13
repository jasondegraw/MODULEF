      SUBROUTINE PN2RVA(N1,P,X,Y, VAPXY)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   SP PN2RVA
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : VALEUR DU POLYNOME PRODUIT P AU POINT X , Y
C ---
C       VOIR COMMENTAIRES PN2DVA
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C ......................................................................
      DIMENSION P(N1,N1)
C
      VAPXY = 0.
      XI1   = 1.
      DO 2 I=1,N1
         YI1 = 1.
         DO 1 J=1,N1
            VAPXY = VAPXY + P(I,J) * XI1 * YI1
            YI1 = YI1 * Y
    1    CONTINUE
         XI1 = XI1 * X
    2 CONTINUE
C
      IF ( ABS(VAPXY) .LT. 1.E-7 ) VAPXY = 0.
      END
