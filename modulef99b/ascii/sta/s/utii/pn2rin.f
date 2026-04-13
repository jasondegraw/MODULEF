      SUBROUTINE PN2RIN(NPOUQ,N1,P, VINTEG)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   SP PN2RIN
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INTEGRATION DU POLYNOME PRODUIT P SUR L ELEMENT DE REFERENCE
C ---
C       VOIR COMMENTAIRES PN2DIN .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C ......................................................................
      DIMENSION P(N1,N1)
C
C    AIGUILLAGE SELON L ELEMENT DE REFERENCE
C
      VINTEG = 0.
      IF ( NPOUQ-1 ) 1,4,4
C
C    LE TRIANGLE
C
    1 FAI1 = 1.
C
C    FAI1 = FACTORIELLE(I-1)
C    FAIJ = FACTORIELLE(I+J)
C
      DO 3 I=1,N1
         FAI1 = FAI1 * MAX0(1,I-1)
         FAJ1 = 1.
         FAIJ = FAI1 * I
         DO 2 J=1,N1
            FAJ1 = FAJ1 * MAX0(1,J-1)
            FAIJ = FAIJ * (I+J)
            VINTEG = VINTEG + P(I,J) * FAI1 * FAJ1 / FAIJ
    2    CONTINUE
    3 CONTINUE
      RETURN
C
C    LE CARRE
C
    4 DO 6 I=1,N1
         DO 5 J=1,N1
            VINTEG = VINTEG + P(I,J) / (I * J)
    5    CONTINUE
    6 CONTINUE
      END
