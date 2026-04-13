      SUBROUTINE PN3RIN(NPOUQ,N1,P, VINTEG)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   SP PN3RIN
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INTEGRATION DU POLYNOME PRODUIT P SUR L ELEMENT DE REFERENCE
C ---
C       VOIR COMMENTAIRES PN3DIN .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C ......................................................................
      DIMENSION P(N1,N1,N1)
C
C    AIGUILLAGE SELON L ELEMENT DE REFERENCE
C
      VINTEG = 0.
      IF ( NPOUQ-1 ) 1,7,1
C
C    LE TETRAEDRE ET LE PENTAEDRE
C
    1 FAI1 = 1.
C
C    FAI1 = FACTORIELLE(I-1)
C    FAIJ = FACTORIELLE(I+J)
C    FAIJK= FACTORIELLE(I+J+K)
C
      DO 6 I=1,N1
         FAI1 = FAI1 * MAX0(1,I-1)
         FAJ1 = 1.
         FAIJ = FAI1 * I
         DO 5 J=1,N1
            FAJ1 = FAJ1 * MAX0(1,J-1)
            V    = FAI1 * FAJ1
            FAIJ = FAIJ * (I+J)
            IF ( NPOUQ .EQ. 2 ) GOTO 3
C
C                LE TETRAEDRE
C
            FAK1 = 1.
            FAIJK= FAIJ
            DO 2 K=1,N1
               FAK1 = FAK1 * MAX0(1,K-1)
               FAIJK= FAIJK* (I+J+K)
               VINTEG = VINTEG + P(I,J,K) * V * FAK1 / FAIJK
    2       CONTINUE
            GOTO 5
C
C                LE PENTAEDRE
C
    3       DO 4 K=1,N1
               VINTEG = VINTEG + P(I,J,K) * V / (FAIJ * K)
    4       CONTINUE
    5    CONTINUE
    6 CONTINUE
      RETURN
C
C    L HEXAEDRE
C
    7 DO 10 I=1,N1
         DO 9 J=1,N1
            DO 8 K=1,N1
               VINTEG = VINTEG + P(I,J,K) / (I * J * K)
    8       CONTINUE
    9    CONTINUE
   10 CONTINUE
      END
