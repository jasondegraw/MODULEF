      SUBROUTINE PN3RVA(N1,P,X,Y,Z, VAPXYZ)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   SP PN3RVA
C                   ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : VALEUR DU POLYNOME PRODUIT P AU POINT X , Y , Z
C ---
C       VOIR COMMENTAIRES PN3DVA .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1979
C ......................................................................
      DIMENSION P(N1,N1,N1)
C
      VAPXYZ = 0.
      XI1    = 1.
      DO 3 I=1,N1
         YI1 = 1.
         DO 2 J=1,N1
            XYI1 = XI1 * YI1
            ZI1  = 1.
            DO 1 K=1,N1
               VAPXYZ = VAPXYZ + P(I,J,K) * XYI1 * ZI1
               ZI1    = ZI1    * Z
    1       CONTINUE
            YI1 = YI1 * Y
    2    CONTINUE
         XI1 = XI1 * X
    3 CONTINUE
C
      IF ( ABS(VAPXYZ) .LT. 1.E-7 ) VAPXYZ = 0.
      END
