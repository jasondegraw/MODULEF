      SUBROUTINE CHVDIR (NTYP,IC,A1,F1)
C
C***********************************************************************
C     BUT : DANS LE CADRE D'UN PROBLEME DE CONTACT DE DEUX SOLIDES
C           DEFORMABLES ET POUR UNE RESOLUTION PAR LA METHODE DE
C           GAUSS-SEIDEL AVEC CONDENSATION, CHANGEMENT DE VARIABLE
C           AU DEPART.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER         IC(NBNS,2),NTYP(NTDL,2)
      REAL            A1(NBNS,NBNS),F1(NBNS)
      COMMON /CTFPAR/ NTDL,CTFPA1(9),NBNS,CTFPA2(4)
C
      DO 2 J=1,NBNS
      IEQ  = IC(J,1)
      ICOD = NTYP(IEQ,1)
      IF (ICOD.GT.2)  THEN
         JS = IC(J,2)
         IF (NTYP(IEQ,2).GT.IEQ)  THEN
            DO 1 I=1,NBNS
            A1(JS, I) = A1(JS, I)-A1(J,I)
    1       A1( I,JS) = A1( I,JS)-A1(I,J)
            A1(JS,JS) = A1(JS,JS)-A1(J,J)
            F1(JS)    = F1(JS)-F1(J)
         END IF
      END IF
    2 CONTINUE
C
      END
