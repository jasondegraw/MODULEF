      SUBROUTINE CON2SO (NREF,COOR,NUREFC)
C
C***********************************************************************
C     BUT : DETERMINER SI LE PROBLEME EST DU TYPE CONTACT DE 2 SOLIDES :
C           ON ESTIME QU'IL SUFFIT QUE DEUX NOEUDS DE CONTACT DE
C           REFERENCES DIFFERENTES AIENT LES MEMES COORDONNEES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL          CDUNS
      INTEGER          NREF(NOE),NUREFC(NBZC),ZONE
      DOUBLE PRECISION COOR(2,NOE),X,X0,Y,Y0
      COMMON /CTFPAR/  CTFPA1,NOE,CTFPA2(3),NBZC,CTFPA3(9)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(12)
C
      IF (NBZC.EQ.1)  RETURN
C
      DO 4 ZONE=1,NBZC
      NREFZ0 = NUREFC(ZONE)
*
      DO 1 I=1,NOE
      IF (NREF(I).EQ.NREFZ0)  THEN
         X0 = COOR(1,I)
         Y0 = COOR(2,I)
         GOTO 2
      END IF
    1 CONTINUE
*
    2 DO 4 IZONE=1,NBZC
      IF (IZONE.NE.ZONE)  THEN
         NREFZI = NUREFC(IZONE)
*
         DO 3 I=1,NOE
         IF (NREF(I).EQ.NREFZI)  THEN
            X = COOR(1,I)-X0
            Y = COOR(2,I)-Y0
            IF (DSQRT (X*X + Y*Y) .LT. 1.D-10)  THEN
               CDUNS = .TRUE.
               RETURN
            END IF
         END IF
    3    CONTINUE
      END IF
    4 CONTINUE
C
      END
