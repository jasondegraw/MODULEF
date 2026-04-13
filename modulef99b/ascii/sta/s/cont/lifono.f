      SUBROUTINE LIFONO (NBDELI,NUMDL,SM)
C
C***********************************************************************
C     BUT : LECTURE DES FORCES NODALES IMPOSEES D.-L. PAR D.-L..
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER          NUMDL(*)
      DOUBLE PRECISION SM(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      DO 1 I=1,NBDELI
      CALL LIBENT (NUMEDL)
      CALL LIBRSP (FORCE)
      NUMDL(I)   = NUMEDL
    1 SM(NUMEDL) = DBLE (FORCE)
C
      DO 2 I=1,NBDELI-1
      DO 2 J=1,NBDELI-I
      L = J + 1
      IF (NUMDL(J).GT.NUMDL(L))  THEN
         NUMEDL   = NUMDL(J)
         NUMDL(J) = NUMDL(L)
         NUMDL(L) = NUMEDL
      END IF
    2 CONTINUE
C
      END
