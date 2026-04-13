      SUBROUTINE ROTACL (BDCL3,BDCL4,TRIGOG,IDNC)
C
C***********************************************************************
C     BUT : DESCRIPTION EN REPERES LOCAUX (N,T) DES CONDITIONS AUX
C           LIMITES IMPOSEES SUR DES NOEUDS 'MIXTES' CONTACT - C.-L..
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1991                :
C-----------------------------------------------------------------------
C
      INTEGER          BDCL3(3,*),IDNC(2,*)
      DOUBLE PRECISION BDCL4(*),TRIGOG(4,*)
      COMMON /CTFPAR/  CTFPA1(3),NB,CTFPA2(3),NBNC,CTFPA3(7)
C
C - - PRISE EN COMPTE DES ROTATIONS SUR LES NOEUDS MIXTES
C
      DO 2 I=1,NB
      ND = BDCL3(2,I)
      DO 1 J=1,NBNC
      IF (IDNC(1,J).EQ.ND) THEN
         BDCL3(3,I) =  2
         NUMZON     =  IDNC(2,J)
         IF (DABS (BDCL4(I)).GT.1.D-20)
     .                           BDCL4(  I) = -BDCL4(I)*TRIGOG(2,NUMZON)
         GOTO 2
      END IF
    1 CONTINUE
    2 CONTINUE
C
      END
