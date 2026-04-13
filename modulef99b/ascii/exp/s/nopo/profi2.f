      SUBROUTINE PROFI2(NCHOIX,NCHAR,NEXNUM,NOD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  S.P. DE PROFIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : LUCIEN MARRO ; SNIAS CANNES
C  ...................................................................
      DIMENSION NCHOIX(*),NCHAR(*)
C
      IF (NCHAR(1).GT.NCHOIX(1)) RETURN
      IF (NCHAR(1).EQ.NCHOIX(1)) GO TO 200
      NEXNUM=NOD
      DO 10 I=1,3
   10 NCHOIX(I)=NCHAR(I)
      RETURN
  200 IF(NCHAR(2).GT.NCHOIX(2)) RETURN
      IF (NCHAR(2).EQ.NCHOIX(2)) GO TO 300
      NEXNUM=NOD
      DO 210 I=1,3
  210 NCHOIX(I)=NCHAR(I)
      RETURN
  300 IF(NCHAR(3).GE.NCHOIX(3)) RETURN
      NEXNUM=NOD
      DO 310 I=1,3
  310 NCHOIX(I)=NCHAR(I)
      END
