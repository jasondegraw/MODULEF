      SUBROUTINE RECOT3(NOP31,NBGEM1,NOP32,NBGEM2,LNOP51,NOP33,
     +           IEB,NB31,NB32,NB33,NB23)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  RECOLLER LES TABLEAUX NOP3 ET B3 SI IEB = 1
C  --
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE 1986
C  ...................................................................
      DIMENSION NOP31(*),NOP32(*),NB31(*),NB32(*),NOP33(*),NB33(*),
     +          NB23(*)
      IF ( NBGEM1 .NE. 0 ) THEN
         CALL TRTATA(NOP31,NOP33,NBGEM1)
      END IF
      IF ( NBGEM2 .NE. 0 ) THEN
         DO 1 I=1,NBGEM2
            NOP33(I+NBGEM1) = NOP32(I) + LNOP51
    1    CONTINUE
      END IF
      IF ( IEB .NE. 0 ) THEN
         NTDL = NB23(10)
         NB33(2) = NTDL
      END IF
      END
