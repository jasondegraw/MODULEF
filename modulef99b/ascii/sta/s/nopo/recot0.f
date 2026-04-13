      SUBROUTINE RECOT0(NINOPS,NOP03,IEB,NIBS,NB03)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECOLLER LES NOP0 ET LES B0 SI IEB = 1
C  ---
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE 1986
C  ...................................................................
      CHARACTER*80 KINFO,NTITRE,NOMCRE*24,DATE*8,DATES*8
      DIMENSION NOP03(*),NB03(*)
      NTITRE = KINFO('TITRE')
      DO 1 I=1,20
         I1 = 4*(I-1) + 1
         I2 = 4*I
         NOP03(I) = ICHAR4(NTITRE(I1:I2))
    1 CONTINUE
      DATES = KINFO('DATE')
      DATE = DATES(5:6)//'/'//DATES(3:4)//'/'//DATES(1:2)
      DO 2 I=1,2
         I1 = 4*(I-1) + 1
         I2 = 4*I
         NOP03(20+I) = ICHAR4(DATE(I1:I2))
    2 CONTINUE
      NOMCRE = KINFO('UTILISATEUR')
      DO 3 I=1,6
         I1 = 4*(I-1) + 1
         I2 = 4*I
         NOP03(22+I) = ICHAR4(NOMCRE(I1:I2))
    3 CONTINUE
      NOP03(29) = ICHAR4('NOPO')
      NOP03(30) = NINOPS
      NOP03(31) = 0
      NOP03(32) = 0
      IF ( IEB .EQ. 1 ) THEN
         CALL TRTATA(NOP03,NB03,28)
         NB03(29) = ICHAR4('B   ')
         NB03(30) = NIBS
         NB03(31) = 0
         NB03(32) = 0
      END IF
      END
