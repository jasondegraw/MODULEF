      SUBROUTINE RECOT2(NOP21,NOP22,NOP23,NBPOC,IEB,NB21,NB22,NB23)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECOLLER LES TABLEAUX NOP2 ET B2 SI IEB = 1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE 1986
C  ...................................................................
      DIMENSION NOP21(*),NOP22(*),NOP23(*),NB21(*),NB22(*),NB23(*)
  100 FORMAT(' %% ERREUR RECOT2 : NCOPNP DOIT ETRE EGAL A 0 ')
  110 FORMAT(' %% ERREUR RECOT2 : S.D. B : ',A,A,I6,I6)
  120 FORMAT(' %% ERREUR RECOT2 : ND = 0 , CAS NON TRAITE ')
      IMPRIM = IINFO('I')
      NOP23(1) = IEGAL('DIMENSION ESPACE',NOP21(1),NOP22(1))
      NOP23(2) = MAX(NOP21(2),NOP22(2))
      NOP23(3) = MAX(NOP21(3),NOP22(3))
      NCOPNP   = NOP21(4) + NOP22(4)
      IF ( NCOPNP .EQ. 0 ) THEN
          WRITE (IMPRIM,100)
         STOP
      END IF
      NOP23(4) = 1
      DO 1 I=5,21
         NOP23(I) = NOP21(I) + NOP22(I)
    1 CONTINUE
      NOP23(15) = NOP23(15) - NBPOC
      NOP23(22) = NOP23(15)
      NOP23(23) = IEGAL('TYPE DES VALEURS COOR.',NOP21(23),NOP22(23))
      NOP23(24) = - 100
      NOP23(25) = NOP21(25) + NOP22(25)
      NOP23(26) = NOP21(26) + NOP22(26)
      NOP23(27) = IEGAL('TYPE DES AXES DES COOR.',NOP21(27),NOP22(27))
C
      IF ( IEB .EQ. 1 ) THEN
         ND1 = NB21(9)
         ND2 = NB22(9)
         IF ( ND1 .EQ. 0  ) THEN
            WRITE (IMPRIM,120)
            STOP
         END IF
         IF ( ND1 .NE. ND2 ) THEN
            WRITE (IMPRIM,110) ' ND1 ET ND2 ',ND1,ND2
            STOP
         END IF
         NB23(9) = ND1
         NBLOC1 = NB21(6)
         NBLOC2 = NB22(6)
         IF ( NBLOC1 .NE. 1   .OR.  NBLOC1 .NE. NBLOC2 ) THEN
            WRITE (IMPRIM,110) ' NBLOC1 ET NBLOC2 ',NBLOC1,NBLOC2
            STOP
         END IF
         NB23(6) = NBLOC1
         NTYT1 = NB21(1)
         NTYT2 = NB22(1)
         IF ( NTYT1 .NE. NTYT2 ) THEN
            WRITE (IMPRIM,110) ' NTYT1 ET NTYT2 ',NTYT1,NTYT2
            STOP
         END IF
         NB23(1) = NTYT1
         NDSM1 = NB21(3)
         NDSM2 = NB22(3)
         IF ( NDSM1 .NE. 1  .OR.  NDSM2 .NE. 1 ) THEN
            WRITE (IMPRIM,110) ' NDSM1 ET NDSM2 ',NDSM1,NDSM2
            STOP
         END IF
         NB23(3) = NDSM1
         NOE1 = NB21(7)
         NOE2 = NB22(7)
         NBBLO1 = NB21(8)
         NBBLO2 = NB22(8)
         IF ( NBBLO1 .NE. NBBLO2 ) THEN
            WRITE (IMPRIM,110) ' NBBLO1 ET NBBLO2 ',NBBLO1,NBBLO2
            STOP
         END IF
         NB23(2) = NB21(2)
         NB23(7) = NOE1 + NOE2 - NBPOC
         NB23(4) = NB23(7) * ND1
         NB23(5) = NB21(5)
         NB23(8) = NBBLO1
         NB23(10) = NB23(4)
         NB23(11) = NB21(11)
      END IF
      END
