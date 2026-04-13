      SUBROUTINE RECOT1(M1,M2,NOP03,NOP11,L11,NOP12,L12,NOMTA1,IATA1,
     +   LTA1,NTNOPS,IEB,NB03,NB11,L21,NB12,L22,NOMTA2,IATA2,LTA2,NTBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECOLLER LES TABLEAUX NOP1 ET B1 SI IEB = 1
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE 1986
C  ...................................................................
      DIMENSION M1(*),M2(*),NOP03(*),NOP11(*),NOP12(*),
     +               NB03(*),NB11(*),NB12(*)
  100 FORMAT(' LECTURE DES ',I6,' TABLEAUX A ASSOCIER A ',A)
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      CALL AJASS(M1,M2,NOP11,L11,NOP12,L12,NOMTA1,IATA1,LTA1,NTAB)
      NTAB = NTAB + NTNOPS
      IF ( NTNOPS .GT. 0 ) THEN
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,100) NTNOPS,'NOPO'
         CALL COTASD(M2,NTNOPS,NTAB,NOMTA1,IATA1,LTA1)
      END IF
      NOP03(32) = NTAB
      IF ( IEB .EQ. 1 ) THEN
         CALL AJASS(M1,M1,NB11,L21,NB12,L22,NOMTA2,IATA2,LTA2,NTAB)
         NTAB = NTAB + NTBS
         IF ( NTBS .GT. 0 ) THEN
            IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,100) NTBS,'B'
            CALL COTASD(M1,NTBS,NTAB,NOMTA2,IATA2,LTA2)
         END IF
         NB03(32) = NTAB
      ELSE
         IATA2 = 0
         LTA2  = 0
      END IF
      END
