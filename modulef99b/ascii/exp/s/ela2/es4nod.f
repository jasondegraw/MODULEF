      SUBROUTINE ES4NOD(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  POINT,LPOINT,NOREF,NDSM,BE)
C **********************************************************************
C     BUT: CALCUL DES NDSM SECONDS MEMBRES DE L'ELEMENT LINK4NOD
C     ~~~
C ======================================================================
C     PROGRAMMEUR : N.TAKORABET  CEBTP/SES  ST-REMY (PARIS) MAI/1987
C ======================================================================
C
      DOUBLE PRECISION BE(NDSM,*),POINT(NDSM,*)
      DIMENSION NOREF(*)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 8*NBREMO*NDSM
      NSTOC  =-1
C
      IF (NOCAL.EQ.2) GO TO 10
      NINDI  = 2
      LPOINT = NDSM*8*NBREMO
      RETURN
   10 CONTINUE
C
C  BOUCLE SUR LES CAS DE CHARGES
C  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      DO 20 I=1,NDSM
          BE(I,1) = POINT(I,1)
          BE(I,2) = POINT(I,2)
          BE(I,3) = POINT(I,3)
          BE(I,4) = POINT(I,4)
          BE(I,5) = POINT(I,5)
          BE(I,6) = POINT(I,6)
          BE(I,7) = POINT(I,7)
          BE(I,8) = POINT(I,8)
   20 CONTINUE
C
      END
