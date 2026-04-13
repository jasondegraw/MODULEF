      SUBROUTINE ES2NOD(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  POINT,LPOINT,NOREF,NDSM,BE)
C *********************************************************************
C     BUT: CALCUL DES NDSM SECONDS MEMBRES DE ELEMENT LINK2NOD
C     ~~~
C ======================================================================
C     PROGRAMMEUR : N.TAKORABET CEBTP/SES ST-REMY (PARIS) DEC/1986
C ======================================================================
      DOUBLE PRECISION BE(NDSM,*),POINT(NDSM,*)
      DIMENSION NOREF(*)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = NDSM*4*NBREMO
      NSTOC  =-1
C
      IF (NOCAL.EQ.2) GO TO 10
      NINDI  = 2
      LPOINT = NDSM*4*NBREMO
      RETURN
   10 CONTINUE
C
C  BOUCLE SUR LES NDSM CAS CHARGES
C  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      DO 20 I=1,NDSM
          BE(I,1) = POINT(I,1)
          BE(I,2) = POINT(I,2)
          BE(I,3) = POINT(I,3)
          BE(I,4) = POINT(I,4)
   20 CONTINUE
C
      END
