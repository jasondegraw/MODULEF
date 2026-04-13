      SUBROUTINE CHARA1 (NDGAMA,COOL,COOEXT,NBORD,LOXN,DF,SM)
C
C***********************************************************************
C     BUT : CALCUL DES FORCES NODALES IMPOSEES A PARTIR DE LA DONNEE
C           DES DENSITES DE FORCE PAR PORTIONS DE FRONTIERE POUR DES
C           PROBLEMES A SYMETRIE DE REVOLUTION :
C           CAS PARTICULIER OU UN SEUL NOEUD EST CHARGE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          LOXN
      INTEGER          NBORD(2)
      REAL             DF(2)
      DOUBLE PRECISION COOEXT(4),COOL(2),FID,FIG,F1D,F1G,F2D,F2G,H1,H2,
     .                 PI,PIPHI1,PIPHI2,RI,SM(NTDL),THEATA,THETA1,
     .                 THETA2,X,Y
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      IF (.NOT.LOXN)  THEN
         WRITE (IINFO ('I'),'(//''  %% ERREUR CHARA1 :''/'' LORSQUE UN S
     .EUL NOEUD EST CHARGE, LA DENSITE DE FORCE DOIT ETRE EXPRIMEE''/'' 
     .- EN REPERES (X,Y) [OU (R,THETA)] ET NON PAS (N,T)...'')')
         CALL ARRET (204)
      END IF
C
      PI     = DACOS (-1.D0)
      PIPHI1 = PI*DBLE (DF(1))
      PIPHI2 = PI*DBLE (DF(2))
      IEQ2   = 2*NDGAMA
      IEQ1   = IEQ2-1
C
C - - FORCE IMPOSEE AU NOEUD CHARGE
C
      IF (NBORD(1).EQ.0)  THEN
         RI     = COOEXT(1)
         X      = DABS (COOL(1)-   RI    )
         Y      = DABS (COOL(2)-COOEXT(2))
         H1     = DSQRT (X*X+Y*Y)
         THETA1 = THEATA (X,Y)
         FIG    = H1*(RI-DSIN (THETA1)/3.D0)
         F1G    = PIPHI1*FIG
         F2G    = PIPHI2*FIG
      ELSE
         F1G    = 0.D0
         F2G    = 0.D0
      END IF
*
      IF (NBORD(2).EQ.0)  THEN
         RI     = COOL(1)
         X      = DABS (  RI   -COOEXT(3))
         Y      = DABS (COOL(2)-COOEXT(4))
         H2     = DSQRT (X*X+Y*Y)
         THETA2 = THEATA (X,Y)
         FID    = H2*(RI+DSIN (THETA2)/3.D0)
         F1D    = PIPHI1*FID
         F2D    = PIPHI2*FID
      ELSE
         F1D    = 0.D0
         F2D    = 0.D0
      END IF
*
      SM(IEQ1) = SM(IEQ1)+F1G+F1D
      SM(IEQ2) = SM(IEQ2)+F2G+F2D
C
      END
