      SUBROUTINE CHARP1 (NDGAMA,COOL,COOEXT,NBORD,LOXN,DF,SM)
C
C***********************************************************************
C     BUT : CALCUL DES FORCES NODALES IMPOSEES A PARTIR DE LA DONNEE
C           DES DENSITES DE FORCE PAR PORTIONS DE FRONTIERE POUR DES
C           PROBLEMES D'ELASTICITE PLANE :
C           CAS PARTICULIER OU UN SEUL NOEUD EST CHARGE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          LOXN
      INTEGER          NBORD(2)
      REAL             DF(2)
      DOUBLE PRECISION COOEXT(4),COOL(2),FID,FIG,F1D,F1G,F2D,F2G,H1,H2,
     .                 PHI1,PHI2,SM(2*NOE),X,Y
      COMMON /CTFPAR/  CTFPA1,NOE,CTFPA2(13)
C
      IF (.NOT.LOXN)  THEN
         WRITE (IINFO ('I'),'(//''  %% ERREUR CHARP1 :''/'' LORSQUE UN S
     .EUL NOEUD EST CHARGE, LA DENSITE DE FORCE DOIT ETRE EXPRIMEE''/'' 
     .- EN REPERES (X,Y) [OU (R,THETA)] ET NON PAS (N,T)...'')')
         CALL ARRET (205)
      END IF
C
      PHI1 = DBLE (DF(1))
      PHI2 = DBLE (DF(2))
      IEQ2 = 2*NDGAMA
      IEQ1 = IEQ2-1
C
C - - FORCE IMPOSEE AU NOEUD CHARGE
C
      IF (NBORD(1).EQ.0)  THEN
         X   = DABS (COOL(1)-COOEXT(1))
         Y   = DABS (COOL(2)-COOEXT(2))
         H1  = DSQRT (X*X+Y*Y)
         FIG = .5D0*H1
         F1G = PHI1*FIG
         F2G = PHI2*FIG
      ELSE
         F1G = 0.D0
         F2G = 0.D0
      END IF
*
      IF (NBORD(2).EQ.0)  THEN
         X   = DABS (COOL(1)-COOEXT(3))
         Y   = DABS (COOL(2)-COOEXT(4))
         H2  = DSQRT (X*X+Y*Y)
         FID = .5D0*H2
         F1D = PHI1*FID
         F2D = PHI2*FID
      ELSE
         F1D = 0.D0
         F2D = 0.D0
      END IF
*
      SM(IEQ1) = SM(IEQ1)+F1G+F1D
      SM(IEQ2) = SM(IEQ2)+F2G+F2D
C
      END
