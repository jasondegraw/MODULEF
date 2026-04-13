      SUBROUTINE CHGBMG (NNCV,TRIGOG,NBNZA,UXY)
C
C***********************************************************************
C     BUT : OPERER LES CHANGEMENTS DE BASE LOCAUX (N,T) EN (X,Y) SUR LE
C           VECTEUR DEPLACEMENTS SOLUTION UXY.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUILLET 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER          DEB,FIN,NBNZA(2,NBZC),NNCV(2,NBNC),ZONE
      DOUBLE PRECISION C,S,TRIGOG(4,NBZC),UXY(NTDL),V(2)
      COMMON /CTFPAR/  NTDL,CTFPA1(4),NBZC,CTFPA2,NBNC,CTFPA3(7)
C
      FIN   = 0
      DO 2 ZONE=1,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEB   = FIN+1
      FIN   = FIN+NBNDZ
      S     = TRIGOG(2,ZONE)
      C     = TRIGOG(3,ZONE)
      DO 2 J=DEB,FIN
      IDEC  = 2*NNCV(1,J)-2
      DO 1 I=1,2
    1 V(I)  = UXY(IDEC+I)
      IEQ1  = IDEC+1
      IEQ2  = IDEC+2
      UXY(IEQ1) =  V(1)*C - V(2)*S
    2 UXY(IEQ2) =  V(1)*S + V(2)*C
C
      END
