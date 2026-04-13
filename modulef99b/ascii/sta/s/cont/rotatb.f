      SUBROUTINE ROTATB (SM,NNCV,TRIGOG,NBNZA)
C
C***********************************************************************
C     BUT : REALISATION DES CHANGEMENTS DE BASE LOCAUX DE (X,Y) EN
C           (NORMALE,TANGENTE) POUR LES EQUATIONS DE CONTACT/FROTTEMENT
C           SUR LE SECOND MEMBRE SM.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER          DEB,FIN,NBNZA(2,NBZC),NNCV(2,NBNC),ZONE
      DOUBLE PRECISION A1,A2,SM(NTDL),DC,DS,TRIGOG(4,NBZC)
      COMMON /CTFPAR/  NTDL,CTFPA1(4),NBZC,CTFPA2,NBNC,CTFPA3(7)
C
      FIN = 0
      DO 1 ZONE=1,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEB   = FIN+1
      FIN   = FIN+NBNDZ
      DS    = TRIGOG(2,ZONE)
      DC    = TRIGOG(3,ZONE)
*
      DO 1 INOD=DEB,FIN
      LIG2     = 2*NNCV(1,INOD)
      LIG1     = LIG2-1
      A1       = SM(LIG1)
      A2       = SM(LIG2)
      SM(LIG1) =  A1*DC + A2*DS
      SM(LIG2) = -A1*DS + A2*DC
    1 CONTINUE
C
      END
