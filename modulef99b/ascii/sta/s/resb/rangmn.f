      SUBROUTINE RANGMN(RANG,KMC,IO)
C **********************************************************************
C                            RANGMN
C **********************************************************************
C  BUT DU  SOUS-PROGRAMME
C -----------------------
C  CE S.P. DETERMINE LE RANG(IO) MINIMAL => RENVOI SUR DISQUE
C  DE LA PAGE IO
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      INTEGER RANG(KMC)
      I1=RANG(1)
      IO=1
      DO 1 I=2,KMC
      IF(RANG(I).LT.I1) IO=I
    1 CONTINUE
      END
