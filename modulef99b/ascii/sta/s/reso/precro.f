      SUBROUTINE PRECRO(M,NTY,LPAGE,NHYP,NSMA,I1,I2,IAD,LDIA,IMN)
C **********************************************************************
C                            PRECRO
C **********************************************************************
C BUT  : RESERVE POUR LA METHODE DE CROUT 2 PAGES DE DIMENSION LPAGE ET
C ---    UN TABLEAU DE TAILLE MAXIMALE LDIA POUR LES ELTS DIAGONAUX +
C        UN TABLEAU AUXILIAIRE:MAN
C PROGRAMMEUR  : P. VAN INGELANDT    LILLE I   919222
C **********************************************************************
      DIMENSION M(*)
      NBREMO=1
      IF(NTY.EQ.5) NBREMO=2
      I3A=0
      I4A=0
      CALL READRE(NTY,':A3A',I3A,LPAGE,M,NUMC)
      I1=I3A
      CALL READRE(NTY,':A4A',I4A,LPAGE,M,NUMC)
      I2=I4A
      LDIA=NHYP*NSMA*NBREMO
      CALL MAXTAM(M,IAMAX,LMAX)
      NSMA1=NSMA*NBREMO
      IF(LMAX .GE.LDIA )NSMA1=1
      NN=LMAX/NSMA1
      IF(LMAX.LT.LDIA ) LDIA=(NN-1)*NSMA1
      IAD=0
      IMN=0
      CALL READRE(NTY,':MAN',IMN,NSMA1,M,NUMC)
      CALL READRE(NTY,':DIA',IAD,LDIA,M,NUMC)
      END
