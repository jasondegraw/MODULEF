      SUBROUTINE ARBRE(NDR,NG,IG,NAB,LVL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. ARBRE
C           ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :      DESCENDANCE DU GRAPHE.LE NOMBRE DE NIVEAU APPROXIME LE
C            DIAMETRE DU GRAPHE POUR LES PARAMETRES DE STABILITE DE
C            LA COMBINAISON.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : LUCIEN MARRO ; SNIAS CANNES (93) 47 96 00 POSTE 1428
C ......................................................................
      DIMENSION  NG(*),IG(*),NAB(*),LVL(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/UTIL/ N,NIVD,LMAX1,IDELTA,ICONT,INSTAB,MULT,IFORT,
     +             NUMST,NIVO(50)
      COMMON /TRAVA1/ IFILL1(29),IMPRE,IFILL2(3)
   12 FORMAT (' NOMBRE DE NIVEAUX DE DESCENDANCE=',I5)
C
      DO 50  I=1,N
      LVL(I)=0
   50 NAB(I)=0
C
C      LMAX=1
      LNS=1
      INOW=1
C      LNSM=1
      LNST=LNS+1
      NKS=1
      LVL(NDR)=1
      NAB(1)=NDR
  100 LNS=LNS+1
  200 NOD=NAB(INOW)
      NNI=IG(NOD)+1
      INI=IG(NOD+1)-1
      DO 300 KJ=NNI,INI
      NRX=NG(KJ)
      IF(LVL(NRX).NE.0) GO TO 300
      LVL(NRX)=LNS
      NKS=NKS+1
      NAB(NKS)=NRX
  300 CONTINUE
      INOW=INOW+1
      IF (INOW.LT.LNST) GO TO 200
      IF (NKS.LT.LNST)  GO TO 400
C      LNSM=INOW
      LNST=NKS+1
      GO TO 100
  400 CONTINUE
      NBNS=LNS-1
      IF (IMPRE.GT.2) WRITE (IMPRIM,12) NBNS
      NBS=NBNS-1
      IF (NBS.GT.IDELTA) IDELTA=NBS
      RETURN
C
C                             FORMATS
C
      END
