      SUBROUTINE OPTMUL(MINNOD,NG,IG,INUM,NUMCO,NS,NPE,LMAX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. OPTMUL
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :   ALGORITHME DE NUMEROTATION A STRATEGIE HYBRIDE ENTRE LE
C         TEMPS D'ATTENTE ET L'ACCROISSEMENT DU FRONT.LE PARAMETRE
C         MULT (CALCULE PAR LE PROGRAMME DE CONTROLE DE NUMEROTATION)
C         FAIT VARIER L'INFLUENCE RELATIVE DE CHAQUE FACTEUR.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : LUCIEN MARRO ; SNIAS CANNES (93) 47 96 00 POSTE 1428
C ......................................................................
      DIMENSION NG(*),IG(*),INUM(*),NUMCO(*),NS(*)
      DIMENSION NCHAR(3),NCHOIX(3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/UTIL/ N,NIVD,LMAX1,IDELTA,ICONT,INSTAB,MULT,IFORT,
     +             NUMST,NIVO(50)
      COMMON /TRAVA1/ IFILL1(29),IMPRE,IFILL2(3)
   10 FORMAT(/' NOUVEAU PROFIL:  ',I6)
   11 FORMAT (/' ARRET NUMEROTATION OPTMUL,ETAPE:  ',I5)
   12 FORMAT (' LARGEUR MAXIMALE DU FRONT ',I5)
C                            INITIALISATION
      DO 50 I=1,N
      NUMCO(I)=0
      INUM(I)=0
      NS(I)=0
   50 CONTINUE
      DO 60 J=1,3
      NCHAR(J)=0
      NCHOIX(J)=N
   60 CONTINUE
      NPE=(IG(MINNOD+1)-1)-IG(MINNOD)
      LNIV=NPE
C      IMP=6
      ICONT=0
      LMAX=0
C                            **********
C
      NEXNUM=MINNOD
      IS=1
      INUM(MINNOD)=IS
      NUMCO(MINNOD)=1
C                  NUMEROTATION
C
  100 NDR=NEXNUM
C                           REPERAGE DES ADJACENTS
      NNI=IG(NDR)+1
      INI=IG(NDR+1)-1
C                           PREPARATION NUMCO
      DO 200 IH=NNI,INI
      NRX=NG(IH)
      NUMCO(NRX)=1
      IF (NS(NRX).NE.0)  GO TO 200
      NS(NRX)=IS
  200 CONTINUE
C                  CHOIX PARMI LES ADJACENTS
C
      DO 400 IP=1,N
      IF(INUM(IP).NE.0)GO TO 400
      IF(NUMCO(IP).EQ.0) GO TO 400
      NOD=IP
      NNJ=IG(NOD)+1
      INJ=IG(NOD+1)-1
C
C
C      INU=0
C
C                  ICO:NOEUD COMMUN AVEC NUMCO
      ICO=0
C
C
      DO 250 NJ=NNJ,INJ
      NCX=NG(NJ)
      IF (NUMCO(NCX).NE.0) GO TO 250
      ICO=ICO+1
  250 CONTINUE
C     IF (MULT.EQ.0) GO TO 270
      IF (ICO.NE.0) GO TO 270
          NEXNUM=NOD
          NCHOIX(2)=0
          GO TO 420
  270 CONTINUE
C
      INU=NS(NOD)-IS
      INU=INU+(MULT*ICO)
      NCHAR(1)=INU
      NCHAR(2)=ICO
      NCHAR(3)=NS(NOD)
C
      CALL PROFI3(NCHOIX,NCHAR,NEXNUM,NOD)
  400 CONTINUE
  420 CONTINUE
      IS=IS+1
C     NUM(IS)=NEXNUM
      INUM(NEXNUM)=IS
C
C               CONTROLE DE LA NUMEROTATION
C
      LNIV=LNIV+NCHOIX(2)-1
      NPE=NPE+LNIV
      IF (LNIV.GT.LMAX) LMAX=LNIV
      IF (LNIV.LE.LMAX1) GO TO 600
      ICONT=1
      IF (IMPRE.GT.2) WRITE (IMPRIM,11) IS
      RETURN
  600 CONTINUE
C
C                  CHOIX SUIVANT
C
      DO 450 K=1,3
  450 NCHOIX(K)=N
      IF (IS.LT.N) GO TO 100
      IF (IMPRE.GT.2) WRITE (IMPRIM,10) NPE
      IF (IMPRE.GT.2) WRITE (IMPRIM,12) LMAX
      RETURN
C                          FORMAT
      END
