      SUBROUTINE OPTDFX (MINNOD,NG,IG,INUM,MAX,NUMCO,LVL,NS,IDEF,
     +                     IPE,LMAX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. OPTDFX
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ALGORITHME DE NUMEROTATION DE MINIMISATION DE LA DEFICIENCE
C       DE CHAQUE SOMMET DU FRONT.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : LUCIEN MARRO ; SNIAS CANNES (93) 47 96 00 POSTE 1428
C ......................................................................
      DIMENSION NG(*),IG(*),INUM(*),NUMCO(*),MAX(*),LVL(*),
     +          NS(*),IDEF(*)
      DIMENSION NCHAR(3),NCHOIX(3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/UTIL/ N,NIVD,LMAX1,IDELTA,ICONT,INSTAB,MULT,IFORT,
     +             NUMST,NIVO(50)
      COMMON /TRAVA1/ IFILL1(29),IMPRE,IFILL2(3)
   10 FORMAT(/' NOUVEAU PROFIL:  ',I6)
   11 FORMAT (' LARGEUR MAXIMALE DU FRONT:  ',I3)
   12 FORMAT (10X,'ARRET A L ETAPE:',I5,'  NUMEROTATION INSTABLE')
   14 FORMAT (10X,'ARRET A L ETAPE:  ',I5)
C                            INITIALISATION
      DO 50 I=1,N
      LVL(I)=0
      INUM(I)=0
      NS(I)=0
      MAX(I)=0
      NUMCO(I)=0
      IDEF(I)=0
   50 CONTINUE
      DO 60 J=1,3
      NCHAR(J)=0
      NCHOIX(J)=N
   60 CONTINUE
C        DEFINITION DES PARAMETRES DE CONTROLE
      KN=IDELTA
      NIVF=(N-1)/KN+2
      NIVFM2=NIVF*2
      INSTAB=0
      IFORT=0
      ICONT=0
      N2=N*N
      LMAX=0
      IPE=0
      LNIV=0
C                            **********
C
      NEXNUM=MINNOD
      DO 150 IT=1,NIVD
      NOD=NIVO(IT)
C     NUM(IT)=NOD
      INUM(NOD)=IT
  150 CONTINUE
      IS=1
C                  NUMEROTATION
  100 NDR=NEXNUM
C                           REPERAGE DES ADJACENTS
      NNI=IG(NDR)
      INI=IG(NDR+1)-1
C                           MISE A JOUR DU FRONT DE NUMEROTATION
      INIV=0
      DO 200 IH=NNI,INI
      NRX=NG(IH)
      IF (NUMCO(NRX).EQ.0) INIV=INIV+1
      NUMCO(NRX)=1
      IF (NS(NRX).NE.0)  GO TO 200
      NS(NRX)=IS
  200 CONTINUE
      IF (IS.GE.NIVD) GO TO 250
      IS=IS+1
      LNIV=LNIV+INIV-1
      IF (LNIV.GT.LMAX) LMAX=LNIV
      IPE=IPE+LNIV
      NEXNUM=NIVO(IS)
      GO TO 100
  250 CONTINUE
      IF (IS.NE.NIVD) GO TO 270
         LNIV=LNIV+INIV-1
         IPE=IPE+LNIV
         IF (LNIV.GT.LMAX) LMAX=LNIV
  270 CONTINUE
C
C          PREPARATION DU FRONT DE PROXIMITE
C          CALCUL DES LIAISONS GAMMA POUR CHAQUE SOMMET DU FRONT
C
      DO 400 IP=1,N
      IF(INUM(IP).NE.0)GO TO 400
      IF(NUMCO(IP).EQ.0) GO TO 400
      NOD=IP
      NNJ=IG(NOD)+1
      INJ=IG(NOD+1)-1
      ICO=0
C              REMPLISSAGE DU FRONT PROXIMITE
         DO 300 ML=NNJ,INJ
         NCX=NG(ML)
         IF (NUMCO(NCX).NE.0)  GO TO 300
         IDEF(NCX)=IDEF(NCX)+1
         ICO=ICO+1
  300    CONTINUE
      LVL(NOD)=ICO
      IF (ICO.NE.0) GO TO 400
         NEXNUM=NOD
         NCHOIX(2)=0
         GO TO 950
  400 CONTINUE
C
C        IPDEF:NOMBRE DE LIAISONS AVEC LE FRONT PRECEDENT POUR
C        CHAQUE SOMMET DU FRONT DE PROXIMITE
C
C       CALCUL DES DEFICIENCY DE CHAQUE SOMMET DU FRONT DE PROXIMITE
      DO 700 MA=1,N
      IF (IDEF(MA).EQ.0) GO TO 700
      IF (NUMCO(MA).NE.0) GO TO 700
          MADEG=(IG(MA+1)-1)-IG(MA)
          NECO=IDEF(MA)
          IF (MADEG.NE.NECO) GO TO 600
            NEXNUM=MA
            NCHOIX(2)=1
            GO TO 950
  600    CONTINUE
      MAX(MA)=LNIV-NECO
      IDEF(MA)=0
  700 CONTINUE
C
C        CALCUL DU NOMBRE DE ZEROS CREES POUR CHAQUE SOMMET DU FRONT
C        SELECTION DU SOMMET A NUMEROTER
C
      DO 800 IM=1,N
      IF (INUM(IM).NE.0)  GO TO 800
      IF (NUMCO(IM).EQ.0)  GO TO 800
      IDEFX=0
      NOD=IM
      NNL=IG(NOD)+1
      JNL=IG(NOD+1)-1
         DO 750  ML2=NNL,JNL
         NCX=NG(ML2)
         IF (NUMCO(NCX).NE.0)  GO TO 750
         IDEFX=IDEFX+MAX(NCX)
  750    CONTINUE
      NCHAR(1)=IDEFX
      NCHAR(2)=LVL(NOD)
      NCHAR(3)=NS(NOD)
C
      CALL PROFI2(NCHOIX,NCHAR,NEXNUM,NOD)
  800 CONTINUE
C
C        NUMEROTATION
C
  950 CONTINUE
      IS=IS+1
      INUM(NEXNUM)=IS
C
      LNIV=LNIV+NCHOIX(2)-1
      IF (LNIV.GT.LMAX)  LMAX=LNIV
C
C        CONTROLE DE LA NUMEROTATION
C
      IPE=IPE+LNIV
       IF (LNIV.LE.NIVF) GO TO 850
       IPEK=IPE/IS
       INSTAB=1
       IF (IS.LT.NIVFM2) IFORT=1
       IF (IPEK.LE.NIVF) GO TO 850
       IF (IMPRE.GT.2) WRITE (IMPRIM,12) IS
       ICONT=1
       RETURN
  850 CONTINUE
      IF (LNIV.LE.LMAX1) GO TO 870
      ICONT=1
      IF (IMPRE.GT.2) WRITE (IMPRIM,14) IS
      RETURN
  870 CONTINUE
C                       CHOIX SUIVANT
      IF (NCHOIX(2).GT.1) GO TO 90
      DO 80 J=1,N
      IF (IDEF(J).NE.0) IDEF(J)=0
   80 CONTINUE
   90 CONTINUE
      DO 70 K=1,3
   70 NCHOIX(K)=N2
      IF (IS.LT.N) GO TO 100
      LMAX1=LMAX
      IF (INSTAB.EQ.0) NUMST=1
      IF (IMPRE.GT.2) WRITE (IMPRIM,10) IPE
      IF (IMPRE.GT.2) WRITE (IMPRIM,11) LMAX
      RETURN
C                          FORMAT
      END
