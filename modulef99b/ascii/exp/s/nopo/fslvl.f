      SUBROUTINE FSLVL(NDR,NG,IG,NAB,LVL,NS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. FSLVL
C           ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :A PARTIR DE NAB ET LVL OBTENU PAR ARBRE,ON CHERCHE LE PREMIER
C      SOMMET N'AYANT PAS D'ADJACENT DANS LE NIVEAU SUIVANT.ON NOTE
C      CE SOMMET NEXT.PAR REMONTEE DANS LA DESCENDANCE ON CHERCHE
C      ENSUITE UN CHEMIN JOIGNANT NEXT A LA RACINE.CE CHEMIN EST PRIS
C      COMME NIVEAU DE DEPART POUR LA NUMEROTATION.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : LUCIEN MARRO ; SNIAS CANNES (93) 47 96 00 POSTE 1428
C ......................................................................
      DIMENSION NG(*),IG(*),NAB(*),LVL(*),NS(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/UTIL/ N,NIVD,LMAX1,IDELTA,ICONT,INSTAB,MULT,IFORT,
     +             NUMST,NIVO(50)
      COMMON /TRAVA1/ IFILL1(29),IMPRE,IFILL2(3)
   10 FORMAT (' NIVEAU DE DEPART:',I3,'  SOMMETS:',
     +(10(2X,I4)/))
C
C            **** INITIALISATION ****
C       LNS=1
       DO 50 I=1,N
   50  NS(I)=0
       NEXT=NDR
       NEXTDG=N
       NLNEXT=N
C
C      PREMIERE PARTIE:RECHERCHE DU SOMMET
C
       DO 200 INAB=1,N
       NOD=NAB(INAB)
       ISUIV=0
       LNS=LVL(NOD)
       IF(LNS.GT.NLNEXT) GO TO 200
      NNI=IG(NOD)+1
      INI=IG(NOD+1)-1
             DO 100 IN=NNI,INI
             NRX=NG(IN)
C            RECHERCHE PARMIS LES ADJACENTS S'IL EXISTE UN NOEUD
C            DANS LE NIVEAU SUIVANT.
             IF(LVL(NRX).GT.LNS) ISUIV=1
  100        CONTINUE
      IF(ISUIV.EQ.1)   GO TO 200
      NLNEXT=LNS
      NODG=(INI-NNI)+1
      IF (NODG.GE.NEXTDG) GO TO 200
      NEXT=NOD
      NEXTDG=NODG
  200 CONTINUE
C
C     DEUXIEME PARTIE:CONSTRUCTION DU NIVEAU
C
      IF (NLNEXT.LE.50) GO TO 220
      NLNEXT=1
      GO TO 450
  220 CONTINUE
      IS=NLNEXT
      NIVO(NLNEXT)=NEXT
  250 NEXT=NIVO(IS)
      NNI=IG(NEXT)
      INI=IG(NEXT+1)-1
      LNS=LVL(NEXT)
      ICO1=N
      DO 300 IJ=NNI,INI
      NCX=NG(IJ)
      NS(NCX)=1
  300 CONTINUE
      DO 400 MA=NNI,INI
      NOD=NG(MA)
      IF (LVL(NOD).GE.LNS) GO TO 400
      NNJ=IG(NOD)+1
      INJ=IG(NOD+1)-1
      ICO=0
             DO 350 I=NNJ,INJ
             NCX=NG(I)
             IF (NS(NCX).NE.0) GO TO 350
             ICO=ICO+1
  350 CONTINUE
      IF (ICO.GE.ICO1) GO TO 400
      ICO1=ICO
      NEXT=NOD
  400 CONTINUE
      IS=IS-1
       NIVO(IS)=NEXT
       IF (IS.GT.1) GO TO 250
  450  CONTINUE
       NIVO(1)=NDR
       NIVD=NLNEXT
      IF (IMPRE.GT.2) WRITE (IMPRIM,10) NLNEXT,(NIVO(I),I=1,NLNEXT)
      END
