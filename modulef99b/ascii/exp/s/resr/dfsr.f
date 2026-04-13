      SUBROUTINE DFSR(M,NFFRON,NF1,NF2,NFGAUS,NFBDCL,NTYPFR,LFRONT,
     +               NRF,NOPTFI,LFRON,EPS,COEF,NSECM,
     +               N0,N1,N2,N3,NREAD,NBINC,
     +               TYPE,LIBF,ADRES,NONO,ACTIF,MORT,MODIF,INDL,
     +               NEWS,FRONT,IND,FRON1,FRON2,MATF,SMF,LIGNE,SECOND,
     +               MATL,SML,NCART, NB,VAL,BLOC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  MODULE  DFSR
C                  ***********
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C **********************************************************************
C
C    METHODE DE GAUSS FRONTALE POUR UNE MATRICE SYMETRIQUE : DESCENTE
C
C          VERSION SIMPLE PRECISION
C          ........................
C
C
C    M         : SUPER TABLEAU DE TRAVAIL DE LONGUEUR LM
C    NFFRON    : FICHIER DES ADRESSES DES NOEUDS DANS LA MATRICE FRONTAL
C    NFTAE     : FICHIER DES MATRICES ET SECONDS MEMBRES ELEMENTAIRES
C    NFGAUS    : FICHIER STOCKANT LA MATRICE U DE LA FACTORISATION A=L.U
C    NFBDCL    : FICHIER DES CONDITIONS DE DIRICHLET
C    NTYPFR    : NOMBRE DE TYPES DE FRONTS
C    LFRONT(I) : LONGUEUR REELLE DU IEME FRONT
C    NRF       : RANG DU SYSTEME FRONTAL
C    LFRON     : LONGUEUR DE FRONT PREVUE PAR L UTILISATEUR
C    EPS       : VALEUR MINIMALE SIGNIFICATIVE ADMISE POUR
C               ELEMENT DE LA MATRICE FRONTALE
C    COEF      : MULTIPLICATEUR DU PIVOT D UNE LIGNE BLOQUEE
C    NSECM     : NOMBRE DE SECONDS MEMBRES DU SYSTEME
C    TYPE      : TABLEAU SEGMENTE CONTIENT LE TYPE DE FRONT DE CHAQUE
C                NOEUD , POUR CHAQUE TYPE D ELEMENT
C    LIBF(I)     : NOMBRE DE D.L DES NOEUDS DU IEME FRONT
C    ADRES(I)  : ADRESSE DANS TYPE DU PREMIER NOEUD DU IEME TYPE
C                D ELEMENT
C    NONO     : TABLEAU DES NOEUDS D UN ELEMENT
C    ACTIF    : ADRESSES DANS FRONT DES NOEUDS D UN ELEMENT
C    MORT     : ADRESSES DANS ACTIF DES NOEUDS DESACTIVES
C    MODIF    : POINTEUR DE TRANSLATION DANS FRONT
C    INDL     : ADRESSE DANS SML DU PREMIER D.L D UN NOEUD
C    NEWS     : ADRESSES DES NOEUDS NOUVEAUX DANS FRONT
C    FRONT    : LISTE DES NOEUDS ACTIFS
C    IND      : ADRESSE DANS SMF DU PREMIER D.L D UN NOEUD
C    FRON1(I) : ADRESSE DANS FRONT DU PREMIER NOEUD DU FRONT  NO I
C    FRON2(I) : ADRESSE DANS FRONT DU DERNIER NOEUD DU FRONT  NO I
C    MATF     : MATRICE FRONTALE STOCKEE SOUS FORME SYMETRIQUE
C    SMF      : SECOND MEMBRE FRONTAL
C    LIGNE    : TABLEAU UTILITAIRE STOCKANT UNE LIGNE DE MATF
C    SECOND   : TABLEAU UTILITAIRE STOCKANT LE SECOND MEMBRE
C                CORRESPONDANT A LIGNE
C    MATL     : MATRICE ELEMENTAIRE STOCKEE SOUS FORME SYMETRIQUE
C    SML      : SECOND MEMBRE ELEMENTAIRE
C    NCART    : NOMBRE DE CONDITIONS DE DIRICHLET
C    NB       : LISTE DES NOEUDS AVEC CONDITION DE DIRICHLET
C    VAL      : LISTE DES VALEURS IMPOSEES
C    BLOC     : TABLEAU UTILITAIRE DES VALEURS BLOQUEES
C
C **********************************************************************
      INTEGER TYPE,ADRES,ACTIF,FRONT,FRON1,FRON2
      REAL SECOND,VAL,SMF,SML,MATF,LIGNE,MATL,BLOC
      LOGICAL NFRON0
      DIMENSION TYPE(*),LIBF(*),ADRES(*),ACTIF(*),MORT(*),INDL(*),
     +NEWS(*),FRONT(*),IND(*),FRON1(*),FRON2(*),MATF(*), LIGNE(*)
     +,SECOND(*),MATL(*),VAL(*),MODIF(*),NONO(*),NB(*),BLOC(*)
      DIMENSION SMF(NRF,*),SML(NSECM,*)
      DIMENSION M(*),LFRONT(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,NTYTAB(204),
     +NTAB(204),IATAB(204),LTAB(204),NPERMU(204)
       COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,
     +                   NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,
     +                   NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,
     +                   NNONO,IANONO,LNONO,
     +                   NTAE5,IATAE5,LTAE5
      COMMON/ALBDCL/NEBDCL,NBCL0,IABCL0,LBCL0,
     +                     NBCL1,IABCL1,LBCL1,
     +                     NBCL2,IABCL2,LBCL2,
     +                     NBCL3,IABCL3,LBCL3,
     +                     NBCL4,IABCL4,LBCL4,
     +                     NBCL5,IABCL5,LBCL5,
     +                     NBCL6,IABCL6,LBCL6
      COMMON/ALB/NEB,NB0,IAB0,LB0,
     +               NB1,IAB1,LB1,
     +               NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,
     +               NB4,IAB4,LB4

C
C ......................................................................
C ..................     INITIALISATION     ............................
C ......................................................................
      K=0
      KL=0
      N=0
      L=0
      NBINC=0
      DO 1 I=1,NTYPFR
      LF=LFRONT(I)
      K=K+LF
      KL=KL+LFRON-LF
      L1=L+1
      FRON1(I)=L1
      FRON2(I)=K
      ACTIF(I)=KL
      L=L+LF
      DO 1 J=L1,K
      IND(J)=N
      N=N+LIBF(I)
    1 CONTINUE
      LONGF=K
      DO 2 I=1,LONGF
    2 FRONT(I)=0
      L=0
      K=0
      NTYELM=M(IATAE2+6)
      DO 3 I=1,NTYELM
      IN=0
      NOEUD=M(IATAE3-1+I)
      ADRES(I)=L
      L=L+NOEUD
      DO 3 J=1,NOEUD
      K=K+1
      ITYPE=TYPE(K)
      INDL(K)=IN
      IN=IN+LIBF(ITYPE)
      MODIF(K)=-ACTIF(ITYPE)
    3 CONTINUE
      NDIM=(NRF*NRF+NRF)/2
      DO 4 I=1,NDIM
    4 MATF(I)=0.
      DO 5 I=1,NRF
      BLOC(I)=COEF
      DO 5 J=1,NSECM
    5 SMF(I,J)=0.
      IF (N0)  110,110,109
  109 DO 111 I=1,N0
  111 READ (NF2) RIEN
  110 CONTINUE
C ......................................................................
C ...................    ASSEMBLAGE  DE  LA  MATRICE     ...............
C ...................    ASSEMBLAGE  DES SECONDS MEMBRES     ...........
C ...................    METHODE DE GAUSS     ..........................
C ......................................................................
      NE=M(IATAE2)
      NOE=M(IATAE2+1)
      IF (IABS(IMPRE).GT.6) WRITE (IMPRIM,4000)
      IF (IABS(IMPRE).GT.2) WRITE (IMPRIM,3000) NE,NOE,NRF,NSECM
      DO 10 I=1,NE
         READ (NFFRON) LE,NEL,NTYE,NFRONO,NDSDE,NNO,MORTEL,NEW
         IF (MORTEL) 11,11,12
   11    IF (NEW) 13,13,14
   13    READ (NFFRON) LE,(ACTIF(J),J=1,NNO)
         GO TO 17
   14    READ (NFFRON) LE,(ACTIF(J),J=1,NNO),(NEWS(J),J=1,NEW)
         GO TO 17
   12    IF (NEW) 15,15,16
   15    READ (NFFRON) LE,(ACTIF(J),J=1,NNO),(MORT(J),J=1,MORTEL)
         GO TO 17
   16    READ (NFFRON) LE,(ACTIF(J),J=1,NNO),(MORT(J),J=1,MORTEL),
     +                     (NEWS(J),J=1,NEW)
   17    READ (NF1) LE,NTYE,NNO,(NONO(J),J=1,NNO)
         IF (N1) 100,100,101
  101    DO 102 J=1,N1
  102    READ (NF1) RIEN
  100    IF (NREAD)  201,201,202
  201    READ (NF1) LE,L,(MATL(J),J=1,L)
         GO TO 203
  202    READ (NF1) LE,L1,L2,((SML(J1,J2),J1=1,L1),J2=1,L2)
  203    CONTINUE
         IF (N2)  104,104,103
  103    DO 105 J=1,N2
  105    READ (NF1) RIEN
  104    IF (NREAD)  204,204,205
  204    READ (NF2) LE,L1,L2,((SML(J1,J2),J1=1,L1),J2=1,L2)
         GO TO 206
  205    READ (NF2) LE,L,(MATL(J),J=1,L)
  206    CONTINUE
         IF (N3)  107,107,106
  106    DO 108 J=1,N3
  108    READ (NF2) RIEN
  107    CONTINUE
         IF (IABS(IMPRE)-8)  900,901,901
  901    IF (IABS(IMPRE).GT.8) WRITE (IMPRIM,2008)
           WRITE (IMPRIM,2000) NEL,NTYE,NFRONO,NDSDE
         WRITE (IMPRIM,2001) NNO,(NONO(J),J=1,NNO)
         IF (NEW)  902,902,903
  902    WRITE (IMPRIM,2002) NEW
         GO TO 904
  903    WRITE (IMPRIM,2003) NEW,(NONO(NEWS(J)),J=1,NEW)
  904    IF (MORTEL)  905,905,906
  905    WRITE (IMPRIM,2004) MORTEL
         GO TO 907
  906    WRITE (IMPRIM,2005) MORTEL,(NONO(MORT(J)),J=1,MORTEL)
  907    IF (IABS(IMPRE)-8)  900,900,908
  908    WRITE (IMPRIM,5000)
         WRITE (IMPRIM,2006) L,(MATL(J),J=1,L)
         WRITE (IMPRIM,5000)
         WRITE (IMPRIM,2007) L2,((SML(J1,J2),J1=1,L1),J2=1,L2)
         WRITE (IMPRIM,5000)
  900    K0=ADRES(NTYE)
      DO 18 J=1,NNO
   18     ACTIF(J)=ACTIF(J)+MODIF(K0+J)
         IF (NEW.EQ.0)  GO TO 180
         DO 185 J=1,NEW
  185    FRONT(ACTIF(NEWS(J)))=NONO(NEWS(J))
C ......................................................................
C ..................     TRAITEMENT DES CONDITIONS LIMITES     .........
C ......................................................................
         IF(NCART.EQ.0) GO TO 182
         DO 183 J=1,NEW
         NOMO=NONO(NEWS(J))
         NACTIF=ACTIF(NEWS(J))
      IF (NOPTFI.NE.1)  GO TO 74
      REWIND NFBDCL
      NTASD  = M(IABCL0 + 31)
      NTASD1 = 3
      IF (NTASD .GT. 0)  NTASD1 = NTASD + 4
      DO 71 I1 = 1 , NTASD1
      READ (NFBDCL) RIEN
   71 CONTINUE
   74 LV=1
         LNB=1
         DO 75 NCAR=1,NCART
           IF (NOPTFI.EQ.1) READ (NFBDCL) LE,L3,(NB(JJ),JJ=1,L3),
     +     L4,(M(IABCL4-1+JJ),JJ=1,L4)
           V=VAL(LV)
           NTYCAR=NB(LNB)
           GO TO (76,77,78,79) ,NTYCAR
   76      NOE1=NB(LNB+1)
           NOE2=NOE1
           NOE3=1
           IDL1=NB(LNB+2)
           IDL2=IDL1
           IDL3=1
           KNB=3
           GO TO 80
   77      NOE1=NB(LNB+1)
           NOE2=NB(LNB+2)
           NOE3=NB(LNB+3)
           IDL1=NB(LNB+4)
           IDL2=IDL1
           IDL3=1
           KNB=5
           GO TO 80
   78      NOE1=NB(LNB+1)
           NOE2=NOE1
           NOE3=1
           IDL1=NB(LNB+2)
           IDL2=NB(LNB+3)
           IDL3=NB(LNB+4)
           KNB=5
           GO TO 80
   79      NOE1=NB(LNB+1)
           NOE2=NB(LNB+2)
           NOE3=NB(LNB+3)
           IDL1=NB(LNB+4)
           IDL2=NB(LNB+5)
           IDL3=NB(LNB+6)
           KNB=7
   80      DO 81 NOEI=NOE1,NOE2,NOE3
              IF (NOEI-NOMO) 81,82,81
   82         IJDL=IND(NACTIF)
              FRONT(NACTIF)=-NOMO
           DO 83 IDL=IDL1,IDL2,IDL3
              IF (IABS(IMPRE).GT.4) WRITE (IMPRIM,1000) NEL,IDL,NOEI,V
              JDL=IJDL+IDL
              BLOC(JDL)=V
   83      CONTINUE
   81      CONTINUE
           IF (NOPTFI)  750,750,75
  750      LNB=LNB+KNB
         LV=LV+1
   75    CONTINUE
  183    CONTINUE
  182    DO 181 J=1,NEW
  181    NEWS(J)=ACTIF(NEWS(J))
C ###################     ASSEMBLAGE DE LA MATRICE     #################
  180    DO 20 J1=1,NNO
           K1=ACTIF(J1)
           K11=IND(K1)+1
           K12=IND(K1)+LIBF(TYPE(K0+J1))
           L10=INDL(K0+J1)
           DO 21 J2=1,NNO
              K2=ACTIF(J2)
              K21=IND(K2)+1
              K22=IND(K2)+LIBF(TYPE(K0+J2))
              L20=INDL(K0+J2)
              IF (K11-K21) 23,22,21
C                                      .........................
C                                      .   BLOC NON DIAGONAL   .
C                                      .........................
   23         IF (L10-L20) 25,24,24
   24         L1=L10
              DO 240 J3=K11,K12
                   L1=L1+1
                   L2=L20
                   DO 240 J4=K21,K22
                        L2=L2+1
                        K=J3+(J4*J4-J4)/2
                        J=L2+(L1*L1-L1)/2
                        MATF(K)=MATF(K)+MATL(J)
  240         CONTINUE
              GO TO 21
   25         L1=L10
              DO 250 J3=K11,K12
                   L1=L1+1
                   L2=L20
                   DO 250 J4=K21,K22
                        L2=L2+1
                        K=J3+(J4*J4-J4)/2
                        J=L1+(L2*L2-L2)/2
                        MATF(K)=MATF(K)+MATL(J)
  250         CONTINUE
              GO TO 21
C                                      .........................
C                                      .     BLOC  DIAGONAL    .
C                                      .........................
   22         L1=L10
              DO 220 J3=K11,K12
                   L2=L1
                   L1=L1+1
                   DO 220 J4=J3,K22
                        L2=L2+1
                        K=J3+(J4*J4-J4)/2
                        J=L1+(L2*L2-L2)/2
                        MATF(K)=MATF(K)+MATL(J)
  220         CONTINUE
   21    CONTINUE
C ###################    ASSEMBLAGE DU SECOND MEMBRE     ###############
         L1=L10
         DO 26 JS=K11,K12
         L1=L1+1
         DO 26 J=1,NSECM
              SMF(JS,J)=SMF(JS,J)+SML(J,L1)
   26    CONTINUE
   20    CONTINUE
C ###################     METHODE  DE  GAUSS     #######################
         LE=MORTEL+NEW
         LE2=2
         IF (MORTEL)  31,31,30
   31    IF (NEW)  34,34,33
   33    WRITE (NFGAUS) LE,(NEWS(J),J=1,NEW)
         GO TO 34
   30    DO 32 J=1,MORTEL
           MO=MORT(J)
           NDEG=LIBF(TYPE(K0+MO))
           NBINC=NBINC+NDEG
           KELIM=ACTIF(MO)
           NOEUD=IABS(FRONT(KELIM))
           MORT(J)=KELIM
           FRONT(KELIM)=0
   19      CALL SGAUSR(MATF,SMF,LIGNE,SECOND,FRONT,FRON1,FRON2,BLOC,
     +                 LIBF,IND,NRF,NSECM,KELIM,NOEUD,NDEG,COEF,LONREE,
     +                 NTYPFR,EPS,NFGAUS,IMPRE)
   32    CONTINUE
         IF (NEW) 340,340,35
  340    WRITE (NFGAUS) LE,(MORT(J),J=1,MORTEL)
         GO TO 34
   35    WRITE (NFGAUS) LE,(NEWS(J),J=1,NEW),(MORT(J),J=1,MORTEL)
   34    WRITE (NFGAUS) LE2,NEW,MORTEL
   10 CONTINUE
C
C1000 FORMAT(' ELEMENT',I6,'   THE',I4,' D.O.F. OF NODE',I6,'  IS SET   #GB
C    + TO THE VALUE',3X,G14.5)                                          #GB
C2000 FORMAT (/,' ELEMENT NO',I6,'  TYPE',I4,'  BOUNDARY',L4,           #GB
C    +'  SUB-DOMAIN',I4,/,1X,16('*'))                                   #GB
C2001 FORMAT (' NO OF NODES',8X,I6,'  NO',16I6,10(/33X,16I6))           #GB
C2002 FORMAT (' NO OF ACTIVE NODES',I6)                                 #GB
C2003 FORMAT (' NO OF ACTIVE NODES',I6,'  NO',16I6,10(/33X,16I6))       #GB
C2004 FORMAT (' NO OF INACTIVE NODES',I3)                               #GB
C2005 FORMAT (' NO OF INACTIVE NODES',I3,'  NO',16I6,10(/33X,16I6))     #GB
C2006 FORMAT (' ELEMENT MATRIX (SYMMETRIC STORAGE) LENGTH',I6,          #GB
C    +100(/10(2X,G11.5)))                                               #GB
C2007 FORMAT (' ELEMENT R.H.S.  NO OF LINES',I6,' CLASSIFICATION        #GB
C    + BY LINES',100(/10(2X,G11.5)))                                    #GB
C2008 FORMAT ('0',131('.'))                                             #GB
C3000 FORMAT (/,' SOLUTION OF A SYMMETRIC SYSTEM ',                     #GB
C    +/,' TOTAL NO OF ELEMENTS',2X,I6,/,' TOTAL NO OF NODES',I9,        #GB
C    +/,' RANK OF SYSTEM',8X,I6/,' NO OF R.H.S.',I6)                    #GB
C4000 FORMAT('0',131('.'))                                              #GB
C5000 FORMAT(1X,131('-'))                                               #GB
C
 1000 FORMAT(' ELEMENT',I6,'   LE',I4,'IEME D.L DU NOEUD',I6,'  EST BLOQ#F
     +UE A LA VALEUR',3X,G14.5)                                         #F
 2000 FORMAT (/,' ELEMENT NO',I6,'  TYPE',I4,'  FRONTIERE',L4,'  SOUS-DO#F
     +MAINE',I4,/,1X,16('*'))                                           #F
 2001 FORMAT (' NBRE DE NOEUDS',8X,I6,'  NO',16I6,10(/33X,16I6))        #F
 2002 FORMAT (' NBRE DE NOEUDS ACTIVES',I6)                             #F
 2003 FORMAT (' NBRE DE NOEUDS ACTIVES',I6,'  NO',16I6,10(/33X,16I6))   #F
 2004 FORMAT (' NBRE DE NOEUDS DESACTIVES',I3)                          #F
 2005 FORMAT (' NBRE DE NOEUDS DESACTIVES',I3,'  NO',16I6,10(/33X,16I6))#F
 2006 FORMAT (' MATRICE ELEMENTAIRE (STOCKAGE SYMETRIQUE) LONGUEUR',I6, #F
     +100(/10(2X,G11.5)))                                               #F
 2007 FORMAT (' SECOND  MEMBRE ELEMENTAIRE  NBRE DE LIGNES',I6,'  CLASSE#F
     +MENT PAR LIGNES',100(/10(2X,G11.5)))                              #F
 2008 FORMAT ('0',131('.'))                                             #F
 3000 FORMAT (/,' RESOLUTION D''UN SYSTEME SYMETRIQUE ',                #F
     +/,' NBRE TOTAL D''ELEMENTS',2X,I6,/,' NBRE TOTAL DE NOEUDS',I9,   #F
     +/,' RANG DU SYSTEME',8X,I6/,' NBRE DE SECONDS MEMBRES',I6)        #F
 4000 FORMAT('0',131('.'))                                              #F
 5000 FORMAT(1X,131('-'))                                               #F
C
      END
