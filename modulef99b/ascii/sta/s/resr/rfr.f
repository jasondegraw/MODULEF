      SUBROUTINE RFR(NFGAUS,NFB,NTYPFR,NRF,LONGF,NSECM,NE,NOE,
     +              NENR,NMENR,LONREE,
     +              LFRONT,LIBF,ADRES,LIGNE,SECOND,TOTAL,
     +              FRONT,IND,MORT,NEWS,X,NDL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  MODULE  RFR
C                  **********
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C **********************************************************************
C
C    METHODE DE GAUSS FRONTALE POUR UNE MATRICE QUELCONQUE : REMONTEE
C
C
C                 VERSION SIMPLE PRECISION
C                 ........................
C
C    NFGAUS    : FICHIER STOCKANT LA MATRICE U DE LA FACTORISATION A=L.U
C    NFB       : FICHIER STOCKANT LES RESULTATS
C    NTYPFR    : NOMBRE DE TYPES DE FRONTS
C    NRF       : RANG DU SYSTEME FRONTAL
C    LONGF     : LONGUEUR DU TABLEAU FRONT
C    NSECM     : NOMBRE DE SECONDS MEMBRES
C    NE        : NOMBRE D ELEMENTS
C    NOE       : NOMBRE DE NOEUDS
C    NENR ,NMENR : NBRE D'ENREGISTREMENTS ET NBRE DE MOTS SUR NFGAUSS
C    LFRONT(I) : LONGUEUR REELLE DU IEME FRONT
C    LIBF(I)     : NOMBRE DE D.L DES NOEUDS DU IEME FRONT
C    ADRES(I)  : ADRESSE DANS X DUPREMIER DEGRE DE LIBERTE D UN NOEUD
C    LIGNE     : TABLEAU UTILITAIRE STOCKANT UNE LIGNE DE MATF
C    SECOND    : TABLEAU UTILITAIRE STOCKANT LE SECOND MEMBRE
C                CORRESPONDANT A LIGNE
C    TOTAL     : TABLEAU UTILITAIRE
C    FRONT     : LISTE DES NOEUDS DU FRONT
C    IND(I)    : ADRESSE DANS LIGNE DU PREMIER D.L D UN NOEUD
C    MORT      : ADRESSES DANS FRONT DES NOEUDS  DU KIEME  ENVOI
C    NEWS      : LISTE DES NOEUDS ACTIVES DANS CET ELEMENT
C    X         : SOLUTION DU SYSTEME ( RECLASSEE DANS L ORDRE
C                DES NOEUDS A LA FIN DU PROGRAMME
C    NDL(I)    : NOMBRE DE DEGRES DE LIBERTE DU NOEUD I
C
C **********************************************************************
      INTEGER ADRES,FRONT
      REAL LIGNE,SECOND,X
      DOUBLE PRECISION TOTAL
      DIMENSION LFRONT(*),LIBF(*),ADRES(*),LIGNE(*),SECOND(*),TOTAL(*),
     +FRONT(*),IND(*),MORT(*),NEWS(*),NDL(*),X(NSECM,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
       COMMON/TRAVA1/NNX(28),LONR,IMPRE,IFILL(3)
C ......................................................................
C ...................     INITIALISATION     ...........................
C ......................................................................
      DO 2 I=1,LONGF
    2 FRONT(I)=0
C ......................................................................
C ...................     REMONTEE  DU  SYSTEME  FRONTAL     ...........
C ......................................................................
      LENG=(NRF+NSECM)*LONREE+1
      NENR=NE
      NMENR=NE*2
      LL=0
      DO 3 I=1,NE
         BACKSPACE NFGAUS
         READ (NFGAUS) LE,NEW,MORTEL
         BACKSPACE NFGAUS
         NMENR=NMENR+NEW+MORTEL
         IF (NEW)  4,4,5
    4    IF (MORTEL) 3,3,6
    6    BACKSPACE NFGAUS
         READ (NFGAUS) LE,(MORT(MORTEL+1-J),J=1,MORTEL)
         BACKSPACE NFGAUS
         GO TO 7
    5    IF (MORTEL)  8,8,9
    8    BACKSPACE NFGAUS
         READ (NFGAUS) LE,(NEWS(J),J=1,NEW)
         BACKSPACE NFGAUS
         DO 10 J=1,NEW
   10    FRONT(NEWS(J))=0
         GO TO 3
    9    BACKSPACE NFGAUS
         READ (NFGAUS) LE,(NEWS(J),J=1,NEW),
     +                 (MORT(MORTEL+1-J),J=1,MORTEL)
         BACKSPACE NFGAUS
    7    DO 12 J=1,MORTEL
           BACKSPACE NFGAUS
           READ (NFGAUS) LE,NOEUD,NDEG
           BACKSPACE NFGAUS
           ADRES(NOEUD)=LL
           NDL(NOEUD)=NDEG
           DO 13 K=1,NDEG
              BACKSPACE NFGAUS
              READ (NFGAUS) LE,(LIGNE(L),L=1,NRF),
     +                         (SECOND(L),L=1,NSECM),INDEX
              BACKSPACE NFGAUS
           NMENR=NMENR+NDEG*LENG
              DO 14 NS=1,NSECM
   14         TOTAL(NS)=0.D0
              DO 15 L=1,LONGF
              KFRON=FRONT(L)
              IF (KFRON) 15,15,16
   16         LAD=ADRES(KFRON)
              ND=NDL(KFRON)
              INDL=IND(L)
              DO 17 NDG=1,ND
              R=LIGNE(INDL+NDG)
              LADNDG=LAD+NDG
              DO 17 NS=1,NSECM
   17         TOTAL(NS)=TOTAL(NS)+R*X(NS,LADNDG)
   15      CONTINUE
           INDL=IND(MORT(J))+NDEG+1
           LAD=LL+NDEG+1
           KM1=K-1
           IF (KM1)  18,18,19
   19      DO 20 NDG=1,KM1
           R=LIGNE(INDL-NDG)
           LADNDG=LAD-NDG
           DO 20 NS=1,NSECM
   20      TOTAL(NS)=TOTAL(NS)+R*X(NS,LADNDG)
   18      PIVOT=1./LIGNE(INDEX)
           LADK=LAD-K
           DO 21 NS=1,NSECM
   21      X(NS,LADK)=(SECOND(NS)-TOTAL(NS))*PIVOT
   13    CONTINUE
         LL=LL+NDEG
         FRONT(MORT(J))=NOEUD
   12    CONTINUE
         IF (NEW) 3,3,22
   22    DO 11 J=1,NEW
   11    FRONT(NEWS(J))=0
    3 CONTINUE
      REWIND NFGAUS
      END
