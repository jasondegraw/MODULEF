      SUBROUTINE PFRON(NFMAIL,NFFRON,LFRON,NTYPFR,LNOET,NENR,NMENR,
     +                M,VIE,NONO,FRONT,ACTIF,MORT,FRON1,FRON2,TYPE,LIBF,
     +                NEWS,ADRES,ITY0)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :      CALCUL DE LA TAILLE DU SYSTEME FRONTAL ET DES
C  ---       ADRESSES DES NOEUDS DANS LA MATRICE FRONTALE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    VIE(I)   : NBRE D ELEMENTS DU MAILLAGE CONTENANT LE NOEUD I
C    NONO(J)  : NUMERO DU JEME NOEUD DE L ELEMENT TRAITE
C    FRONT    : TABLEAU DECOUPE EN NTYPFR SEGMENTS
C               CONTIENT LES NUMEROS DES NOEUDS DU FRONT
C    ACTIF(J) : ADRESSE DANS FRONT DU JEME NOEUD DE L ELEMENT TRAITE
C    MORT     : ADRESSES DANS ACTIF DES NOEUDS A DESACTIVER
C    FRON1(I) : ADRESSE DANS FRONT DU PREMIER NOEUD DU FRONT NO I
C    FRON2(I) : ADRESSE DANS FRONT DU DERNIER NOEUD DU FRONT NO I
C    TYPE     : TABLEAU SEGMENTE CONTIENT LE TYPE DU FRONT DE CHAQUE
C              NOEUD , POUR CHAQUE TYPE D ELEMENT
C    LIBF(I)  : NOMBRE DE DEGRES DE LIBERTE DU FRONT NO I
C    NEWS      : LISTE DES NOEUDS ACTIVES DANS CET ELEMENT
C    ADRES   : ADRESSES DANS TYPE DU PREMIER NOEUD D UN ELEMENT
C    NENR ,NMENR : NBRE D'ENREGISTREMENTS ET NBRE DE MOTS SUR NFFRON
C    ITY0(I)  : TYPE DU NOEUD I 
C  ...................................................................
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C                PATE - SAUTON       28/02/1995
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER VIE,FRONT,ACTIF,FRON1,FRON2,TYPE,ADRES
      LOGICAL NFRON1
      DIMENSION M(*),VIE(*),NONO(*),FRONT(*),ACTIF(*),MORT(*),FRON1(*),
     +          FRON2(*),TYPE(*),LIBF(*),NEWS(*),ADRES(*), NZMAIL(67),
     +          ITY0(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALMAIL/NEMAIL,
     +   NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +   NMAI3,IAMAI3,LMAI3,NTSIF,IATSIF,LTSIF,NMAI4,IAMAI4,LMAI4,
     +   NMAI5,IAMAI5,LMAI5,NNDLA,IANDLA,LNDLA,NMAI6,IAMAI6,LMAI6,
     +   NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,NNCTE,IANCTE,LNCTE,
     +   NNCEL,IANCEL,LNCEL,NNNOT,IANNOT,LNNOT,NNPTE,IANPTE,LNPTE,
     +   NNTAC,IANTAC,LNTAC,NPTNO,IAPTNO,LPTNO,NPTPO,IAPTPO,LPTPO,
     +   NPTAA,IAPTAA,LPTAA,NTYEL,IATYEL,LTYEL,NCRNP,IACRNP,LCRNP,
     +   NELEM,IAELEM,LELEM
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFIL(3)
      EQUIVALENCE (NEMAIL,NZMAIL(1))
C
C     INITIALISATIONS
C     ---------------
      NCACAR = M(IAMAI2+6)
      NCOPNP = M(IAMAI2+7)
      NOPFI  = M(IAMAI2+11)
      IF ( NOPFI.EQ.1  .AND.  NFMAIL.EQ.0 ) THEN
         WRITE (IMPRIM,6000)
         STOP
      END IF
      LF = LFRON*NTYPFR
      DO 10 I=1,LF
   10    FRONT(I)=0
      FRON1(1) = LFRON
      FRON2(1) = LFRON
      IF ( NTYPFR .NE. 1 ) THEN
         DO 12 I=2,NTYPFR
            FRON1(I) = FRON1(I-1)+LFRON
            FRON2(I) = FRON2(I-1)+LFRON
   12    CONTINUE
      END IF
      NRANG = 0
      REWIND NFFRON
      WRITE (NFFRON) (NX(I),I=1,28)
      LE = NTYPFR+LNOET+2
      WRITE (NFFRON) LE,LNOET,(TYPE(I),I=1,LNOET),
     +               NTYPFR,(LIBF(I),I=1,NTYPFR),LFRON
      NMENR = 28+LE
      NENR  = 2+M(IAMAI3)
C
C     CALCUL DU TABLEAU VIE
C     ---------------------
      NE  = M(IAMAI3)
      NOE = M(IAMAI3+1)
      NN1 = 7
      IF (NCACAR.EQ.0)  NN1 = 6
      IAEL = IAELEM-1
      DO 1 I=1,NOE
    1    VIE(I) = 0
      IA = IAEL
      DO 2 I=1,NE
         IF ( NOPFI .NE. 0 ) THEN
            IA = IAEL
            READ (NFMAIL) LE,(M(IA+I0),I0=1,LE)
         END IF
         NTYE = M(IA+2)
         NFRON0 = M(IA+3)
         NTALIR = M(IA+5)
         IA     = IA+NN1
         NNO    = M(IA)
         DO 11 J=1,NNO
            NONOJ      = M(IA+J)
            VIE(NONOJ) = VIE(NONOJ)+1
            IF (VIE(NONOJ).EQ.1) ITY0(NONOJ) = NTYE
            IF (VIE(NONOJ).GT.1) THEN
                IF (ITY0(NONOJ).NE.NTYE) THEN
                   NDL1 = LIBF(ITY0(NONOJ))
                   NDL2 = LIBF(NTYE)
                   IF ( NDL2.GT.NDL1 ) ITY0(NONOJ) = NTYE
                END IF
            END IF
 11      CONTINUE
         IA = IA+NNO
         IF ( NOPFI .NE. 1 )
     + CALL AELESU(M,NCOPNP,NTYE,NTALIR,IAPTAA,IATYEL,IA,NFRON0)
    2 CONTINUE

CPP 28/02/95      WRITE(NFFRON) NOE,(ITY0(III),III=1,NOE)
CPP CELA n'EST JAMAIS RELU DANS FRON, DFR, DFSR, DFD, DFSD
C
      IF ( IABS(IMPRE) .GE. 8 ) THEN
         WRITE (IMPRIM,5001)
         WRITE (IMPRIM,5000) (I,VIE(I),I=1,NOE)
         WRITE (IMPRIM,5002)
      END IF
C
C     EVOLUTION DU FRONT
C     ------------------
      IF ( NOPFI .NE. 0 ) THEN
         NIMAIL = M(IAMAI0+29)
         CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,
     +               NCMAIL,ICMAIL)
      END IF
      IA = IAEL
      DO 20 I=1,NE
         IF ( NOPFI .NE. 0 ) THEN
            IA = IAEL
            READ (NFMAIL) LE,(M(IA+I0),I0=1,LE)
         END IF
         NTYE = M(IA+2)
         NEW  = 0
         NEL  = M(IA+1)
         NFRON0=M(IA+3)
         NDSDE=M(IA+4)
         NTALIR=M(IA+5)
         IA=IA+NN1
         NNO=M(IA)
         DO 21 J=1,NNO
   21       NONO(J)=M(IA+J)
         IA=IA+NNO
         IF ( NOPFI .NE. 1 )
     + CALL AELESU(M,NCOPNP,NTYE,NTALIR,IAPTAA,IATYEL,IA,NFRON0)
         NFRON1=.FALSE.
         IF (NFRON0.GT.0) NFRON1=.TRUE.
C                       ..........................................
C                       ..  ACTIVATION DES NOEUDS DE L ELEMENT  ..
C                       ..........................................
         DO 22 J=1,NNO
            NONOJ=NONO(J)
            IAD=ADRES(ITY0(NONOJ))
            IT=TYPE(IAD+J)
            K1=FRON1(IT)
            K2=FRON2(IT)
            INDEX=0
            DO 23 KOM=K1,K2
               IF (FRONT(KOM)) 24,24,25
   25          IF (FRONT(KOM)-NONOJ) 23,26,23
C                                                LE NOEUD EST DEJA ACTIF
C                                                -----------------------
   26          ACTIF(J)=KOM
               VIE(NONOJ)=VIE(NONOJ)-1
               GO TO 22
   24          INDEX=KOM
   23       CONTINUE
C                                               LE NOEUD N EST PAS ACTIF
C                                               ------------------------
            IF (INDEX) 27,27,28
   27       LONG=K2-K1+1-LFRON
            IF ( LONG .GE. 0 ) THEN
               WRITE (IMPRIM,1000) LFRON, NEL,NFFRON,LFRON
               STOP
            END IF
            FRON1(IT)=K1-1
            INDEX=K1-1
   28       ACTIF(J)=INDEX
            VIE(NONOJ)=VIE(NONOJ)-1
            FRONT(INDEX)=NONOJ
            NEW=NEW+1
            NEWS(NEW)=J
   22    CONTINUE
C                       .............................................
C                       ..  DESACTIVATION DES NOEUDS DE L ELEMENT  ..
C                       .............................................
         MORTEL=0
C         IAD=ADRES(NTYE)
         DO 31 J=1,NNO
            IF (VIE(NONO(J))) 32,32,31
   32       MORTEL=MORTEL+1
            MORT(MORTEL)=J
            IAD=ADRES(ITY0(NONO(J)))
            IT=TYPE(IAD+J)
            NRANG=NRANG+LIBF(IT)
   31    CONTINUE
C                       ................................................
C                       ..  ENREGISTREMENT DES RENSEIGNEMENTS LOCAUX  ..
C                       ................................................
         IF ( IABS(IMPRE) .GE. 8 ) THEN
            IF (IMPRE.LT.0) WRITE (IMPRIM,5010)
            WRITE (IMPRIM,5003) NEL,NTYE,NFRON1,NDSDE,NTALIR
            WRITE (IMPRIM,5004) NNO,(NONO(J),J=1,NNO)
            IF ( NEW .LE. 0 ) THEN
               WRITE (IMPRIM,5015) NEW
            ELSE
               WRITE (IMPRIM,5006) NEW,(NONO(NEWS(J)),J=1,NEW)
            END IF
            IF ( MORTEL .LE. 0 ) THEN
               WRITE (IMPRIM,5007) MORTEL
            ELSE
               WRITE (IMPRIM,5009) MORTEL,(NONO(MORT(J)),J=1,MORTEL)
            END IF
            IF ( IABS(IMPRE) .GE. 9 ) THEN
               WRITE (IMPRIM,5005) (ACTIF(J),J=1,NNO)
               DO 102 J=1,NTYPFR
                  K1=LFRON*(J-1)+1
                  K2=LFRON*J
                  WRITE (IMPRIM,5008) J,(FRONT(J0),J0=K1,K2)
  102          CONTINUE
            END IF
         END IF
         IF ( MORTEL .GT. 0 ) THEN
            DO 302 J=1,MORTEL
  302          FRONT(ACTIF(MORT(J)))=0
         END IF
         LE=7
         WRITE (NFFRON) LE,NEL,NTYE,NFRON1,NDSDE,NNO,MORTEL,NEW
         LE=NNO+NEW+MORTEL
         NMENR=NMENR+7+LE
         IF ( MORTEL .LE. 0 ) THEN
            IF ( NEW .LE. 0 ) THEN
               WRITE (NFFRON) LE,(ACTIF(J),J=1,NNO)
            ELSE
               WRITE (NFFRON) LE,(ACTIF(J),J=1,NNO),(NEWS(J),J=1,NEW)
            END IF
            NENR=NENR+1
            GO TO 20
         END IF
         IF ( NEW .LE. 0 ) THEN
            WRITE (NFFRON) LE,(ACTIF(J),J=1,NNO),(MORT(J),J=1,MORTEL)
         ELSE
            WRITE (NFFRON) LE,(ACTIF(J),J=1,NNO),(MORT(J),J=1,MORTEL)
     +              ,(NEWS(J),J=1,NEW)
         END IF
         NENR=NENR+1
   20 CONTINUE
      IF (IMPRE.GT.6) WRITE (IMPRIM,5010)
      IF (IABS(IMPRE).GT.2) WRITE (IMPRIM,2000) NE,NOE,NTYPFR,LFRON
      N=0
      DO 39 I=1,NTYPFR
         FRON1(I)=FRON2(I)-FRON1(I)+1
         IF (IABS(IMPRE).GT.2) WRITE (IMPRIM,3000) I,LIBF(I),FRON1(I)
         N=N+FRON1(I)*LIBF(I)
   39 CONTINUE
      N2=N*N
      N1=(N2+N)/2
      IF (IABS(IMPRE).GT.2) WRITE (IMPRIM,4000) NRANG,N,N2,N1,N
      IF (IABS(IMPRE).GT.6) WRITE (IMPRIM,5010)
C
C1000 FORMAT(' %% ERROR PFRON : LENGTH OF FRONT',I6,'  INSUFFICIENT'    #GB
C    +      /'  STOP COMPUTATION AT ELEMENT ',I6,'  FILE NFFRON',I6,    #GB
C    +'  INCOMPLETE'/' RESTART PREPAF WITH A VALUE OF LFRON >= : ',     #GB
C    +   I6)                                                            #GB
C2000 FORMAT(/' NUMBER OF ELEMENTS : ',I6/                              #GB
C    +        ' NUMBER OF NODES    : ',I6/                              #GB
C    +        ' NUMBER OF FRONTS   : ',I6/                              #GB
C    + ' LENGTH OF FRONT EXPECTED ( FOR ANY TYPE OF FRONT ) : ',I6/)    #GB
C3000 FORMAT(' FRONT NUMBER : ',I6,'  (NODES SUPPORTING ',I3,' D.O.F.) '#GB
C    +       /' LENGTH OF FRONT : ',I6)                                 #GB
C4000 FORMAT(/' NUMBER OF DEGREES OF FREEDOM OF SYSTEM         : ',I6/  #GB
C    +        ' NUMBER OF DEGREES OF FREEDOM OF FRONTAL SYSTEM : ',I6/  #GB
C    +        ' SIZE OF NON-SYMMETRIC FRONTAL MATRIX           : ',I6/  #GB
C    +        ' SIZE OF SYMMETRIC FRONTAL MATRIX               : ',I6/  #GB
C    +        ' SIZE OF FRONTAL R.H.S.                         : ',I6/) #GB
C5000 FORMAT(3('  . NODE',I6,' .',I6,'  ELEMENTS '),'.')                #GB
C5001 FORMAT(//,20X,'ARRAY VIE : VIE(I)=NO OF ELEMENTS CONTAINING NODE  #GB
C    + NOEUD I',//,1X,78('.'))                                          #GB
C5002 FORMAT(1X,78('.'))                                                #GB
C5003 FORMAT(/,' ELEMENT NO',I6,'  TYPE',I4,'  BOUNDARY',L4,            #GB
C    +'  SUB-DOMAIN',I4,'  ASSOCIATED ARRAYS',I4,/,1X,16('*'))          #GB
C5004 FORMAT(' NO OF NODES',8X,I6,'  NO',16I6,10(/9X,16I6))             #GB
C5005 FORMAT(' ADDRESSES IN FRONT',13X,16I6,10(/,33X,16I6))             #GB
C5006 FORMAT(' NO OF ACTIVE NODES',I6,'  NO',16I6,10(/9X,16I6))         #GB
C5007 FORMAT(' NO OF INACTIVE NODES',I3)                                #GB
C5008 FORMAT(/,' FRONT OF NODES OF TYPE',I5,100(/3X,21I6))              #GB
C5009 FORMAT(' NO OF INACTIVE NODES',I3,'  NO',16I6,10(/9X,16I6)        #GB
C    +)                                                                 #GB
C5010 FORMAT(/,1X,78('.'))                                              #GB
C5015 FORMAT(' NO OF ACTIVE NODES',I6)                                  #GB
C6000 FORMAT(' %% ERROR PFRON : DS MAIL ON FILE ( NOPFI=1 ) ET',        #GB
C    + ' NFMAIL=0 ')                                                    #GB
C
 1000 FORMAT(' %% ERREUR PFRON : LONGUEUR DU FRONT',I6,'  INSUFFISANTE' #F
     +      /'  ARRET DU CALCUL A L ELEMENT ',I6,'  FICHIER NFFRON',I6, #F
     +'  INCOMPLET'/' RELANCER  PREPAF AVEC UNE VALEUR DE LFRON >= : ', #F
     +   I6)                                                            #F
 2000 FORMAT(/' NOMBRE D ELEMENTS : ',I6/                               #F
     +        ' NOMBRE DE NOEUDS  : ',I6/                               #F
     +        ' NOMBRE DE FRONTS  : ',I6/                               #F
     + ' LONGUEUR DE FRONT PREVUE ( POUR TOUT TYPE DE FRONT ) : ',I6/)  #F
 3000 FORMAT(' FRONT NUMERO : ',I6,'  (NOEUDS SUPPORTANT ',I3,' D.L) '/ #F
     +       ' LONGUEUR DU FRONT : ',I6)                                #F
 4000 FORMAT(/' NOMBRE DE DEGRES DE LIBERTE DU SYSTEME         : ',I6/  #F
     +        ' NOMBRE DE DEGRES DE LIBERTE DU SYSTEME FRONTAL : ',I6/  #F
     +        ' TAILLE DE LA MATRICE FRONTALE NON SYMETRIQUE   : ',I6/  #F
     +        ' TAILLE DE LA MATRICE FRONTALE SYMETRIQUE       : ',I6/  #F
     +        ' TAILLE D UN SECOND MEMBRE FRONTAL              : ',I6/) #F
 5000 FORMAT(3('  . NOEUD',I6,' .',I6,'  ELEMENTS '),'.')               #F
 5001 FORMAT(//,20X,'TABLEAU VIE : VIE(I)=NBRE D''ELEMENTS CONTENANT LE #F
     + NOEUD I',//,1X,78('.'))                                          #F
 5002 FORMAT(1X,78('.'))                                                #F
 5003 FORMAT(/,' ELEMENT NO',I6,'  TYPE',I4,'  FRONTIERE',L4,'  SOUS-DOM#F
     +AINE',I4,'  TABLEAUX ASSOCIES',I4,/,1X,16('*'))                   #F
 5004 FORMAT(' NOMBRE DE NOEUDS',8X,I6,'  NO',16I6,10(/9X,16I6))        #F
 5005 FORMAT(' ADRESSES DANS FRONT',13X,16I6,10(/,33X,16I6))            #F
 5006 FORMAT(' NOMBRE DE NOEUDS ACTIVES',I6,'  NO',16I6,10(/9X,16I6))   #F
 5007 FORMAT(' NOMBRE DE NOEUDS DESACTIVES',I3)                         #F
 5008 FORMAT(/,' FRONT DES NOEUDS DE TYPE',I5,100(/3X,21I6))            #F
 5009 FORMAT(' NOMBRE DE NOEUDS DESACTIVES',I3,'  NO',16I6,10(/9X,16I6) #F
     +)                                                                 #F
 5010 FORMAT(/,1X,78('.'))                                              #F
 5015 FORMAT(' NOMBRE DE NOEUDS ACTIVES',I6)                            #F
 6000 FORMAT(' %% ERREUR PFRON : SD MAIL SUR FICHIER ( NOPFI=1 ) ET',   #F
     + ' NFMAIL=0 ')                                                    #F
C
      RETURN
      END
