       SUBROUTINE  BIHAP2(M,XM,NFMAIL,NIVMAI,NFCOOR,NIVCOO,NTACE,NTY,
     +                    NFF,NIVF,IF,NFG,NIVG,
     +                    IG,NOFR,NBFR,NDCC,NFTAE,NIVTAE,NTATAE)
C *********************************************************************
C
C BUT : CALCULE LES TABLEAUX ELEMENTAIRES POUR LA RESOLUTION D UN PB
C ---   DE DIRICHLET POUR L OPERATEUR BIHARMONIQUE PAR UNE METHODE
C       D ELEMNTS FINIS MIXTE .
C      ELEMENT FINI : P2 DROIT ET ISOPARAMETRIQUE
C .....................................................................
C  PARAMETRES :
C  -----------
C      M,XM   : SUPER TABLEAU DE TRAVAIL
C      NFMAIL : NO DE SUPPORT DE LA S.D.S MAIL
C      NIVMAI : NO DE NIVEAU DE LA S.D.S MAIL
C      NFCOOR : NO DE SUPPORT DE LA S.D.S COOR
C      NIVCOO : NO DE NIVEAU DE LA S.D.S COOR
C      NTACE  : NOMBRE DE TABLEAUX ELEMENTAIRES A CALCULER
C      NTY    : TYPE : 2 REEL SIMPLE PRECISION
C                      5 REEL DOUBLE PRECISION
C      IF     : 1 LE SECOND MEMBRE F FOURNI PAR UNE FONCTION
C               2 LE SECOND MEMBRE F EST DS LA SD NFB DE NIVEAU NIVF
C      IG     : 1 LES C.L G FOURNIES PAR UNE FONCTION
C               2 G EST DANS LA SD NFG DE NIVEAU NIVG
C      NOFR   : NOFR(NBFR) NUMEROS DE REFERENCES SUR LESQUELS IL Y A
C               DES C.L DU/DN=G
C      NDCC   : NOMBRE DE SECONDS MEMBRES
C      NFTAE  : NUMERO DE FICHIER DE LA S.D.S TAE
C      NITAE  : NUMERO DE NIVEAU DE LA S.S.S TAE
C      NTATAE : NBRE DE TABLEAUX A ASSOCIER PAR CARTES A TAE
C ---------------------------------------------------------------------
C      PROGRAMMEUR : MARINA VIDRASCU    INRIA
C ----------------------------------------------------------------------
C LES COMMONS DE TRAVAIL
C
C LES COMMONS DES S.D.
C
      CHARACTER*4 CHAR4,KINFO*80,TITRE*80
      LOGICAL TEST
      DIMENSION NZMAIL(67),NZTAE(22),NZCOOR(16),NZB(16)
      DIMENSION M(*),XM(*),X(6),Y(6),NAR(6)
     +         ,NOFR(*)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,
     +       NTYTAB(204),NTAB(204),IATAB(204),LTAB(204),NPERMU(204)
      COMMON/ALTAE/NETAE,NTAE1,IATAE1,LTAE1,   NTAE0,IATAE0,LTAE0,
     +                   NTAE2,IATAE2,LTAE2,   NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,   NNONO,IANONO,LNONO,
     +                   NTAE5,IATAE5,LTAE5
      COMMON/ALMAIL/NEMAIL,NMAI1,IAMAI1,LMAI1,   NMAI0,IAMAI0,LMAI0,
     +                     NMAI2,IAMAI2,LMAI2,   NMAI3,IAMAI3,LMAI3,
     +                     NTSIF,IATSIF,LTSIF,   NMAI4,IAMAI4,LMAI4,
     +                     NMAI5,IAMAI5,LMAI5,   NNDLA,IANDLA,LNDLA,
     +                     NMAI6,IAMAI6,LMAI6,   NMAI7,IAMAI7,LMAI7,
     +                     NMAI8,IAMAI8,LMAI8,   NNCTE,IANCTE,LNCTE,
     +                     NNCEL,IANCEL,LNCEL,   NNNOT,IANNOT,LNNOT,
     +                     NNPTE,IANPTE,LNPTE,   NNTAC,IANTAC,LNTAC,
     +                     NPTNO,IAPTNO,LPTNO,   NPTPO,IAPTPO,LPTPO,
     +                     NPTAA,IAPTAA,LPTAA,   NTYEL,IATYEL,LTYEL,
     +                     NCRNP,IACRNP,LCRNP,   NELEM,IAELEM,LELEM
      COMMON/ALCOOR/NECOOR,NCOO1,IACOO1,LCOO1,   NCOO0,IACOO0,LCOO0,
     +                     NCOO2,IACOO2,LCOO2,   NCOO3,IACOO3,LCOO3,
     +                     NCOO4,IACOO4,LCOO4
      COMMON/ALB/NEB,NB1,IAB1,LB1,NB0,IAB0,LB0,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB,IAB,LB
      EQUIVALENCE (NETAE,NZTAE(1)),(NEMAIL,NZMAIL(1)),(NEB,NZB(1)),
     +              (NECOOR,NZCOOR(1))
  100 FORMAT('1',130('$')/' M O D U L E  B I H A P 2 :',20A4/131('$')/)
10004 FORMAT( 'NOPFI=',I3/)
 1004 FORMAT(/' ELEMENT',I5//7(I3,E15.6))
C
C
      IMPRIM = IINFO('I')
      IMPRE = IINFO('BAVARD')
      TITRE = KINFO('TITRE')
C
C INITIALISER LES LONGUEURS DES TABLEAUX ELEMENTAIRES
C ---------------------------------------------------
      LMAT   = 21
      LSEM   = 6
      IECRTA = 1
      IMPR1  = IABS(IMPRE)
      CALL TYPMOT(NTY,NBREMO)
C
      M1     = 1
C     IVALF(G) TABLEAU DES VALEURS DE F(G) AUX NOEUDS
C     IF = 1  SI F FONCTION
C          2  SI F TABLEAU
C     IDEM POUR IG
      IF(IMPRE.EQ.0) GO TO 5
      WRITE (IMPRIM,100) TITRE
    5 CONTINUE
C
C  ADRESSER  ET LIRE LA S.D. MAIL
C  ------------------------------
      CALL SDREST(M,'MAIL',NFMAIL,NIVMAI,NZMAIL,67,
     +            NCMAIL,IACMAI)
C
C  ADRESSER ET LIRE LA S.D. COOR
C  -----------------------------
      CALL SDREST(M,'COOR',NFCOOR,NIVCOO,NZCOOR,16,
     +            NCCOOR,IACCOO)
      IF(NFCOOR.GT.0) READ(NFCOOR) LE,(M(IACOO4+I-1),I=1,LE)
C
C  CONSTRUIRE LA S.D. TAE
C  ----------------------
C
C     INITIALISER LE COMMUN DE TAE
C
      CALL INICSD(M,'TAE ',NIVTAE,NZTAE,22,NCTAE,IACTAE)
C     TABLEAU  TAE1
C
      CALL NOMLON(NTAE1,'TAE1',LTAE1,32)
      CALL READRE(1,CHAR4(NTAE1),IATAE1,LTAE1,M,N)
C
      CALL INTAB0('TAE ',NIVTAE,NTATAE,M(IATAE1))
C
C     TABLEAU  TAE2
C
      CALL NOMLON(NTAE2,'TAE2',LTAE2,16)
      CALL READRE(1,CHAR4(NTAE2),IATAE2,LTAE2,M,N)
C
      NE     = M(IAMAI3)
      NOE    = M(IAMAI3+1)
      NCACAR = M(IAMAI2+6)
      NOPFI1 = M(IAMAI2+11)
      NCOPNP = M(IAMAI2+7)
      IF(IMPRE.LT.0) WRITE (IMPRIM,10004) NOPFI1
      NTYELM = M(IAMAI2+2)
C     - -
C     LE TABLEAU NDLN  CONTIENS LE NOMBRE DE D.L  ASSOCIE A CHAQUE
C     NOEUD DE CHAQUE TYPE D'ELEMENT
C     ND =  NOMBRE DE D.L PAR NOEUD (SI CE NB EST CONSTANT )
C           0  SINON
C     - -
      IANDLN = 0
      CALL CNDLN(M,IANDLN,LNOET,NNOMAX,ND,NDLMAX,NZMAIL(2))
      M(IATAE2)    = NE
      M(IATAE2+1)  = NOE
      M(IATAE2+2)  = NTACE
      M(IATAE2+3)  = NNOMAX
      M(IATAE2+4)  = ND
      M(IATAE2+5)  = NDLMAX
      M(IATAE2+6)  = NTYELM
      M(IATAE2+7)  = LNOET
      M(IATAE2+8)  = 0
      M(IATAE2+9)  = 0
      M(IATAE2+10) = 2
      M(IATAE2+11) = 1
      M(IATAE2+12) = 0
      M(IATAE2+13) = 0
      M(IATAE2+14) = 3
      M(IATAE2+15) = 0
C
C     TABLEAU TAE3
C
      L1 = NTYELM+LNOET
      CALL NOMLON(NTAE3,'TAE3',LTAE3,L1)
      CALL READRE(1,CHAR4(NTAE3),IATAE3,LTAE3,M,N)
C
      DO 7 I = 1,NTYELM
           M(IATAE3+I-1) = M(IANNOT+I-1)
    7 CONTINUE
      DO 8 I = 1,LNOET
           M(IATAE3+NTYELM+I-1) = M(IANDLN+I-1)
    8 CONTINUE
C
C     TABLEAU TAE4
C
C ----------------------------------------------------------------------
C     NMMAST : NBRE MAX DE MOTS NECESSAIRES AU 1ER TABLEAU
C     NTY    : NO DU TYPE DU TABLEAU
C     NINDI  : NBRE D'INDICES DU TABLEAU
C     NC     : >0  SI STOCKAGE SYMETRIQUE
C              <0  SI STOCKAGE NON SYMETRIQUE
C ----------------------------------------------------------------------
C
C     LE TYPE DES TABLEAUX
C
      GO TO (41,42,43,44),NTACE
C
   44 NMNST4 = LSEM
      NC4    = -1
      NIND4  = 2
C
   43 NMNST3 = LMAT
      NC3    = 1
      NIND3  = 1
C
   42 NMNST2 = LSEM
      NC2    = -1
      NIND2  = 2
C
   41 NMNST1 = LMAT
      NC1    = 1
      NIND1  = 1
C
      L2 = 4*NTACE
      CALL NOMLON(NTAE4,'TAE4',LTAE4,L2)
      CALL READRE(1,CHAR4(NTAE4),IATAE4,LTAE4,M,N)
C
      GO TO (51,52,53,54),NTACE
C
   54 M(IATAE4+12) = NMNST4*NBREMO
      M(IATAE4+13) = NTY
      M(IATAE4+14) = NIND4
      M(IATAE4+15) = NC4
C
   53 M(IATAE4+8)  = NMNST3*NBREMO
      M(IATAE4+9)  = NTY
      M(IATAE4+10) = NIND3
      M(IATAE4+11) = NC3
C
   52 M(IATAE4+4)  = NMNST2*NBREMO*NDCC
      M(IATAE4+5)  = NTY
      M(IATAE4+6)  = NIND2
      M(IATAE4+7)  = NC2
C
   51 M(IATAE4)    = NMNST1*NBREMO
      M(IATAE4+1)  = NTY
      M(IATAE4+2)  = NIND1
      M(IATAE4+3)  = NC1
C
      CALL IMTADE(M,IMPRE,NZTAE(2))
C
C     TABLEAU NONO
C
      L = 8
      CALL NOMLON(NNONO,'NONO',LNONO,L)
      CALL READRE(1,CHAR4(NNONO),IANONO,LNONO,M,N)
C ---------------------------------------------------------------------
C     -LE PREMIER TABLEAU CORESPOND AUX  MATRICES ELEM  POUR LE PRODUIT
C      GRAD(U)*GRAD(V)
C
C     -LE SECOND TABLEAU CORESPOND AUX SECONDS MEMBRES ELEMENT.POUR  F
C
C     -LE TROISIEME TABLEAU CORRESPOND  AUX  MATRICES ELEMENTAIRES POUR
C      LE PRODUIT  U*V
C
C     -LE QUATRIEME TABLEAU CORESPOND AUX INTEGRALES SUR GAMA.
C ---------------------------------------------------------------------
C     RECUPERER  UN TABLEAU DE TRAVAIL POUR LES SECONDS MEMBRES
      LSF    = LSEM*NDCC*NBREMO
      LSF1   = 9*NBREMO
      LSF    = MAX0(LSF,LSF1)
      IASF   = 0
      NSF    = ICHAR4('SF  ')
      CALL ADRESS(NTY,CHAR4(NSF),IASF,LSF,M)
C
C     TABLEAU TAE5
C
      L      = MAX0(LMAT,LSEM*NDCC)*NBREMO + 2
      CALL NOMLON(NTAE5,'TAE5',LTAE5,L)
      CALL READRE(NTY,CHAR4(NTAE5),IATAE5,LTAE5,M,N)
C
      CALL SDSAUV(M,'TAE ',NFTAE,NIVTAE,NZTAE,22,NCTAE,IACTAE,
     +                  NMETAE)
C +++++++
C
      IF(NTACE.EQ.1) GO TO 39
C     CAS OU F EST DONNE COMME TABLEAU
C ++++++++
      IF(IF.EQ.1.) GO TO 23
      CALL SDREST(M,'B   ',NFF,NIVF,NZB,16,NCF,IACF)
      IF(NFF.GT.0) READ(NFF) LE,(M(IAB+K-1),K=1,LE)
C
   23 CONTINUE
      IF(NTACE.LE.3) GO TO 39
      IF(IG.EQ.1) GO TO 39
      CALL SDREST(M,'B   ',NFG,NIVG,NZB,16,NCG,IACG)
      IF(NFG.GT.0) READ(NFG) LE,(M(IAB+K-1),K=1,LE)
   39 CONTINUE
C     -----------------------------------------------------------------
C     -- BOUCLE SUR LES ELEMENTS-FORMATION DES TABLEAUX ELEMENTAIRES --
C     -----------------------------------------------------------------
      IA     = IAELEM-1
      IDEP   = 7
      IF(NCACAR.EQ.0) IDEP = 6
      NBRE   = 0
      IF(IMPR1.EQ.6)NBRE = 10
      IF(IMPR1.GT.6)NBRE = NE
      DO 12 I = 1,NE
            IF(NOPFI1.EQ.0) GO TO 13
C           DANS MAIL CHAQUE TABLEAU CONSTITUE UN ENREGISTREMENT
            IA     = IAELEM-1
            READ(NFMAIL) LE,(M(IA+K),K = 1,LE)
C
   13       NTYE   = M(IA+2)
            NFRON  = M(IA+3)
            NDSDE  = M(IA+4)
            NCODE  = M(IANCEL+NTYE-1)
            MFR    = NBARET(NCODE)
            NTALIR = M(IA+5)
            NNO    = M(IA+IDEP)
            IA     = IA+IDEP
            LE     = NNO+2
            WRITE(NFTAE) LE,NTYE,NNO,(M(IA+K), K = 1,NNO)
            NMETAE = NMETAE+LE+1
            NETAE  = NETAE+1
            IAN    = IA
C           RECUPERATION DES COORDONNEES DES SOMMETS
            IND    = IA
            IA     = IA+NNO
            IF(NCOPNP.NE.1)IND = IND+NNO+1
            NPO    = M(IND)
            DO  14 K = 1,NPO
                   N    = M(IND+K)
                   X(K) = XM(IACOO4-2+2*N)
                   Y(K) = XM(IACOO4-1+2*N)
   14       CONTINUE
            IF(NTYE.EQ.2) GO TO 303
            IOPT   = 1
            GO TO(301,302),NBREMO
  301       CALL DBIP2R(M,XM,IOPT,X,Y,NI,NI,NI,NI,NI,0,NDSDE,NI)
            GO TO 303
  302       CALL DBIP2D(M,XM,IOPT,X,Y,NI,NI,NI,NI,NI,0,NDSDE,NI)
  303       CONTINUE
C
C           MISE A 0 DES NUMEROS DES FRONTIERES
C
            DO 123 K = 1,MFR
                   NAR(K) = 0
  123       CONTINUE
C           SE PLACER  AVANT LE DERNIER TABLEAU A LIRE
            NTA    = NTALIR
            IF(NFRON.NE.0) NTA = NTA-1
            IF(NTA)15,15,16
C
   16       CALL AELESU(M,NCOPNP,NTYE,NTA,IAPTAA,IATYEL,IA,0)
            GO TO 21
C
   15       IF(NCOPNP.NE.1)IA = IA+NPO+1
            NTALIR = NTALIR-NTA
            IF(NTALIR) 21,21,18
C           TABLEAU DES FRONTIERES.SEULS LES NUMEROS DES ARETES SONT
C           UTILISES
   18       CALL CARET(M,M(IA+1),2,2,NAR,MFR,NCODE,MOT)
            IA     = IA+MOT
   21       CONTINUE
C
C           CALCUL DE LA MATRICE ELEMENTAIRE
C           - - - - - - - - - - - - - - - - -
            GO TO (61,62),NTYE
C
C           ELEMENT DROIT
C           --------------
C
   61       GO TO (1001,1002),NBREMO
C           SIMPLE PRECISION
 1001       CALL RDP2DR(X,Y,3,M(IATAE5),21)
            GO TO 1003
C           DOUBLE PRECISION
 1002       CALL RDP2DD(X,Y,3,M(IATAE5),21)
            GO TO 1003
C
C           ELEMENT COURBE
C           --------------
C
   62       GO TO (1011,1012),NBREMO
C           SIMPLE PRECISION
 1011       CALL RDP2CR(X,Y,6,M(IATAE5),21)
            GO TO 1003
C           DOUBLE PRECISION
 1012       CALL RDP2CD(X,Y,6,M(IATAE5),21)
C
C           TRANSFERT SUR FICHIER
 1003       NMMAST = NMNST1*NBREMO
            LE     = NMMAST+1
            WRITE(NFTAE) LE,NMNST1,(M(IATAE5+K-1),K = 1,NMMAST)
            NMETAE = NMETAE+LE+1
            NETAE  = NETAE+1
C
           NUTA    = 1
           IF(I.LE.NBRE) CALL ECRTAE(M(IATAE5),M(IATAE5),M(IATAE5),
     +                               NMNST1,NTY,I-1,NUTA,IECRTA,1)
C          CALCUL DU SECOND MEMBRE ELEMENTAIRE
C          - - - - - - - - - - - - - - - - - -
           IF(NTACE.EQ.1) GO TO 12
C          RECUPERER LES VALEURS DE F
           IOPT    = 2
           GO TO(2001,2002),NBREMO
 2001      CALL DBIP2R(M,XM,IOPT,X,Y,IAN,IASF,IF,IACF,NDCC,0,NDSDE,0)
           GO TO 2003
 2002      CALL DBIP2D(M,XM,IOPT,X,Y,IAN,IASF,IF,IACF,NDCC,0,NDSDE,0)
 2003      GO TO (26,28),NTYE
C
C          ELEMENT DROIT
C          -------------
   26      GO TO (261,262),NBREMO
C
C          SIMPLE PRECISION
  261      CALL SDP2DR(X,Y,3,M(IASF),6,M(IATAE5),6*NDCC)
           GO TO 263
C          DOUBLE PRECISION
  262      CALL SDP2DD(X,Y,3,M(IASF),6,M(IATAE5),6*NDCC)
           GO TO 263
C
C          ELEMENT COURBE
C          --------------
   28      GO TO (264,265),NBREMO
C
C          SIMPLE PRECISION
  264      CALL SDP2CR(X,Y,6,M(IASF),6,M(IATAE5),6*NDCC)
           GO TO 263
C          DOUBLE PRECISION
  265      CALL SDP2CD(X,Y,6,M(IASF),6,M(IATAE5),6*NDCC)
C
C          TRANSFERT SUR FICHIER
  263      N      = NMNST2*NDCC*NBREMO
           LE     = N+2
           WRITE(NFTAE) LE,NDCC,NMNST2,(M(IATAE5+K-1),K = 1,N)
           NMETAE = NMETAE+LE+1
           NETAE  = NETAE+1
           NDC6   = LSEM*NDCC
           NUTA   = 2
           IF(I.LE.NBRE) CALL ECRTAE(M(IATAE5),M(IATAE5),M(IATAE5),NDC6
     +                              ,NTY,I-1,NUTA,IECRTA,1)
C          LA DEUXIEME MATRICE  ELEMENTAIRE
C          - - - - - - - - - - - - - - - - -
           IF(NTACE.EQ.2) GO TO 12
           GO TO (71,72),NTYE
C
C          ELEMENT DROIT
C          -------------
   71      GO TO(4001,4002),NBREMO
C          SIMPLE PRECISION
 4001      CALL MDP2DR(X,Y,3,M(IATAE5),21)
           GO TO 4003
C          DOUBLE PRECISION
 4002      CALL MDP2DD(X,Y,3,M(IATAE5),21)
           GO TO 4003
C
C          ELEMENT COURBE
C          ---------------
   72      GO TO(4011,4012),NBREMO
C          SIMPLE PRECISION
 4011      CALL MDP2CR(X,Y,6,M(IATAE5),21)
           GO TO 4003
C          DOUBLE PRECISION
 4012      CALL MDP2CD(X,Y,6,M(IATAE5),21)
C          TRANSFERT SUR FICHIER
 4003      NMMAST = NMNST3*NBREMO
           LE     = NMMAST+1
           WRITE(NFTAE) LE,NMNST3,(M(IATAE5+K-1),K = 1,NMMAST)
           NUTA   = 3
           IF(I.LE.NBRE) CALL ECRTAE(M(IATAE5),M(IATAE5),M(IATAE5),
     +                               NMNST3,NTY,I-1,NUTA,IECRTA,1)
           NMETAE = NMETAE+LE+1
           NETAE = NETAE+1
C
C          L'INTEGRALE SUR LA FRONTIERE
C          - - - - - - - - - - - - - - -
           IF(NTACE.EQ.3) GO TO 12
C          VOIR SI C'EST UNE FRONTIERE QUI INTERESSE
           IF(NFRON.EQ.0 )GO TO 125
           DO 17 IN = 1,LSF
   17      M(IASF+IN-1) = 0
           TEST = .FALSE.
           DO  47  K = 1,3
                   IF(NAR(K).EQ.0) GO TO 47
                   DO 48 KK = 1,NBFR
                         IF(NAR(K).EQ.NOFR(KK)) GO TO 49
   48              CONTINUE
                   NAR(K) = 0
                   GO TO 47
   49              TEST = .TRUE.
                   IOPT = 3
                   GO TO(304,305),NBREMO
  304              CALL DBIP2R(M,XM,IOPT,X,Y,IAN,IASF,IG,IACG,NDCC,K,
     +                         NDSDE,NAR(K))
                   GO TO 306
  305              CALL DBIP2D(M,XM,IOPT,X,Y,IAN,IASF,IG,IACG,NDCC,K,
     +                         NDSDE,NAR(K))
  306              CONTINUE
   47      CONTINUE
           IF(.NOT.TEST)GO TO 125
           GO TO (81,82),NTYE
C
C          ELEMENT DROIT
C          -------------
   81      GO TO(5001,5002),NBREMO
C          SIMPLE PRECISION
 5001      CALL GDP2DR(X,Y,3,M(IASF),9,M(IATAE5),6,NAR,3)
           GO TO 5003
C          DOUBLE PRECISION
 5002      CALL GDP2DD(X,Y,3,M(IASF),9,M(IATAE5),6,NAR,3)
           GO TO 5003
C
C          ELEMENT COURBE
C          --------------
   82      GO TO(5011,5012),NBREMO
C          SIMPLE PRECISION
 5011      CALL GDP2CR(X,Y,6,M(IASF),6,M(IATAE5),6,NAR,3)
           GO TO 5003
C          DOUBLE PRECISION
 5012      CALL GDP2CD(X,Y,6,M(IASF),6,M(IATAE5),6,NAR,3)
C
C          TRANSFERT SUR LE FICHIER NFTAE
C
 5003      NUTA = 4
           IF(I.LE.NBRE)CALL ECRTAE(M(IATAE5),M(IATAE5),M(IATAE5),
     +                              NMNST4,NTY,I-1,NUTA,IECRTA,1)
           NMMST4 = NMNST4
 1212      CONTINUE
           N      = NMMST4*NBREMO
           LE     = N+2
           WRITE(NFTAE) LE,M1,NMMST4,(M(IATAE5+K-1),K = 1,N)
           NMETAE = NMETAE+LE+1
           NETAE  = NETAE+1
           GO TO 12
C
  125      CONTINUE
           NMMST4 = 1
           M(IATAE5)          = 0
           M(IATAE5+NBREMO-1) = 0
           GO TO 1212
   12 CONTINUE
      CALL TUER(CHAR4(NSF),M)
      END
