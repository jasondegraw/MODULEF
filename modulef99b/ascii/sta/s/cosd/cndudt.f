      SUBROUTINE CNDUDT(M,XM,DM,NOEUD,NONEU,NDSM,NTYTAE,DIRECT,NEB0,
     +                  B,DB,NOAPAG,NBLOC,MB3,DUDT,DDUDT)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C             SOUS-PROGRAMME CNDUDT
C             --------------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ......................................................................
C   BUT :
C   ---    DANS LE CAS D UN TRAITEMENT DE THERMO-ELASTICITE CREE
C          POUR CHAQUE ELEMENT LE TABLEAU DES DEFORMATIONS INITIALES
C  LES PARAMETRES :
C  ---------------
C     M,XM,DM : SUPER TABLEAU DE TRAVAIL
C     NOEUD   : NOMBRE DE NOEUDS DE L'ELEMENT COURANT
C     NONEU   : LISTE DES NOEUDS
C     NDSM    : NOMBRE DE SECONDS MEMBRES (CAS DE CHARGE)
C     NTYTAE  : TYPE DE LA S.D. TAE
C     DIRECT  : TABLEAU CONTENANT DES INFOS SUR LA S.D. B
C                - NFB     : NUMERO D'UNITE LOGIQUE DE LA S.D. B        
C                - NTYB    : TYPE DU TABLEAU B
C                - IAMP    : ADRESSE DU TABLEAU DES NO LOCAUX DES D.L
C                          DANS L ORDRE CROISSANT 
C                - IADLPN  : ADRESSE DU TABLEAU CONTENANT LES POINTEURS
C                          DU NO DU D.L AVANT CHAQUE NOEUD DE L ELEMENT 
C                - LPAGE   : NOMBRE DE MOTS D UNE PAGE
C                - IANPAG  : ADRESSE DES NOMS DES PAGES EN M.C
C                      IANPAG + NBMAPA : ADRESSE DES ADRESSES DES PAGES
C                      IANPAG + NBMAPA*2 : NOS M.S DES PAGES EN M.C
C                - NBMAPA  : NBRE MAX DE PAGES EN M.C DE LA S.D PAGINEE
C                          (1-ERS TABLEAUX EXCEPTES)
C                          ATTENTION : CETTE VALEUR DOIT ETRE COMPRISE 
C                          ENTRE 1 ET 35 SOUS PEINE DE MODIFIER SA 
C                          VALEUR
C                - N       : NOMBRE DE PAGES DE B ACTUELLEMENT EN M.C
C     NEB0    : NO DE LA PAGE PRECEDANT LA 1-ERE DU TABLEAU PAGINE M.S
C     B,DB    : SECOND MEMBRE EN SIMPLE (DOUBLE) PRECISION
C     NOAPAG  : NUMERO PROBABLE DE LA PAGE CHERCHEE
C     NBLOC   : NOMBRE DE PAGES
C     MB3     : POINTEUR SUR LE DERNIER D.L DE CHAQUE PAGE DECALE DE 1
C   DUDT,DDUDT: TABLEAU DES DEFORMATIONS INITIALES PAR ELEMENT
C  ..................................................................
C     PROGRAMMEUR : MARINA VIDRASCU         ** INRIA ** 1982
C  ..................................................................
      INTEGER DIRECT(*)
      DOUBLE PRECISION DM,DB,DDUDT
      DIMENSION M(*),XM(*),DM(*),NONEU(*),B(NDSM,*),DB(NDSM,*),
     +          MB3(*),DUDT(NDSM,*),DDUDT(NDSM,*)
C
      IMPRIM = IINFO('I')
C
      NFB  = DIRECT(1)
      NTYB = DIRECT(2)
C
C     NTHELA  : INDICATEUR POUR CALCUL THERMOELASTIQUE
C            0 PAS DE THERMO-ELASTICITE
C            1 THERMO-ELASTICITE LORS D UN TRAITEMENT THERMIQUE
C            2 THERMO-ELASTICITE LORS D UN TRAITEMENT ELASTIQUE
      NTHELA = 3
      IF (NTYTAE.EQ.2 .AND. NTYB.EQ.5) NTHELA = 2
      IF (NTYTAE.EQ.5 .AND. NTYB.EQ.2) NTHELA = 1
      IF (NTHELA.NE.3) GOTO 1
      WRITE (IMPRIM,100) NTYTAE,NTYB
      STOP
    1 CONTINUE
C
      IF(NFB) 7,2,2
C
C     B SEQUENTIEL
C     ------------
C
    2 GO TO (3,5),NTHELA
    3 CONTINUE
C
C     SIMPLE PRECISION (TAE DBLE - B SIMPLE)
C     ----------------
      NN    = 0
      DO 4 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
         DO 4 J=I1,I2
            NN = NN+1
            DO 4 NDC=1,NDSM
               DDUDT(NDC,NN) = DBLE(B(NDC,J))
    4 CONTINUE
      RETURN
C
    5 CONTINUE
C
C     DOUBLE PRECISION (TAE SIMPLE - B DBLE)
C     ----------------
      NN    = 0
      DO 6 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
         DO 6 J=I1,I2
            NN = NN+1
            DO 6 NDC=1,NDSM
               DUDT(NDC,NN) = SNGL(DB(NDC,J))
    6 CONTINUE
      RETURN
C
C     B EN ACCES DIRECT
C     -----------------
C
    7 CONTINUE
      IAMP   = DIRECT(3)
      IADLPN = DIRECT(4)
      LPAGE  = DIRECT(5)
      IANPAG = DIRECT(6)
      NBMAPA = DIRECT(7)
      N      = DIRECT(8)
C
C  CALCUL DES POINTEURS SUR LE DL QUI PRECEDE CHAQUE NOEUD
C  -------------------------------------------------------
      IGRAND = 0
      JJ     = 0
      DO 9 J=1,NOEUD
         M(IADLPN - 1 + J) = JJ
         JNUM              = NONEU(J)
         JJ                = JJ+NDL(JNUM+1)-NDL(JNUM)
    9 CONTINUE
      M(IADLPN + NOEUD) = JJ
C
C  CALCUL DE MP(I) ADRESSE DS NUMEROTATION LOCALE DU I EME NOEUD
C  PAR ORDRE CROISSANT
C
C   EX: NONEU 15 7 13  MP(1)=2 MP(2)=3 MP(3)=1
      CALL RACRNO(NOEUD,NONEU,M(IAMP))
C
      GO TO (8,11),NTHELA
C
    8 CONTINUE
C
C     SIMPLE PRECISION (TAE DBLE - B SIMPLE)
C     ----------------
      DO 10 I=1,NOEUD
         J1 = M(IAMP-1+I)
         I1 = NDL(NONEU(J1))+1
         I2 = NDL(NONEU(J1)+1)
         NN  = M(IADLPN - 1 + J1)
         DO 10 J=I1,I2
             NN = NN+1
             CALL NUPAGE(M,NBLOC,MB3,N,M(IANPAG+2*NBMAPA),
     +                   M(IANPAG+NBMAPA),LPAGE,-NFB,
     +                   NEB0,IGRAND,J,NOAPAG,NPMC,IB,LDECAL)
             IB = IB-1+(LDECAL-1)*NDSM
             DO 10 NDC=1,NDSM
                DDUDT(NDC,NN) = DBLE(XM(IB+NDC))
   10 CONTINUE
      RETURN
C
   11 CONTINUE
C
C     DOUBLE PRECISION (TAE SIMPLE - B DBLE )
C     ----------------
       NTYTA = IINFO('REEL2')
       CALL TYPMOT(NTYTA,NBREMO)
C
      DO 13 I=1,NOEUD
         J1 = M(IAMP - 1 + I)
         I1 = NDL(NONEU(J1))+1
         I2 = NDL(NONEU(J1)+1)
         NN  = M(IADLPN -1 + J1)
         DO 13 J=I1,I2
            NN = NN+1
            CALL NUPAGE(M,NBLOC,MB3,N,M(IANPAG+2*NBMAPA),
     +                   M(IANPAG+NBMAPA),LPAGE,-NFB,
     +              NEB0,IGRAND,J,NOAPAG,NPMC,IB,LDECAL)
            IB = (IB-1)/NBREMO+(LDECAL-1)*NDSM
            DO 13 NDC=1,NDSM
               DUDT(NDC,NN) = SNGL(DM(IB+NDC))
   13 CONTINUE
C
C
  100 FORMAT (' CNDUDT: NTYTAE=',I6,' NTYB=',I6,' CAS NON TRAITE')      #F
C 100 FORMAT (' CNDUDT: NTYTAE=',I6,' NTYB=',I6,' CASE NOT TREATED')    #GB
      RETURN
C
      END
