       SUBROUTINE PREPA1(M,XM,DM,CM,CDM,NCODST,IS,NTY,MUDL,MUA4,LBDP,
     +                  LBDPDL,NFMAIL,NFBDCL,NNOMAX,NE,NOE,NDSM,
     +                  NCLRL,NTDL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP PREPA1 : CALCUL DE MUA4  ( DECALAGE DE 1 : MUA4(1) = 0 )
C  ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  3 CAS : NCODST = 1 : MATRICE  SYMETRIQUE -1 NON SYMETRIQUE
C          NCODST = 1 : MUA4(I+1)=ADRESSE DU I-EME COEFFICIENT DIAGONAL
C          NCODST = 0 : MUA4(1)=0 MUA4(2)=ORDRE DE LA MATRICE=NTDL
C          NCODST = -1: MUA4(I+1)=ADRESSE DU I-EME COEFFICIENT DIAGONAL
C PARAMETRES D ENTREE:
C --------------------
C M,XM,DM,CM,CDM  : SUPER TABLEAU DE TRAVAIL SELON TYPE
C NCODST : CODE DE STOCKAGE DU PROFIL DE LA MATRICE
C IS     : 0 SI STOCKAGE PAR NOEUDS DE MUA4 , 1 SI PAR D.L
C NTY    : TYPE DES TABLEAUX A B ET BCL4 BCL6
C MUDL   : TABLEAU MUA4 LORSQUE LE STOCKAGE EST PAR D.L
C MUA4   : TABLEAU MUA4 STOCKAGE PAR NOEUDS
C LBDP   : 1/2 LARGEUR DE LA BANDE EN NOEUDS + 1
C LBDPDL : 1/2 LARGEUR DE LA BANDE EN D.L.   + 1
C NFMAIL : NUMERO DU FICHIER DE LA S.D.E. MAIL
C NFBDCL : NUMERO DU FICHIER DE LA S.D.E. BDCL
C NNOMAX : NOMBRE MAX DE NOEUDS PARMI TOUS LES TYPES D'ELEMENTS
C NE     : NOMBRE D'ELEMENTS DU MAILLAGE
C NOE    : NOMBRE DE NOEUDS DU MAILLAGE
C NDSM   : NOMBRE DE SECONDS MEMBRES DU SYSTEME A RESOUDRE
C NCLRL  : NOMBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C          A1*U1 + ....... + AN*UN = ALPHA
C          LA DESCRIPTION D'UNE TELLE RELATION LINEAIRE EST FAITE
C          DANS LA S.D. BDCL A L'AIDE DES NUMEROS DES NOEUDS,DES D.L.
C NTDL   : NOMBRE TOTAL DE DEGRES DE LIBERTE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : A PERRONNET LAN189 PARIS ET INRIA      SEPTEMBRE 1977
C       JP PELLE  D LEGUILLON LAB. MECA.THEORIQUE   PARIS  FEVRIER 1982
C  .....................................................................
      DOUBLE PRECISION DM,DMAX,D
      DOUBLE COMPLEX CDM
      COMPLEX CM,C
      DIMENSION MUA4(*),CM(*),CDM(*),MUDL(*),M(*),XM(*),DM(*)
     + ,NZMAIL(67)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,
     +       NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +       NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +       NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +       NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +       NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +       NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +       NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +       NMAIL,IAMAIL,LMAIL
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,LMUA5
      COMMON/ALBDCL/NEBDCL,NBDC0,IABDC0,LBDC0,NBDC1,IABDC1,LBDC1,
     +                     NBDC2,IABDC2,LBDC2,NBDC3,IABDC3,LBDC3,
     +                     NBDC4,IABDC4,LBDC4,NBDC5,IABDC5,LBDC5,
     +                     NBDC6,IABDC6,LBDC6
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      EQUIVALENCE (NEMAIL,NZMAIL(1))
C
      IMPRIM = IINFO('I')
      NCLRLA = 0
      IF ( NCODST .NE. 0 ) GO TO 1
      IF ( NCLRL ) 88,88,2
    1 IF ( NCLRL .LE. 0 ) GO TO 171
    2 NTYB = M(IABDC2)
      IF ( NTYB .NE. NTY ) THEN
         WRITE (IMPRIM,1001) NTY,NTYB
         CALL ARRET(1001) 
      END IF
      IF ( NTYB .NE. 2 .AND. (NTYB .LT. 5 .OR. NTYB .GT. 7) ) THEN
         WRITE (IMPRIM,1002) NTYB
         CALL ARRET(1002) 
      END IF
      CALL TYPMOT(NTYB,NBREMO)
      NCART = M(IABDC2+1)
      NOPFI = M(IABDC2+3)
      NCLRL = M(IABDC2+2)
      IF ( NOPFI .EQ. 1  .AND.  NFBDCL .EQ. 0 ) GO TO 87
      IF ( NOPFI .EQ. 0  .OR.   NCART  .EQ. 0 ) GO TO 4
C
C   SAUT DES ENREGISTREMENTS INUTILES
C   ---------------------------------
      DO 3 I=1,NCART
         READ(NFBDCL)
    3 CONTINUE
    4 IA5 = IABDC5
      IA6 = IABDC6
C
C   ADRESSAGE TABLEAU AUXILIAIRE 'NOMA' ET DU TABLEAU 'NEMA'
C   POUR I=1,NCLRL
C        NOMA(I) = NUMERO DU NOEUD DE LA RELATION LINEAIRE DONT LE
C                  COEFFICIENT EST MAXIMUM EN VALEUR ABSOLUE
C        NOMA(I) = 0 SI TOUS LES NOEUDS DE LA RELATION LINEAIRE SONT
C                  EGAUX
C        NEMA(I) = NUMEROS DES DL
      IANOMA = 0
      CALL READRE(1,'NOMA',IANOMA,NCLRL,M,NRET)
      IANEMA = 0
      CALL READRE(1,'NEMA',IANEMA,NCLRL,M,NRET)
C
C          BOUCLE SUR LES 'RL'. INITIALISATION DE NOMA
C          -------------------------------------------
      NTRSUP = 0
      DO 14 I=1,NCLRL
         IF ( NOPFI .EQ. 1 ) READ (NFBDCL) LE,L5,(M(IABDC5-1+J),J=1,L5),
     +                                     L6,(M(IABDC6-1+J),J=1,L6)
         DMAX = 0.D0
         NTRL = M(IA5)
         IF ( NTRL .LE. 1 ) THEN
            WRITE (IMPRIM,1007) I
            CALL ARRET(1002) 
         END IF
         NTRSUP = MAX(NTRSUP,NTRL)
         NTRL1  = NTRL - 1
         DO 6 IN=1,NTRL1
            NOEIN = M(IA5-1+2*IN)
            NDLIN = M(IA5+2*IN)
            IN1   = IN + 1
            DO 6 JN=IN1,NTRL
               IF ( NOEIN .NE. M(IA5-1+2*JN) ) GO TO 6
               IF ( NDLIN .NE. M(IA5+2*JN) ) GO TO 6
               WRITE (IMPRIM,1008) I,IN,JN
               CALL ARRET(1008) 
    6   CONTINUE
        INDIC = NTRL
        NO1   = M(IA5+1)
        DO 13 IN=1,NTRL
C
C          VERIFIER Q'UN NOEUD PIVOT N'APPARAIT PAS DANS LA RELATION
C          AVEC LE MEME D.L.
           DO 131 IPI = 1,I-1
                IF (  M(IA5-1+2*IN) .EQ. M(IANOMA+IPI-1) .AND.
     +                M(IA5+2*IN)   .EQ. M(IANEMA+IPI-1)  ) THEN
                   WRITE(IMPRIM,1009) I,IN,IPI
                   CALL ARRET(1009) 
                END IF
  131   CONTINUE
           IF ( NO1 .EQ. M(IA5-1+2*IN) ) INDIC = INDIC - 1
           GO TO(13,7,13,13,8,9,10),NTYB
    7      D = XM(IA6+IN)
           GO TO 11
    8      D = DM((IA6-1)/2+1+IN)
           GO TO 11
    9      C = CM((IA6-1)/2+1+IN)
           D = CABS(C)
           GO TO 11
   10      C = CDM((IA6-1)/4+1+IN)
           D = CABS(C)
   11      IF ( DABS(D) .LE. DMAX ) GO TO 13
           INMAX = IN
           DMAX = DABS(D)
   13   CONTINUE
         M(IANOMA-1+I) = 0
         IF ( INDIC .NE. 0 ) M(IANOMA-1+I) = M(IA5-1+2*INMAX)
         M(IANEMA-1+I) = M(IA5+2*INMAX)
         IF ( NOPFI .NE. 0 ) GO TO 14
         IA5 = IA5 + 2*NTRL + 1
         IA6 = IA6 + (NTRL+1)*NBREMO
   14 CONTINUE
C      ******************************************************
C        TEST SI LES NOMA(I) NON NULS SONT DISTINCTS
C        RECHERCHE SI UNE AU MOINS DES 'RL' DOIT ETRE TRAITEE
C        NCLRLA = NOMBRE DE RL A TRAITER EFFECTIVEMENT
C      ******************************************************
      IF ( NCLRL .NE. 1 ) THEN
         NCL1 = NCLRL - 1
         DO 16 I=1,NCL1
            I1=I+1
            IF ( M(IANOMA-1+I) .EQ. 0 ) GO TO 16
            NCLRLA = NCLRLA + 1
            DO 15 J=I1,NCLRL
               IF ( M(IANOMA-1+I) .NE. M(IANOMA-1+J) ) GO TO 15
               IF ( M(IANEMA-1+I) .NE. M(IANEMA-1+J) ) GO TO 15
               WRITE (IMPRIM,1004)
               CALL ARRET(1004) 
   15       CONTINUE
   16    CONTINUE
      END IF
      IF ( M(IANOMA+NCLRL-1) .NE. 0 ) NCLRLA = NCLRLA + 1
      IF ( NCODST .EQ. 0 ) GO TO 89
C  *****************************************************************
C  BOUCLE SUR LES ELEMENTS;CONSTRUCTION DE 'MUA4'ET DETERMINATION DU
C  NOMBRE D ELEMENTS ASSOCIES A CHAQUE NOMA(I) NON NUL
C  NEMA(I) = NOMBRE D ELEMENTS ASSOCIES A NOMA(I)
C  *****************************************************************
      IF ( NCLRLA .NE. 0 ) THEN
         DO 17 I=1,NCLRL
            M(IANEMA-1+I) = 0
   17    CONTINUE
      ELSE
         CALL TUER('NEMA',M)
      END IF
  171 NOE1 = NOE + 1
      DO 18 J=1,NOE1
         MUA4(J)=0
   18 CONTINUE
      NCACAR = M(IAMAI2+6)
      NCONOP = M(IAMAI2+7)
      NOPFI1 = M(IAMAI2+11)
      IF ( NOPFI1 .NE. 0  .AND.  NFMAIL .EQ. 0 ) THEN
         WRITE (IMPRIM,1000)
         CALL ARRET(1000) 
      END IF
      NN1 = 7
      IF ( NCACAR .EQ. 0 ) NN1 = 6
      IELE1 = IAMAIL - 1
      IA    = IELE1
C                       ***********************
C                       BOUCLE SUR LES ELEMENTS
C                       ***********************
      NNOSUP = 0
      DO 23 J=1,NE
         IF ( NOPFI1 .NE. 0 ) THEN
            IA = IELE1
            READ (NFMAIL) LE,(M(IA+I),I=1,LE)
         END IF
         NTYE   = M(IA+2)
         NFRON  = M(IA+3)
         NTALIR = M(IA+5)
         IA     = IA + NN1
         NNO    = M(IA)
         NNOSUP = MAX(NNO,NNOSUP)
C
C       CONSTRUCTION DE NEMA
C       --------------------
         IF ( NCLRLA .NE. 0 ) THEN
            DO 20 I=1,NCLRL
               IAAA = IANOMA - 1 + I
               IF ( M(IAAA) .EQ. 0 ) GO TO 20
               IALOC = IANEMA + I - 1
               DO 19 JJ=1,NNO
                  IF ( M(IAAA) .NE. M(IA+JJ) ) GO TO 19
                  M(IALOC) = M(IALOC) + 1
   19          CONTINUE
   20       CONTINUE
         END IF
C
C       RECHERCHE DU PLUS PETIT NOEUD DE L ELEMENT
C       ------------------------------------------
         NMIN = NOE1
         DO 21 JJ=1,NNO
            NMIN = MIN(NMIN,M(IA+JJ))
   21    CONTINUE
C
C       CALCUL DU MUA4
C       --------------
         DO 22 JJ=1,NNO
            NONO = M(IA+JJ)
            MUA4(NONO+1) = MAX(MUA4(NONO+1),NONO-NMIN)
   22    CONTINUE
         IA = IA + NNO
C
C       RECHERCHE DU DEBUT DE L ELEMENT SUIVANT
C       ---------------------------------------
         CALL AELESU(M,NCONOP,NTYE,NTALIR,IAMAII,IAMAIJ,IA,NFRON)
   23 CONTINUE
      NNOMAX = NNOSUP
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PAS DE RL A TRAITER  ALLER A LA FORMATION DU POINTEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IF ( NCLRL .EQ. 0 ) GO TO 81
      IF ( NCLRLA .EQ. 0 ) GO TO 80
C  *******************************************************************
C  ADRESSAGE DU TABLEAU NUEL QUI CONTIENT SEQUENTIELLEMENT LES
C  NUMEROS DES TRIANGLES ASSOCIES A CHAQUE NOMA(I) NON NUL
C  POUR CHAQUE NOMA LA LONGUEUR EST FIXEE A LMAX
C  *******************************************************************
      LMAX = 0
      DO 24 I=1,NCLRL
         IALOC = IANEMA - 1 + I
         LMAX = MAX(LMAX,M(IALOC))
         M(IALOC) = 0
   24 CONTINUE
      LNUEL  = LMAX*NCLRLA
      IANUEL = 0
      CALL READRE(1,'NUEL',IANUEL,LNUEL,M,NRET)
      DO 25 I=1,LNUEL
         M(IANUEL-1+I) = 0
   25 CONTINUE
C    MISE EN POSITION DU FICHIER NFMAIL
      IF ( NOPFI1 .EQ. 1 ) THEN
        NIMAIL = M(IAMAI0 +29)
        CALL SAUCSD(M,'MAIL',NIMAIL,NZMAIL,67,NCSDE,IACSDE)
        CALL SDREST(M,'MAIL',NIMAIL,NFMAIL,NZMAIL,67,NCSDE,IACSDE)
      ENDIF
C
C  BOUCLE SUR LES ELEMENTS; DETERMINATION DES ELEMENTS CONTENANT
C  NOMA(I)
C  -------------------------------------------------------------
      IA     = IELE1
      DO 28 J=1,NE
         IF ( NOPFI1 .EQ. 0 ) GO TO 26
         IA = IELE1
         READ (NFMAIL) LE,(M(IA+J),I=1,LE)
   26    NTYE   = M(IA+2)
         NFRON  = M(IA+3)
         NTALIR = M(IA+5)
         IA     = IA + NN1
         NNO    = M(IA)
C      IRL RANG DE LA RL DANS LES RL A TRAITER
C      IRLA RANG DE LA RL DANS BDCL5 ET BDCL6
         DO 27 JJ=1,NNO
            IRL = 0
            DO 27 IRLA=1,NCLRL
               IAAA = IANOMA + IRLA - 1
               IF ( M(IAAA) .EQ. 0 ) GO TO 27
               IRL  = IRL + 1
               IF ( M(IAAA) .NE. M(IA+JJ) ) GO TO 27
               IBB  = IANEMA + IRLA - 1
               M(IANUEL+(IRL-1)*LMAX+M(IBB)) = J
               M(IBB) = M(IBB) + 1
   27    CONTINUE
         IA = IA + NNO
         CALL AELESU(M,NCONOP,NTYE,NTALIR,IAMAII,IAMAIJ,IA,NFRON)
   28 CONTINUE
C  ********************************************************************
C  CONSTRUCTION DE TABLEAU NVOI DES VOISINS DES NOMA(I) ET DE SON
C  POINTEUR NP
C  ********************************************************************
C  ESTIMATION DES LONGUEURS
      LNP  = MAX(20,NCLRL*NNOSUP)
      IANP = 0
      CALL READRE(1,'NP  ',IANP,LNP,M,NRET)
      LNVOI  = MAX(50,LMAX*NCLRL*NNOSUP)
      IANVOI = 0
      CALL READRE(1,'NVOI',IANVOI,LNVOI,M,NRET)
      INCREV = LNVOI / LMAX
      INCREP = LNP
C     ********************************************************
C           TRAITEMENTS DES CONDITIONS LINEAIRES
C     ********************************************************
      M(IANP)   = 0
      M(IANVOI) = 0
C
C      NB DE MOTS STOCKES DANS NP: IPSTO
C      NB DE MOTS STOCKES DANS NVOI: IVSTO
C
      IPSTO  = 1
      IVSTO  = 1
      ISLSUP = 0
      IRL    = 0
      DO 36 IRLA=1,NCLRL
         NOMAX=M(IANOMA-1+IRLA)
         IF(NOMAX.EQ.0)GO TO 36
         IRL=IRL+1
         NEDEB=1
         IA=IELE1
         IF(NOPFI1.EQ.1) THEN
            NIMAIL = M(IAMAI0 +29)
            CALL SAUCSD(M,'MAIL',NIMAIL,NZMAIL,67,NCSDE,IACSDE)
            CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,NCSDE,IACSDE)
         ENDIF
         JFIN=M(IANEMA+IRLA-1)
         IALOC=IANUEL+LMAX*(IRL-1)
         ISTOL=0
         DO 35 J=1,JFIN
            NEACT=M(IALOC+J-1)
            IF(NEACT.EQ.NEDEB)GO TO 32
            NEACT1=NEACT-1
            IF(NOPFI1.EQ.0)GO TO 30
            DO 29 K=NEDEB,NEACT1
   29          READ(NFMAIL)
            GO TO 32
   30       DO 31 K=NEDEB,NEACT1
            NTYE=M(IA+2)
            NFRON=M(IA+3)
            NTALIR=M(IA+5)
            IA=IA+NN1
            NNO=M(IA)
            IA=IA+NNO
   31       CALL AELESU(M,NCONOP,NTYE,NTALIR,IAMAII,IAMAIJ,IA,
     +                  NFRON)
C
C         ON TRAVAILLE SUR L ELEMENT INTERESSANT
C         --------------------------------------
   32       IF ( NOPFI1 .NE. 0 ) THEN
               IA=IELE1
               READ(NFMAIL)LE,(M(IA+JJ),JJ=1,LE)
            END IF
            NTYE=M(IA+2)
            NFRON=M(IA+3)
            NTALIR=M(IA+5)
            IA=IA+NN1
            NNO=M(IA)
            DO 34 IN=1,NNO
               NNLOC=M(IA+IN)
               IF(NNLOC.EQ.NOMAX)GO TO 34
               ISTOL1=ISTOL+1
               DO 33 II=1,ISTOL1
                  IF(NNLOC.EQ.M(IANVOI+IVSTO-ISTOL+II-2))GO TO 34
   33          CONTINUE
               M(IANVOI+IVSTO)=NNLOC
               IVSTO=IVSTO+1
               ISTOL=ISTOL+1
   34       CONTINUE
            IA=IA+NNO
            CALL AELESU(M,NCONOP,NTYE,NTALIR,IAMAII,IAMAIJ,IA,
     +                  NFRON)
            NEDEB=NEACT+1
   35    CONTINUE
         ISLSUP = MAX(ISTOL,ISLSUP)
C
C       FIN DES RANGEMENTS DES VOISINS POUR UN NOMA(I) NON NUL
C       ------------------------------------------------------
         M(IANVOI+IVSTO)=0
         M(IANP+IPSTO)=IVSTO
         IVSTO=IVSTO+1
         IPSTO=IPSTO+1
   36 CONTINUE
C       *****************************************************
C        PRISE EN COMPTE DES CONDITIONS AUX LIMITES EN  R.L.
C       *****************************************************
C       MISE EN POSITION DU FICHIER EVENTUEL NFBDCL
      CALL TUER('NUEL',M)
      CALL TUER('NEMA',M)
      IF ( NOPFI .EQ .0 ) GO TO 38
      REWIND NFBDCL
      NLEC=M(IABDC0+31)+2+M(IABDC2+1)
      DO 37 I=1,NLEC
         READ(NFBDCL)
   37 CONTINUE
C
C   ADRESSAGE D UN TABLEAU TAB AUXILIAIRE
C   LONGUEUR MAJOREE PAR SUP DU NB DE TREMES D UNE RL + SUP DU NB
C   DE VOISINS  D UN NOMAX
C
   38 LTABB=NTRSUP+ISLSUP
      IATABB=0
      CALL READRE(1,'TAB$',IATABB,LTABB,M,NRET)
      IA5=IABDC5
      IA6=IABDC6
C          **********************************************
C               BOUCLE SUR LES RELATIONS LINEAIRES
C          **********************************************
      IRL=0
      DO 79 IRLA=1,NCLRL
         IRLA1=IRLA+1
         NOMAX=M(IANOMA+IRLA-1)
         IF(NOPFI.EQ.1)READ(NFBDCL)LE,L5,(M(IABDC5-1+J),J=1,L5),
     +                 L6,(M(IABDC6-1+J),J=1,L6)
         NTRL=M(IA5)
         IF(NOMAX.EQ.0 ) GO TO 78
         IRL=IRL+1
         NIINF=NOMAX
C
C      RECHERCHE DU PLUS PETIT NOEUD DE LA RL=NIINF
C
         DO 39 NIRL=1,NTRL
            NIINF = MIN(NIINF,M(IA5-1+2*NIRL))
   39    CONTINUE
         IVINF=NOMAX
C
C      RECHERCHE DU PLUS PETIT DES VOISINS DE NOMAX=IVINF
C
         IALOC=IANP+IRL
   40    IDEB=M(IALOC-1)+IANVOI+1
         IFIN=M(IALOC)+IANVOI-1
         DO 41 KK=IDEB,IFIN
            IVINF = MIN(IVINF,M(KK))
   41    CONTINUE
         NADR=M(IFIN+1)
         IF(NADR.EQ.0)GO TO 42
         IALOC=IANP-1+NADR
         GO TO 40
C
C      IPTAB: POINTEUR,NB DE MOTS RANGES DANS TAB$
C
   42    IPTAB=0
C      --------------------------------------------------------
C          BOUCLE SUR LES IVMAX: VOISINS ACTUELS DE NOMAX
C      --------------------------------------------------------
C       RECHERCHE DU PREMIER VOISIN DE NOMAX
         IALOC=IANP+IRL
   43    IDEB=M(IALOC-1)+IANVOI+1
         IFIN=M(IALOC)+IANVOI-1
C
C       BOUCLE SUR LES VOISINS DE IDEB A IFIN
C
         DO 51 KK=IDEB,IFIN
            MKK=M(KK)
C
C          MODIFICATION DU TABLEAU MUA4
C
            MUA4(MKK+1)=MAX0(MUA4(MKK+1),MKK-NIINF)
C
C   SI ON EST SUR LA DERNIERE RL ON A TERMINE,SINON ON CHERCHE
C   SI MKK EST UN NOMA(I) POUR L UNE DES RL SUIVANTES
C
            IF(IRL.EQ.NCLRLA)GO TO 51
            IRL1=IRL
            DO 44 I=IRLA1,NCLRL
               IF(M(IANOMA+I-1).EQ.0)GO TO 44
               IRL1=IRL1+1
               IF(MKK.EQ.M(IANOMA+I-1) ) GO TO 45
   44       CONTINUE
            GO TO 51
   45       CONTINUE
C
C   MKK=NOMAX(I) DONC NOMAX EST UN VOISIN DE MKK. POUR LES AUTRES
C   TERMES DE LA RL ON CHERCHE SI ILS SONT VOISINS DE MKK SINON
C   ON LES AJOUTE(DE MEME ON PASSE SI MKK=MIRL1)
C
            DO 50 NIRL1=1,NTRL
               IALOC1=IANP+IRL1
               MIRL1=M(IA5-1+2*NIRL1)
               IF(NOMAX.EQ.MIRL1.OR.MKK.EQ.MIRL1)GO TO 50
C
C   SI PLUSIEURS DDL SONT LIES AU MEME NOEUD LES MIRL1 PEUVENT
C   NE PAS ETRE DISTINCTS. ON COMMENCE PAR TESTER SI MIRL1 A DEJA
C   ETE REPERE COMME UN NOUVEAU VOISIN DE MKK
C
               IF(IPTAB.EQ.0)GO TO 47
               DO 46 IT=1,IPTAB
                  IF(MIRL1.EQ.M(IATABB+IT-1))GO TO 50
   46          CONTINUE
   47          IDEB1=M(IALOC1-1)+IANVOI+1
               IFIN1=M(IALOC1)+IANVOI-1
               DO 48 JJ=IDEB1,IFIN1
                  IF(MIRL1.EQ.M(JJ)) GO TO 50
   48          CONTINUE
               NADR1=M(IFIN1+1)
               IF(NADR1.EQ.0 ) GO TO 49
               IALOC1=IANP-1+NADR1
               GO TO 47
C
C   MIRL1 EST UN NOUVEAU VOISIN. ON LE RANGE DANS TAB$ ET ON REPERE
C   LA FIN DES VOISINS ACTUELS DE MKK=IDER
C
   49          IDER=IFIN1+1
               M(IATABB+IPTAB)=MIRL1
               IPTAB=IPTAB+1
   50       CONTINUE
            IF(IPTAB.EQ.0)GO TO 51
            IF ( LNP .LE. IPSTO+1 ) THEN
               LNP=LNP+INCREP
               CALL DILATE('NP  ',IANP,LNP,M)
            END IF
            IF ( LNVOI .LE. IVSTO+IPTAB+1 ) THEN
               LNVOI=LNVOI+MAX0(IPTAB,INCREV)
               CALL DILATE('NVOI',IANVOI,LNVOI,M)
            END IF
            CALL TRTATA(M(IATABB),M(IANVOI+IVSTO),IPTAB)
            IVSTO=IVSTO+IPTAB
            IPTAB=0
            M(IDER)=IPSTO+1
            M(IANVOI+IVSTO)=0
            M(IANP+IPSTO)=IVSTO
            IVSTO=IVSTO+1
            IPSTO=IPSTO+1
   51    CONTINUE
         NADR=M(IFIN+1)
         IF ( NADR .EQ. 0 ) GO TO 52
         IALOC=IANP-1+NADR
         GO TO 43
   52 CONTINUE
C     ------------------------------------------------------
C        BOUCLE SUR LES NOEUDS DE LA RELATION LINEAIRE
C     ------------------------------------------------------
      IVINF = MIN(NIINF,IVINF)
      DO 69 NIRL=1,NTRL
         MIRL=M(IA5-1+2*NIRL)
C
C   MODIFICATION DE MUA4
C
         MUA4(MIRL+1)=MAX0(MUA4(MIRL+1),MIRL-IVINF)
C
C   TEST SI ON EST A LA DERNIERE RELATION LINEAIRE ON PASSE
C
         IF(IRL.EQ.NCLRLA)GO TO 69
C
C   ON CHERCHE SI MIRL EST UN NOMAX DES RL SUIVANTES
C
         IRL1=IRL
         DO 53 I=IRLA1,NCLRL
            IF(M(IANOMA+I-1).EQ.0 ) GO TO 53
            IRL1=IRL1+1
            IF(MIRL.EQ.M(IANOMA+I-1) ) GO TO 54
   53    CONTINUE
         GO TO 69
   54    CONTINUE
C
C   MIRL EST UN NOMA(I); ON CHERCHE SI LES AUTRES NOEUDS DE LA RL
C   SONT DANS TAB$
C   SI NON  ON CHERCHE S ILS SONT VOISINS DE MIRL
C   SI NON  ON LES RANGE DANS TAB$
C
         DO 60 NIRL1=1,NTRL
            MIRL1=M(IA5-1+2*NIRL1)
            IF(MIRL1.EQ.MIRL ) GO TO 60
            IF(IPTAB.EQ.0 ) GO TO 56
            DO 55 IT=1,IPTAB
               IF(MIRL1.EQ.M(IATABB-1+IT) ) GO TO 60
   55       CONTINUE
   56       CONTINUE
            IALOC=IANP+IRL1
   57       IDEB=M(IALOC-1)+IANVOI+1
            IFIN=M(IALOC)+IANVOI-1
            DO 58 JJ=IDEB,IFIN
               IF(MIRL1.EQ.M(JJ) ) GO TO 60
   58       CONTINUE
            NADR=M(IFIN+1)
            IF(NADR.EQ.0)GO TO 59
            IALOC=IANP-1+NADR
            GO TO 57
C
C   MIRL1 EST UN NOUVEAU VOISIN DE MIRL
C
   59       IDER=IFIN+1
            M(IATABB+IPTAB)=MIRL1
            IPTAB=IPTAB+1
   60    CONTINUE
C
C ICI TAB$ CONTIENT LES NOUVEAUX VOISINS DE MIRL DUS A LA RL
C  SI NON POUR CHAQUE IVMAX ON CHERCHE SI IL EST DEJA RECONNU
C  COMME VOISIN
C
         IALOC=IANP+IRL
   61    IDEB=M(IALOC-1)+IANVOI+1
         IFIN=M(IALOC)+IANVOI-1
         DO 67 KK=IDEB,IFIN
            MKK=M(KK)
            IF(MKK.EQ.MIRL ) GO TO 67
            IF(IPTAB.EQ.0 ) GO TO 63
            DO 62 IT=1,IPTAB
               IF(MKK.EQ.M(IATABB-1+IT) ) GO TO 67
   62       CONTINUE
   63       IALOC1=IANP+IRL1
   64       IDEB1=M(IALOC1-1)+IANVOI+1
            IFIN1=M(IALOC1)+IANVOI-1
            DO 65 JJ=IDEB1,IFIN1
               IF(MKK.EQ.M(JJ))GO TO 67
   65       CONTINUE
            NADR1=M(IFIN1+1)
            IF(NADR1.EQ.0 ) GO TO 66
            IALOC1=IANP-1+NADR1
            GO TO 64
   66       IDER=IFIN1+1
C
C   MKK EST UN NOUVEAU VOISIN DE MIRL
C
            M(IATABB+IPTAB)=MKK
            IPTAB=IPTAB+1
   67       CONTINUE
            NADR=M(IFIN+1)
            IF(NADR.EQ.0 ) GO TO 68
            IALOC=IANP-1+NADR
            GO TO 61
   68       IF(IPTAB.EQ.0)GO TO 69
            IF ( LNP .LE. IPSTO+1 ) THEN
               LNP=LNP+INCREP
               CALL DILATE('NP  ',IANP,LNP,M)
            END IF
            IF ( LNVOI .LE. IVSTO+IPTAB+1 ) THEN
               LNVOI=LNVOI + MAX(IPTAB,INCREV)
               CALL DILATE('NVOI',IANVOI,LNVOI,M)
            END IF
            CALL TRTATA(M(IATABB),M(IANVOI+IVSTO),IPTAB)
            IVSTO=IVSTO+IPTAB
            IPTAB=0
            M(IDER)=IPSTO+1
            M(IANVOI+IVSTO)=0
            M(IANP+IPSTO)=IVSTO
            IVSTO=IVSTO+1
            IPSTO=IPSTO+1
   69    CONTINUE
C       ACTUALISATION EVENTUELLE DES VOISINS DE NOMAX
C       SI ON EST SUR LA DERNIERE RL RIEN A FAIRE
         IF(IRL.EQ.NCLRLA ) GO TO 78
         DO 70 I=IRLA1,NCLRL
            IF(NOMAX.EQ.M(IANOMA-1+I))GO TO 71
   70    CONTINUE
C   LE NOMAX ACTUEL NE SERT PAS DANS LES AUTRES RL DONC RIEN A FAIRE
         GO TO 78
C   BOUCLE SUR LES NOEUDS DE LA RL
   71    DO 77 NIRL=1,NTRL
C   NO DU NIRL-IEME NOEUD DE LA RL
            MIRL=M(IA5-1+2*NIRL)
            IF(IPTAB.EQ.0 ) GO TO 73
            DO 72 IT=1,IPTAB
               IF(MIRL.EQ.M(IATABB-1+IT))GO TO 77
   72       CONTINUE
   73       IALOC=IANP+IRL
   74       IDEB=M(IALOC-1)+IANVOI+1
            IFIN=M(IALOC)+IANVOI-1
            DO 75 KK=IDEB,IFIN
               IF(MIRL.EQ.M(KK))GO TO 77
   75       CONTINUE
            NADR=M(IFIN+1)
            IF(NADR.EQ.0)GO TO 76
            IALOC=IANP-1+NADR
            GO TO 74
   76       IDER=IFIN+1
C   MIRL EST UN NOUVEAU VOISIN DE NOMAX,ON LE RANGE DANS TAB$
            M(IATABB+IPTAB)=MIRL
            IPTAB=IPTAB+1
   77       CONTINUE
            IF(IPTAB.EQ.0)GO TO 78
            IF ( LNP .LE. IPSTO+1 ) THEN
               LNP=LNP+INCREP
               CALL DILATE('NP  ',IANP,LNP,M)
            END IF
            IF ( LNVOI .LE. IVSTO+IPTAB+1 ) THEN
               LNVOI=LNVOI + MAX(IPTAB,INCREV)
               CALL DILATE('NVOI',IANVOI,LNVOI,M)
            END IF
            CALL TRTATA(M(IATABB),M(IANVOI+IVSTO),IPTAB)
            IVSTO=IVSTO+IPTAB
C            IPTAB=0      OPTIM
            M(IDER)=IPSTO+1
            M(IANVOI+IVSTO)=0
            M(IANP+IPSTO)=IVSTO
            IVSTO=IVSTO+1
            IPSTO=IPSTO+1
   78       IF ( NOPFI .EQ. 1 ) GO TO 79
            IA5=IA5+1+2*NTRL
C            IA6=IA6+(NTRL+1)*NBREMO     OPTIM
   79 CONTINUE
C
      CALL TUER('TAB$',M)
      CALL TUER('NP  ',M)
      CALL TUER('NVOI',M)
   80 IF(NCLRLA.NE.0 ) CALL TUER('NOMA',M)
C                     **********************************
C                         FORMATION DU POINTEUR MUDL
C                     **********************************
   81 LBDP=0
      LBDPDL=0
      MUDL(1)=0
      IDL=1
      DO 86 J=2,NOE1
         N=MUA4(J)
         LBDP=MAX0(LBDP,N)
         JL=NDL(J)-NDL(J-1)
         IH=NDL(J-1)-NDL(J-1-N)
         LBDPDL=MAX0(IH+JL,LBDPDL)
         IF(NCODST) 84,82,82
   82    DO 83 I=1,JL
            IDL=IDL+1
            MUDL(IDL)=MUDL(IDL-1)+IH+I
   83    CONTINUE
         GOTO 86
   84    DO 85 I=1,JL
            IDL=IDL+1
            MUDL(IDL)=MUDL(IDL-1)+(IH+I)*2-1
   85    CONTINUE
   86 CONTINUE
      LBDP=LBDP+1
      RETURN
C
   87 WRITE (IMPRIM,1003) NFBDCL
      CALL ARRET(1003) 
C
C     NCODST=0 LA MATRICE EST DIAGONALE
C     ---------------------------------
   88 LBDP=1
      LBDPDL=1
      MUDL(1)=0
      MUDL(2)=NTDL
      RETURN
C
C     MATRICE DIAG EN ENTREE,NCLRLA NON NUL => MATRICE SYMETRIQUE
C     -----------------------------------------------------------
   89 NCODST=1
C
C CONSTRUCTION DE MUA4 POUR UNE MATRICE DIAGONALE EN ENTREE
C
      NOE1=NOE+1
      DO 90 I=1,NOE1
         MUA4(I)=0
   90 CONTINUE
      IF(NCLRLA.EQ.0) GO TO 81
      LNP=MAX(20,3*NCLRLA)
      IANP=0
      CALL READRE(1,'NP  ',IANP,LNP,M,NRET)
      INCREP=LNP
      LNVOI=MAX(50,NTRSUP*NCLRLA)
      IANVOI=0
      CALL READRE(1,'NVOI',IANVOI,LNVOI,M,NRET)
      INCREV=MAX(50,NCLRL)
      IVSTO=2*NCLRLA+1
      IPSTO=NCLRLA+1
      M(IANP)=0
      M(IANVOI)=0
      DO 91 I=1,NCLRLA
         J=2*I
         M(IANP+I)=J
   91 CONTINUE
      IRLA=0
      DO 92 I=1,NCLRL
         NOMAXI=M(IANOMA-1+I)
         IF(NOMAXI.EQ.0)GO TO 92
         IRLA=IRLA+1
         IRR=2*IRLA
         M(IANVOI+IRR-1)=NOMAXI
         M(IANVOI+IRR)=0
   92 CONTINUE
      ISLSUP=0
      GO TO 38
C
C1000 FORMAT(/' %% ERROR PREPA1 : OPTION D.S. MAIL ON FILE ',           #GB
C    +        'AND NFMAIL = 0'/)                                        #GB
C1001 FORMAT(/' %% ERROR PREPA1 : MATRIX TYPE :',I6,/,                  #GB
C    +        '                   B.C TYPE    :',I6,/,                  #GB
C    +        ' THESE 2 VALUES MUST BE IDENTICAL')                      #GB
C1002 FORMAT(/' %% ERROR PREPA1 : TYPE OF PRESCRIBED VALUES OF',        #GB
C    +        ' D.O.F. :',I6,/,' IN STEAD OF 2,5,6 OR 7')               #GB
C1003 FORMAT(/' %% ERROR PREPA1 : THE D.S. IS IN CENTRAL MEMORY',       #GB
C    +        ' NFBDCL=',I6,/,                                          #GB
C    +        'CONTRARY TO OPTION 1 WHICH SUPPOSES A FILE'/)            #GB
C1004 FORMAT(/,' %% WARNING PREPA1 : THE CASE 2 NODES ASSOCIATED WITH', #GB
C    +' THE SAME D.O.F. AND SERVING AS PIVOT IN TWO LINEAR RELATIONS ', #GB
C    +/,' HAS NOT BEEN FORSEEN, GOOD LUCK ',/)                          #GB
C1007 FORMAT(/' %% ERROR PREPA1 : THE LINEAR RELATION ',I6,             #GB
C    +' EIS A SIMPLE CONSTRAINT',/,' RECONSTRUCT THE D.S. BDCL')        #GB
C1008 FORMAT(/' %% ERROR PREPA1 : IN THE LINEAR RELATION ',I6,/,        #GB
C    +' THE TERMS',I6,' AND ',I6,' CORRESPOND TO THE SAME D.O.F.',      #GB
C    +/,' RECONSTRUCT THE D.S. BDCL')                                   #GB
C1009 FORMAT(/' %% ERROR PREPA1 : LINEAR RELATION NUMBER ',I2,          #GB
C    +       ' , ITS COEFFICIENT ',I2/'    WAS PIVOT OF ',              #GB
C    +       'RELATION ',I2,'. REOER YOUR LINEAR RELATIONS!')           #GB
                                                                        #F
 1000 FORMAT(/' %% ERREUR PREPA1 : OPTION S.D MAIL SUR FICHIER ',       #F
     +        'ET NFMAIL = 0'/)                                         #F
 1001 FORMAT(/' %% ERREUR PREPA1 : TYPE DE LA MATRICE :',I6,/,          #F
     +        '                    TYPE DES C.L.      :',I6,/,          #F
     +        ' CES 2 VALEURS DOIVENT ETRE IDENTIQUES')                 #F
 1002 FORMAT(/' %% ERREUR PREPA1 : TYPE DES VALEURS DE BLOCAGE DES',    #F
     +        ' D.L. :',I6,/,' AU LIEU DE 2,5,6 OU 7')                  #F
 1003 FORMAT(/' %% ERREUR PREPA1 : LA S.D EST EN MEMOIRE CENTRALE',     #F
     +        ' NFBDCL=',I6,/,                                          #F
     +        'CONTRAIREMENT A L OPTION 1 QUI IMPOSE UN FICHIER'/)      #F
 1004 FORMAT(/,' %% WARNING PREPA1 : LE CAS 2 NOEUDS ASSOCIES AU MEME', #F
     +' DEGRE DE LIBERTE ET SERVANT DE PIVOT DANS DEUX RELATIONS ',     #F
     +'LINEAIRES',/,' N EST PAS PREVU,BON COURAGE ',/)                  #F
 1007 FORMAT(/' %% ERREUR PREPA1 : LA RELATION LINEAIRE ',I6,           #F
     +' EST UN BLOCAGE SIMPLE',/,' RECONSTRUIRE LA SD BDCL')            #F
 1008 FORMAT(/' %% ERREUR PREPA1 : DANS LA RELATION LINEAIRE ',I6,/,    #F
     +' LES TERMES',I6,'  ET ',I6,' CORRESPONDENT AU MEME DEGRE DE',    #F
     +' LIBERTE',/,' RECONSTRUIRE LA SD BDCL')                          #F
 1009 FORMAT(/' %% ERREUR PREPA1 : RELATION LINEAIRE NUMERO ',I2,       #F
     +       ' , SON COEFFICIENT ',I2/'    ETAIT PIVOT DE ',            #F
     +       'LA RELATION ',I2,'. REORDONNER VOS RELATIONS LINEAIRES!') #F
C
      END
