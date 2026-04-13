      SUBROUTINE STRES1(M,XM,ISTRES,LINDIC,INDIC,NNOMAX,NFBE,IABELA,
     +                  IACBE,NDLEL,NOPTIO,NFBT,IABTHE,IACBT,NDLTH,
     +                  NTYTAE,NONEU,TAE6E,NOT,NTACE,NFTAE,NFMAIL,
     +                  TAE6S,NFTAES,NMETAE,LMAX,LTAE6,NINDI)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SOUS-PROGRAMME  STRES1
C                  ----------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREATION D'UNE S.D TAE QUI CONTIENT LES CONTRAINTES CALCULEES
C  ----  POUR TOUS LES ELEMENTS DU MAILLAGE
C  LES PARAMETRES :
C  ---------------
C     REMARQUE  : POUR LES PARAMETRES DEDOUBLES ( EX NFBE,NFBT ...)
C                 LE SECOND NE SERT QU EN TRAITEMENT THERMOELASTIQUE
C     M,XM   : SUPER TABLEAU DE TRAVAIL
C     ISTRES : NUMERO D'OPTION DANS LE CALCUL DES CONTRAINTES
C          1 :TOUS LES ELEMENTS
C          2 :ELEMENTS DONT LE NUMERO EST COMPRIS ENTRE N1=INDIC(1) ET
C             N2=INDIC(2)
C          3 :CALCUL POUR LINDIC ELEMENTS DONT LA LISTE SUIT DANS INDIC
C          4 :ELEMENTS QUI APPARTIENNENT A  LINDIC SOUS-DOMAINES.
C     LINDIC : LONGUEUR DU TABLEAU INDIC
C     INDIC  : TABLEAU DEPENDANT DU NUMERO D'OPTION
C             .NUMERO DU PREMIER ET DERNIER ELEMENT (ISTRES=2)
C             .LISTE DES ELEMENTS CONCERNES (ISTRES=3)
C             .LISTE DES SOUS-DOMAINES CONCERNES (ISTRES=4)
C     NDSM   : NOMBRE DE CAS DE CHARGE  (DE SECONDS MEMBRES) DE B
C     NFBE   : NUMERO DE SUPPORT DE LA S.D. B ( DEPLACEMENTS )
C     NFBT   :   '     '   '     '   '  '   ' ( TEMPERATURES )
C     NOPTIO : OPTION DE CALCUL
C     IABELA : TABLEAU B4 ( ELASTIQUE SI SEQUENTIEL OU M.C. )
C     IABTHE :    '    '  ( THERMIQUE SI SEQUENTIEL OU M.C. )
C     IACBE  : ADRESSE DE SAUVEGARDE ( ELASTICITE )
C     IACBT  :    '    '      '      ( THERMIQUE  )
C     NDLEL  : VECTEUR DE SAUVEGARDE DU POINTEUR ELASTIQUE
C     NDLTH  :    '     '     '       '    '     THERMIQUE
C     NTYTAE : TYPE DES TABLEAUX DES CONTRAINTES ELEMENTAIRES ET DES
C              CONTRAINTES PAR ELEMENT
C     NONEU  : TABLEAU QUI CONTIENT LES NUMEROS DES NOEUDS DE L'ELEMENT
C               COURANT
C     TAE6E  : TABLEAU DES CONTRAINTES ELEMENTAIRES
C     NOT    : NUMERO DU TABLEAU ASSOCIE AUX CONTRAINTES PARMI LES
C              TABLEAUX ASSOCIES AUX ELEMENTS
C     NTACE  : NOMBRE DE TABLEAUX ASSOCIES AUX ELEMENTS
C     NFTAE  : NUMERO DE SUPPORT DE LA S.D.E TAE
C     NFMAIL : NUMERO DE SUPPORT DE LA S.D MAIL
C     TAE6S  : TABLEAU DES CONTRAINTES ASSOCIEES AUX ELEMENTS
C     NFTAES : NUMERO DE SUPPORT DE LA S.D.S TAE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : MARINA VIDRASCU       ** INRIA **   MARS 1982
C ......................................................................
      CHARACTER*4 CHAR4
      INTEGER TAE6E,TAE6S
      DIMENSION M(*),XM(*),INDIC(*),NONEU(*),TAE6E(*),TAE6S(*),IMPRES(3)
      DIMENSION NDLEL(*),NDLTH(*),IN(4)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFIL(3)
      COMMON/ALMAIL/NEMAIL,NMAIO,IAMAIO,LMAIO,  NMAI1,IAMAI1,LMAI1,
     +                     NMAI2,IAMAI2,LMAI2,  NMAI3,IAMAI3,LMAI3,
     +                     NMAI4,IAMAI4,LMAI4,  NMAI5,IAMAI5,LMAI5,
     +                     NMAI6,IAMAI6,LMAI6,  NMAI7,IAMAI7,LMAI7,
     +                     NMAI8,IAMAI8,LMAI8,  NMAI9,IAMAI9,LMAI9,
     +                     NMAIA,IAMAIA,LMAIA,  NMAIB,IAMAIB,LMAIB,
     +                     NMAIC,IAMAIC,LMAIC,  NMAID,IAMAID,LMAID,
     +                     NMAIE,IAMAIE,LMAIE,  NMAIF,IAMAIF,LMAIF,
     +                     NMAIG,IAMAIG,LMAIG,  NMAIH,IAMAIH,LMAIH,
     +                     NMAII,IAMAII,LMAII,  NMAIJ,IAMAIJ,LMAIJ,
     +                     NMAIK,IAMAIK,LMAIK,  NMAIL,IAMAIL,LMAIL
C
C   ----   INITIALISATIONS   ----
C
      NE    = M(IAMAI3)
      NOPFI = M(IAMAI2+11)
      NCACAR= M(IAMAI2+6)
      NCOPNP= M(IAMAI2+7)
      NMAST = 0
      IAB2  = M(IACBE+8)
      NDSM  = M(IAB2+2)
      NTYBE = M(IAB2)
      IF(NFBE .GE. 0) GO TO 2
      NOAPAE= 1
      NBLOCE= M(IAB2+5)
C
C ----   TABLEAUX DE TRAVAIL   ----
C
      IAMP  = 0
      CALL ADRESS(1,':MP ',IAMP,NNOMAX,M)
      IADLPN= 0
      CALL ADRESS(1,':DLP',IADLPN,NNOMAX+1,M)
C
C ----    ON COMMENCE PAR LE FICHIER THERMIQUE ----
C ----    DECLARATION DE LA MEMOIRE PAGINEE    ----
C
      IF ( NOPTIO .NE. 2  .AND.  NOPTIO .NE. 3 ) GO TO 1
      NOAPAT= 1
      IAB2  = M(IACBT+8)
      NTYBT = M(IAB2)
      NBLOCT= M(IAB2+5)
C       ON FIXE AUTORITAIREMENT NBMAPA
      NBMAPT= 3
      NUMPAT= 3
      CALL OUVDIR(-NFBT,NBPAGT,LPAGET,IPLEC,0,M)
      NB4T   = M(IACBT+13)
      IAB4T  = M(IACBT+14)
      CALL INITMP(M,NUMPAT,NBMAPT,LPAGET,NTYBT,CHAR4(NB4T),IAB4T,IMPRE,
     +            NTH,IANPAT)
C
C ----    LECTURE DE LA PREMIERE PAGE     ----
C
      NP    = 1
      IA    = M(IANPAT+NBMAPT)
      M(IANPAT+2*NBMAPT)= 1
      NEBT  = M(IACBT)
      CALL LECDIR(-NFBT,NEBT+NP,M(IA))
    1 CONTINUE
C  ----   FICHIER ELASTIQUE  ----
      NBMAPE= NBLOCE
      NUMPAE= 2
      CALL OUVDIR(-NFBE,NBPAGE,LPAGEE,IPLEC,0,M)
      NB4E   = M(IACBE+13)
      IAB4E  = M(IACBE+14)
      CALL INITMP(M,NUMPAE,NBMAPE,LPAGEE,NTYBE,CHAR4(NB4E),IAB4E,IMPRE,
     +            NEL,IANPAE)
C
C ----    LECTURE DE LA PREMIERE PAGE     ----
C
      NP    = 1
      IA    = M(IANPAE+NBMAPE)
      M(IANPAE+2*NBMAPE)= 1
      NEBE   = M(IACBE)
      CALL LECDIR(-NFBE,NEBE+NP,M(IA))
C
    2 CONTINUE
C  -------------------------------------------
C
C  ----    BOUCLE SUR LES  ELEMENTS    ------
C
      IA    = IAMAIL-1
      NN1   = 7
      IF(NCACAR .EQ. 0) NN1=6
C
C  ----    BOUCLE DANS MAIL       ----
C
      DO 19 NREL=1,NE
         IF(NOPFI .EQ. 0) GO TO 3
         IA  = IAMAIL-1
         READ(NFMAIL) LE,(M(IA+K),K=1,LE)
    3    CONTINUE
C
C ----     RECUPERER DANS MAIL LE NUMERO DU SOUS-DOMAINE      ----
C
         NDSDE  = M(IA+4)
         NMAE   = M(IA+3)
         NTYE   = M(IA+2)
         NOEL1  = M(IAMAIB+4*NTYE-3)
         NOEL2  = M(IAMAIB+4*NTYE-2)
         NTALIR = M(IA+5)
         NNO    = M(IA+NN1)
         IA     = IA+NNO+NN1
         CALL AELESU(M,NCOPNP,NTYE,NTALIR,IAMAII,IAMAIJ,IA,NMAE)
C
C ----     BOUCLE DANS TAE      ----
C
C ----     LIRE LES NUMEROS DES NOEUDS DE L'ELEMENT     ----
C
         READ(NFTAE) LE,NTYPE,NOEUD,(NONEU(I),I=1,NOEUD)
C
C ----     IDENTIFIER LE TABLEAU DES CONTRAINTES     ----
C
         DO 18 ITAS=1,NTACE
           IF(ITAS .EQ. NOT) GO TO 4
           READ(NFTAE)
           GO TO 18
C
C ----       TABLEAU DES CONTRAINTES      ----
C
    4    CONTINUE
         READ(NFTAE) LE1,(IN(I),I=1,NINDI),
     &               (TAE6E(I),I=1,LE1-NINDI)
C
C ----       CALCUL DE LA TAILLE NECESSAIRE      ----
C
           NOREMO  = TAE6E(1)
           IF(NOREMO .EQ. 1) GO TO 6
    5      WRITE (IMPRIM,100) NOREMO
           STOP
C
    6      CONTINUE
           NTY1    = TAE6E(4)
           NDIM    = TAE6E(5)
           NP      = TAE6E(6)
           CALL TYPMOT(NTY1,NBRE1)
C
           NTY2    = TAE6E(7)
           NC      = TAE6E(8)
           NDLI    = TAE6E(9)
           CALL TYPMOT(NTY2,NBRE2)
C
           IASI2    = TAE6E(2)
           IASI3    = TAE6E(3)
           NMAS1    = IASI3+NBRE2*NC*NP*NDSM
C
C ----        MISE A JOUR DE LA TAILLE MAX NECESSAIRE      ----
C
           NMAST   = MAX0(NMAST,NMAS1)
C
C ----         LA TAILLE ESTIMEE CONVIENT      ----
C
           IF(NMAS1 .LE. LTAE6) GO TO 7
C
C ----         L'ESTIMATION ETAIT INSUFFISANTE      ----
C
           IF(NMAS1 .LE. LMAX) GO TO 7
C
C ----       LA TAILLE DU PLUS GRAND TABLEAU EST INSUFFISANTE     ----
C
           IF(IABS(IMPRE) .GE. 3) WRITE (IMPRIM,200) NREL,NMAS1,LMAX
           NMAS2    = -1
           NMAS1    = 1
           GO TO 9
C
    7      NMAS2    = -NMAS1
    8      CONTINUE
C
C ----         ECRIRE TAE5         ----
C
    9      LE      = 2
           WRITE(NFTAES) LE,NDSDE,NMAS2
           NMETAE  = NMETAE+3
           IF(NMAS2 .EQ. -1) GO TO 17
C
C ----        CALCUL DES CONTRAINTES       ----
C
C  LES DEUX PREMIERES PARTIES DU TABLEAU DES CONTRAINTES
C
           ISIS2   = 10
           ISIS3   = 10+IASI3-IASI2
           TAE6S(1) = -1
           TAE6S(2) = ISIS2
           TAE6S(3) = ISIS3
           TAE6S(4) = NTY1
           TAE6S(5) = NDIM
           TAE6S(6) = NP
           TAE6S(7) = NTY2
           TAE6S(8) = NDSM
           TAE6S(9) = NC
           TAE6S(10)= NOPTIO
C
           L        = NBRE1*NP*NDIM
C
C ----         LA 2-EME PARTIE DE SIGMA EST INCHANGEE       ----
C
           CALL TRTATA(TAE6E(IASI2+1),TAE6S(ISIS2+1),L)
C
C ----         INITIALISATION DE LA TROISIEME PARTIE       ----
C
           GO TO(10,5), NOREMO
   10      CONTINUE
C
           L  = TAE6S(3) +1
           DO 13 INN=L,NMAS1
              TAE6S(INN) = 0
   13      CONTINUE
   14      IF(NFBE) 15,16,16
C
   15      CONTINUE
C
C
C  ----         LA S.D B EST EN ACCES DIRECT         ----
C
C
           NFBD  = -NFBE
           NFBK  = -NFBT
           IAB3E = M(IACBE+11)
           IAB3T = M(IACBT+11)
           CALL STRES3(M,M,NOEUD,NONEU,NC,NDLI,NDSM,NP,M(IAMP),M(IADLPN)
     +                ,NOAPAE,M(IANPAE+2*NBMAPE),LPAGEE,NEL,
     +                 M(IANPAE+NBMAPE),NOPTIO,
     +                 NOAPAT,M(IANPAT+2*NBMAPT),LPAGET,NTH,
     +                 M(IANPAT+NBMAPT),
     +                 NFBD,NEBE,NBLOCE,M(IAB3E),NDLEL,NTYBE,
     +                 NFBK,NEBT,NBLOCT,M(IAB3T),NDLTH,NTYBT,
     +                 NTY2,TAE6E(IASI3+1),TAE6E(IASI3+1),
     +                 TAE6S(ISIS3+1),TAE6S(ISIS3+1))
           GO TO 17
   16      CONTINUE
C
C
C ----         LA S.D B EST EN M.C OU SUR FICHIER SEQUENTIEL      ----
C
C
           CALL STRES2(NOEUD,NONEU,NC,NDLI,NDSM,NP,NTYBE,M(IABELA),
     +            M(IABELA),
     +            NDLEL,M(IABTHE),NDLTH,NOPTIO,NTY2,TAE6E(IASI3+1),
     +            TAE6E(IASI3+1),TAE6S(ISIS3+1),TAE6S(ISIS3+1))
C
   17      CONTINUE
C
C ----     ECRIRE LE TABLEAU TAE6       ----
C
           LE    = NMAS1+1
           NMAS1M =  NMAS1 / 2
           IF(NTY2.EQ.2)NMAS1M = NMAS1
           WRITE (NFTAES) LE,NMAS1M,(TAE6S(I),I=1,NMAS1)
           NMETAE= NMETAE+NMAS1+2
           IF(NMAS2 .EQ. -1) GO TO 18
C
C ----     FAUT-IL IMPRIMER LES CONTRAINTES ?      ----
C
           CALL IMPREC(ISTRES,INDIC,LINDIC,NREL,NDSDE,IMPRES)
           IF(IMPRES(1) .EQ. 0) GO TO 18
           CALL IMPSTR(NDSM,NC,NDIM,TAE6S,TAE6S(ISIS2+1),TAE6S(ISIS3+1),
     +                TAE6S(ISIS2+1),TAE6S(ISIS3+1),NREL,NDSDE,
     +                NOEL1,NOEL2,IMPRES)
   18      CONTINUE
C
   19 CONTINUE
C
C ----   IMPRESSION DE LA TAILLE NECESSAIRE      ----
C
      WRITE (IMPRIM,300) NMAST,LMAX,LTAE6
      LTAE6  = NMAST
C
C 100 FORMAT(1X,132('%')/5X,' CASE NUMBER=',I5,' IS NOT ',              #GB
C    +             'PROCESSED'/1X,132('%'))                             #GB
C 200 FORMAT(5X,'WARNING: THE STRESSES ARE NOT CALCULATED ',            #GB
C    +             'FOR ELEMENT NUMBER:',I6/'THE ARRAY SIZE ',          #GB
C    +             'NECESSARY IS:',I6,' THE AVAILABLE ',                #GB
C    +             'SIZE:',I6/)                                         #GB
C 300 FORMAT(/5X,'REAL SIZE OF THE STRESS ARRAY:',I6/                   #GB
C    +        5X,'STORAGE SIZE IN THE OUTPUT D.S. TAE:',I6/             #GB
C    +        5X,'SIZE OF THE STRESS ARRAY IN THE S.P STRESS:'          #GB
C    +        ,I6/)                                                     #GB
C
  100 FORMAT(1X,132('%')/5X,' LE CAS NOREMO=',I5,' N EST PAS ',         #F
     +             'TRAITE'/1X,132('%'))                                #F
  200 FORMAT(5X,'AVERTISSEMENT:LES CONTRAINTES N ONT PAS ',             #F
     +             'ETE CALCULEES POUR L ELEMENT NO:',I6/'LA TAILLE ',  #F
     +             'NECESSAIRE DU TABLEAU EST:',I6,' LA TAILLE ',       #F
     +             'DISPONIBLE:',I6/)                                   #F
  300 FORMAT(/5X,'TAILLE REELLE DU TABLEAU DES CONTRAINTES:',I6/        #F
     +        5X,'TAILLE STOCKEE DANS LA SDS TAE:',I6/                  #F
     +        5X,'TAILLE DU TABLEAU DES CONTRAINTES DANS LE S.P STRESS:'#F
     +        ,I6/)                                                     #F
C
      END
