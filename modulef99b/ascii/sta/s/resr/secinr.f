      SUBROUTINE SECINR(M,NROOT,NC,NEBER,NCL,N,VTG,TETA,MUA,IAAA,A,
     +                  NCODSA,MUB,IAAB,B,NCODSB,V0,V1,V,W,VV,WW,EIGV,
     +                  ERVL,NITE,NINV,NFBDCL,NFMUA1,NFMUB1,NOV,NZBDCL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NROOT PLUS PETITES VALEURS ET VECTEURS PROPRES DU
C  ---   PROBLEME  (A-L*B) * X =0 .(L VALEUR X VECTEUR PROPRES)
C        A MATRICE DE RAIDEUR  B MATRICE DE MASSE
C        ( APPELLE PAR SECINV )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C M     : SUPER-TABLEAU DE TRAVAIL
C NROOT : NBRE DES PLUS PETITES VALEURS ET VECTEURS PROPRES A CALCULER
C NC    : NBRE MAJORANT DES VALEURS PROPRES >NROOT AFIN DE PRENDRE EN CO
C         SIDERATION LES VALEURS MULTIPLES OU LES CALCULS DES VALEURS SU
C         ERIEURES A CELLES DEMANDEES
C NEBER : 0 PAS D AFFINAGE DE LA BORNE D ERREUR DES VALEURS PROPRES
C         1 SINON
C N     : ORDRE DES MATRICES DE RAIDEUR(A) ET MASSE(B)
C MUA,IAAA,A,NCODSA : POINTEUR  , ADRESSE , MATRICE , CODE ( RAIDEUR )
C MUB,IAAB,B,NCODSB : POINTEUR  , ADRESSE , MATRICE , CODE ( MASSE )
C V0,V,W: TABLEAUX AUXILIAIRES DE TAILLE N*(NBRE DE MOTS D UNE VARIABLE)
C VV    : VV(N,NC) TABLEAU DES VECTEURS PROPRES
C WW    : WW(N,NC) TABLEAU DE B FOIS LES VECTEURS PROPRES
C EIGV  : EIGV(N)  VALEURS PROPRES
C ERVL  : BORNE D ERREUR DES VALEURS PROPRES (+ OU - CETTE VALEUR)
C NITE  : NOMBRE D ITERATIONS TOTALES
C NINV  : NOMBRE D ITERATIONS INVERSES PAR VALEUR PROPRE
C NFMUA1: FICHIER SEQUENTIEL(>0) DE LA S.D. MUA DE A
C NFMUB1: FICHIER SEQUENTIEL(>0) DE LA S.D. MUA DE B
C  PARAMETRE RESULTAT :
C  ------------------
C  NOV  : NOMBRE DE VALEURS PROPRES OUBLIEES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : BROCHARD . PERONNET LAN189 PARIS OCTOBRE  1976-7-8
C  MODIFICATION AOUT 90 +
C  ...................................................................
      DIMENSION M(*),A(*),B(*),MUA(*),MUB(*),V(N),W(N),VV(N,NC),
     +          WW(N,NC),EIGV(NC),ERVL(NC),NITE(NC),NINV(NC),V0(N),
     +          V1(N),NZBDCL(3,0:6)
      DOUBLE PRECISION BETA
      COMMON/SECI00/FAST,SCALE
 100  FORMAT(' %% ERREUR SECINR : RAIDEUR NON INVERSIBLE , FICHIER',I6)
 110  FORMAT(' ITERATION ',I5,' : VALEUR DE RB : ',G15.6)
 120  FORMAT(/' MASSE , FICHIER ',I3,' INVERSIBLE . AMELIORATION DE LA '
     +       ,'VALEUR DE  RB : ',G15.6)
 130  FORMAT(' %% WARNING SECINR : MASSE NON INVERSIBLE , FICHIER',I6)
 140  FORMAT(' NOMBRE DE REAJUSTEMENT DE RB AU DEMARRAGE : ',I6)
 150  FORMAT(' AVANT ITERATION INVERSE , VALEUR : '
     +       ,G15.7,' (',I6,' VALEURS SAUTEES ) ')
 160  FORMAT(' %% ERREUR SECINR : RELANCER EN JOUANT SUR TETA'/
     +       '    PRENDRE UNE VALEUR ENTRE 0. ET ',G15.7)
 170  FORMAT(/' NOMBRE DE CONVERGENCES LENTES DE L ITERATION INVERSE : '
     +      ,I6/)
 180  FORMAT(1X,7I10)
 190  FORMAT(/' RECHERCHE D''UNE BORNE INFERIEURE DE LA PLUS PETITE ',
     +        'VALEUR PROPRE '/)
 200  FORMAT(/' **  SECANTE ABANDONNEE . NOMBRE D ITERATIONS : ',I6,
     +        ' POUR LA VALEUR PROPRE',I6/)
 210  FORMAT(/' VALEUR DE DEPART DE LA SECANTE  (RB) : ',G15.7,
     +       ' ( ',I6,' PIVOTS NEGATIFS ) '/)
 220  FORMAT(' %% ERREUR SECINR : VERIFIEZ LES MATRICES ' )
 230  FORMAT(' LE POLYNOME DEFLATIONNE N A PLUS DE NOEUDS' )
 240  FORMAT(' %% ERREUR SECINR : PLUS DE PLACE POUR LES VECTEURS',
     +       ' PROPRES'/)
 250  FORMAT(' NOMBRE D''ITERATIONS SECANTE POUR CHAQUE VALEUR PROPRE :'
     +      )
 260  FORMAT(' NOMBRE D''ITERATIONS INVERSES POUR CHAQUE VALEUR PROPRE '
     +       ,':')
 270  FORMAT(' ** ITERATION INVERSE ',I6,' MAUVAISE CONVERGENCE ',
     +       ', REPRISE AVEC RC : ',G15.6)
 280  FORMAT(' CALCUL DE LA VALEUR DE DEPART DE LA SECANTE (RB) '/)
 290  FORMAT(/1X,19('*')/' VALEUR PROPRE',I6/1X,19('*')/)
 300  FORMAT(' DEBUT SECANTE  RA RB ETA : ',3(G15.6,1X))
 310  FORMAT('  ITERATION SECANTE',I4,' RC ETA          : ',2(G15.6,1X))
 320  FORMAT('  ITERATION INVERSE',I4,' RT RC RAYLEIGHT : ',3(G15.6,1X))
 330  FORMAT(' %% ERREUR SECINR : ',I6,' ITERATIONS INVERSES.ABANDON ',
     +       ' SANS LA VALEUR ACTUELLE ',G15.2,
     +       ' DE CETTE VALEUR PROPRE',I5/)
 340  FORMAT(' VALEUR PROPRE ',I6,' 1/2 INTERVALLE D ERREUR :',G15.6)
 350  FORMAT(/' ******  VALEUR PROPRE ',I5,' DEFINITIVE : ',G15.6//
     +       ' NOMBRE DE CONVERGENCES LENTES ITERATION INVERSE : ',I5/)
 360  FORMAT(' ** ',I6,' VALEURS PROPRES OUBLIEES AVANT ',G15.6/)
C
      IMPRIM=IINFO('I')
      IMPRE=IINFO('BAVARD')
C
C     SI B EST DEF POS ON POSE ERRBD=.TRUE. ET L ON PEUT ESTIMER PLUS PR
C     MENT LA BORNE INF DU PREMIER NOEUD
C     ----------------------------------
C
      MEMEPR = 1
      IF (NCODSA.NE.NCODSB) MEMEPR = 0
      SCLS   = 1.0E-01
      SCSA   = 1.0E-03
      SCINV  = 1.E-5
      EPS    = 1.E-4
      SCLINV = 1.E-02
      SSDEF  = 1.E-05
      FAST   = 5.0E-05
      FAST1  = 1.E-04
      SCALE  = SQRT(RINFO('GRAND'))
      IITEM  = 10
      NITEM  = 30
      NITIN  = 100
      NINVT  = 7
      NMAXII = 2*NINVT
C
C SCLS SEUIL DE CONV LENTE DE LA SECANTE POUR REAJUSTER ETA
C SCSA SEUIL DE CONV DE L ITERATION SECANTE ET DE LA BORNE INF
C SCINV SEUIL DE CV DE L ITER INV
C EPS SEUIL DE STABILITE DE LA FACTORISATION
C SCLINV SEUIL DE CV LENTE DE L ITER INV
C SSDEF SEUIL DE STABILITE DE LA DEFLATION
C      MAUVAISE CONVERGENCE DE L ITERATION INVERSE
C FAST FACTEUR PAR LEQUEL ON TRANSLATE LEGEREMENT MU POUR PRESERVER LA
C      STABILITE DE LA FACTORISATION
C FAST1 IDEM FAST MAIS POUR LE CALCUL DES BORNES D ERREUR
C SCALE  FACTEUR CONSTANT POUR L EVALUATION DU DETERMINANT
C IITEM NBRE D ITER MAX POUR CALCULER LA DEUXIEME VAL DE DEPART DE LA SE
C NITEM NBRE D ITER MAX POUR CALCULER VAL ET VEC PROPRES
C NITIN NBRE D ITER INVERSE MAX PAR CALCUL DE VALEUR PROPRE
C NINVT NBRE D ITER INVERSE SANS TEST DE CONVERGENCE
C NMAXII NBRE MAX D ITERATIONS INVERSES APRES LESQUELLES LA SECANTE
C        REPART
C ------------------------------------------------------------------
C
      ETA = 2
      NOV = 0
      JR  = 1
      NSK = 0
      NIJ = 0
      NIF = 5
      ISC = 100000
C
C NOV EST LA DIFFERENCE ENTRE LE NBRE DE PIVOTS NEG ET LE NBRE DE VAL.PR
C     DEJA CALCULEES DONC LE NBRE DE VAL PROP SAUTEES
C JR NUMERO DU NOEUD QUE L ON CALCULE
C NSK VAUT 0 SAUF SI L ON A SAUTE PLUSIEURS VAL PROP LORS DE L ITERAT SE
C   OU S IL ON A CONV VERS LE VECT PROP SUIVANT LORS DE L ITERAT INV ALO
C   NSK VAUT 1
C NIF NBRE MAX DE FOIS OU L ON REAJUSTE LA DEUX VAL DE DEPART DE LA SECA
C     NTE AU CAS OU ELLE SE SITUE AU DELA DE LA PREMIERE VAL PROP
C ISC SEUIL DE NON REAJUSTEMENT DU DETERMINANT
C --------------------------------------------
C
      RA     = 0.
      RR     = 0.
      NDSM   = 1
      NROOT1 = NROOT
C
C RA ET RB SONT LES DEUX VAL NECES A LA SECANTE RC LE RESULTAT
C RR SERT A STOCKER RA LORSQUE L ON PASSE D UN NOEUD DEJA CALCULE AU
C    SUIVANT
      DO 1 I=1,NC
         NITE(I) = 0
         NINV(I) = 0
 1    CONTINUE
C
C RECHERCHE DE LA BORNE INFERIEURE DE LA PLUS PETITE VALEUR PROPRE
C ----------------------------------------------------------------
C
      NENTRE = 0
      BACKSPACE NFMUA1
      READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
      CALL CRMC1R(MUA,A,N,EPS,NENTRE,ABS(IMPRE),A,NRETOU)
      IF (NRETOU.EQ.1) THEN
         WRITE (IMPRIM,100) NFMUA1
         STOP
      ENDIF
C
      CALL DETETR(A,MUA,N,NSCH,ISC,DETA)
      FA   = DETA
      FR   = FA
      DETR = DETA
      IF (ABS(IMPRE).GE.3) WRITE (IMPRIM,190)
C
C     PROTECTION APRES PRISE EN COMPTE DES CONDITIONS AUX LIMITES
C     DE  V0=DIAG(A)  V1=DIAG(B)
C     -----------------------------------------------------------
C
      NIVO = 1
      DO 2 I=1,N
         XX = A(MUA(I+1))
         IF (XX.LT.1.E-20) XX = 1.
         V(I) = XX
 2    CONTINUE
      IMPRS = IMPRE
      IMPRE = MAX(ABS(IMPRE)-5,0)
      IF (NCL.GT.0) THEN
         IABCL2 = NZBDCL(2,2)
         IABCL3 = NZBDCL(2,3)
         IABCL4 = NZBDCL(2,4)
         CALL CLBD1R(M,NFBDCL,M(IABCL2),M(IABCL3),M(IABCL4),M,M,V,IMPRE,
     +               IABCL4,VTG,1,NIVO,N,0,NCODSA)
         NCLRL = M(IABCL2+2)
         IF (NCLRL.GT.0) THEN
            NOPFI  = M(IABCL2+3)
            IABCL5 = NZBDCL(2,5)
            IABCL6 = NZBDCL(2,6)
            CALL CLBRLR(M,M(IABCL2),M(IABCL5),M(IABCL6),IABCL6,NCLRL,
     +                NFBDCL,NOPFI,1,N,LBDPDL,IMPRE,NIVO,NCODSA,VTG,M,M,
     +                V,M,M,V,I)
         ENDIF
      ENDIF
      DO 3 I=1,N
         V0(I) = V(I)
 3    CONTINUE
      DO 4 I=1,N
         NN = I
         IF (NCODSB.NE.0) NN = MUB(I+1)
         V(I) = B(NN)
 4    CONTINUE
      IF (NCL.GT.0) THEN
         CALL CLBD1R(M,NFBDCL,M(IABCL2),M(IABCL3),M(IABCL4),M,M,V,IMPRE,
     +               IABCL4,VTG,1,NIVO,N,0,NCODSA)
         IF (NCLRL.GT.0) THEN
            NOPFI = M(IABCL2+3)
            CALL CLBRLR(M,M(IABCL2),M(IABCL5),M(IABCL6),IABCL6,NCLRL,
     +                  NFBDCL,NOPFI,1,N,LBDPDL,IMPRE,NIVO,NCODSA,VTG,M,
     +                  M,V,M,M,V,I)
         ENDIF
      ENDIF
      IMPRE = IMPRS
      DO 5 I=1,N
         V1(I) = V(I)
 5    CONTINUE
C
C     IITE NBRE D ITERATIONS POUR CALCULER LA DEUXIEME VAL DE DEPART DE 
C     SECANTE
C
      IITE = 0
      NENTRE = 1
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,280)
C
C     INITIALISATION DU QUOTIENT DE RAYLEIGH
C     --------------------------------------
C
      RT = 0
      CALL APBEBR(NCODSB,MUB,B,V,NDSM,N,W)
      NIVEAU = 3
 1000 IITE = IITE+1
      CALL DRCR1R(MUA,A,W,N,NDSM,NIVEAU,V)
      RQT = 0.
      DO 6 I=1,N
         RQT = RQT+W(I)*V(I)
 6    CONTINUE
C
C     CALCUL DE (V,BE) E VECTEUR UNITE  V=L(-T)BE
C     CALCUL DE (V,BV)
C
      CALL APBEBR(NCODSB,MUB,B,V,NDSM,N,W)
      RQB = 0.
      DO 7 I=1,N
         RQB = RQB+W(I)*V(I)
 7    CONTINUE
      RQ = RQT/RQB
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,110) IITE,RQ
C
      BS  = SQRT(RQB)
      TOL = ABS(RQ-RT)/RQ
      IF (TOL.GE.SCSA) THEN
C
C        B-NORMALISATION
C
         DO 8 I=1,N
            W(I) = W(I)/BS
 8       CONTINUE
         RT = RQ
         IF (IITE.LT.IITEM) GOTO 1000
C
C        SI AU BOUT DU NBRE D ITERATIONS MAX LE QUOTIENT DE RAYLEIGH NE 
C        PAS STABILISE ON PREND RB  ARBITRAIREMENT
C
         RB = RQ*(1.0-MIN(0.1,TOL))
      ELSE
C
C        B EST-ELLE INVERSIBLE ?
C        -----------------------
C
         BACKSPACE NFMUA1
         READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
         BETA = -RQ
         CALL MUA2PR(N,MEMEPR,1.D00,NCODSA,MUA,A,BETA,NCODSB,MUB,B,MUA,
     +   A)
         CALL CRMC1R(MUB,B,N,EPS,NENTRE,ABS(IMPRE),B,NRETOU)
         IF (NRETOU.NE.0) THEN
C
C     B N EST PAS INVERSIBLE
C
            RB = RQ*(1.-0.01)
            IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,130) NFMUB1
         ELSE
C
C           B EST INVERSIBLE . AMELIORATION DE LA VALEUR DE DEPART RB
C           ----------------------------------------------------------
C
            DO 9 I=1,N
               V(I) = V(I)/BS
 9          CONTINUE
            CALL APBEBR(NCODSA,MUA,A,V,NDSM,N,W)
            CALL DRCR1R(MUB,B,W,N,NDSM,NIVEAU,V)
            ERR = 0
C
C           CALCUL DE (V,B(-1)V)
C
            DO 10 I=1,N
               ERR = ERR+V(I)*W(I)
 10         CONTINUE
            RB = RQ-SQRT(ERR)
            IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,120) NFMUB1,RB
         ENDIF
      ENDIF
C
C     VERIFICATION RB < LAMDA1
C     ------------------------
C     IS COMPTE LE NBRE DE FOIS OU L ON A DU REAJUSTER RB AU DEMARRAGE
C
      IS  = 0
      RQB = 0.
C
      BACKSPACE NFMUB1
      READ (NFMUB1) LE,(M(IAAB-1+I),I=1,LE)
 1010 BACKSPACE NFMUA1
      READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
      BETA = -RB
      CALL MUA2PR(N,MEMEPR,1.D00,NCODSA,MUA,A,BETA,NCODSB,MUB,B,MUA,A)
      CALL CRMC1R(MUA,A,N,EPS,NENTRE,ABS(IMPRE),A,NRETOU)
      IF (NRETOU.NE.0) THEN
         RB = RB*(1.-FAST)
         GOTO 1010
      ENDIF
      CALL DETETR(A,MUA,N,NSCH,ISC,DETB)
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,210) RB,NSCH
      FB = DETB
      IF (NSCH.NE.0) THEN
         IS = IS+1
         IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,140) IS
         IF (IS.GT.NIF) THEN
            WRITE (IMPRIM,220)
            STOP
         ENDIF
C
         RB = RB/(NSCH+1)
         GOTO 1010
      ENDIF
C
C     ITERATION DE LA SECANTE
C     ------------------------
C
 1230 IF (ABS(IMPRE).GE.4 .AND. JR.EQ.1) WRITE (IMPRIM,290) JR
      IF (JR.GT.NROOT .AND. NOV.EQ.0) GOTO 1020
      NJ = 0
      NINVTE = NINVT
      NMAXI  = NMAXII
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,300) RA,RB,ETA
 1040 DIF = FB-FA
      IF (DIF.EQ.0.) THEN
         IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,230)
         GOTO 1020
      ENDIF
      DEL = FB*(RB-RA)/DIF
      RC  = RB-ETA*DEL
      TOL = SCSA*RC
      KK  = 1
      IF (ABS(RC-RB).LE.TOL) GO TO 1030
C
 1050    BACKSPACE NFMUA1
         READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
         BETA = -RC
         CALL MUA2PR(N,MEMEPR,1.D00,NCODSA,MUA,A,BETA,NCODSB,MUB,B,MUA,
     +               A)
         CALL CRMC1R(MUA,A,N,EPS,NENTRE,ABS(IMPRE),A,NRETOU)
         IF (NRETOU.NE.0) THEN
            RC = RC*(1.-FAST)
            GOTO 1030
         ENDIF
         CALL DETETR(A,MUA,N,NSCH,ISC,DETC)
         FC       = DETC
         NITE(JR) = NITE(JR)+1
         KK       = 0
         JR1      = JR-1
         IF (JR1.NE.0) THEN
C
C           DEFLATION DU PROBLEME
C           ---------------------
C
            DO 11 K=1,JR1
               FC = FC/(RC-EIGV(K))
 11         CONTINUE
         ENDIF
C
         IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,310) NITE(JR),RC,ETA
C
C        SI L ON A SAUTE UNE VAL PROP AU MOINS L ITERAT INV COMMENCE
C        NES COMPTE LE NBRE DE VAL PROP INF A RC DEJA CALCULEES
C
         NES = 0
         IF (JR1.NE.0) THEN
            DO 12 I=1,JR1
               IF(EIGV(I).LT.RC) NES = NES+1
 12         CONTINUE
         ENDIF
         NOV = NSCH-NES
         IF (NOV.GT.0) THEN
C
C        SI PLUS DE 3 VALEURS PROPRES SAUTEES RC DEVIENT (RB+RC)/2
C        OU PLUS DE NMAXII ITERATIONS INVERSES SANS CONVERGENCE LENTE
C
            IF (NOV.GT.3) THEN
 1060          RC  = 0.6 * RB + 0.4 * RC
               ETA = ETA*0.5
               GOTO 1050
            ENDIF
            EIGV(JR) = RC
            IF (NOV.GT.1) NSK = 1
            GOTO 1030
         ENDIF
C
C        NSK VAUT 1 SI L ON A SAUTE PLUS D UNE VALEUR PROPRE
C
         RR   = RA
         FR   = FA
         DETR = DETA
         RA   = RB
         FA   = FB
         DETA = DETB
         RB   = RC
         FB   = FC
         DETB = DETC
C
C        CONVERGENCE LENTE DE LA SECANTE ETA=ETA*2
C        -----------------------------------------
C
         TOL = RB*SCLS
         IF (ABS(RA-RB).LT.TOL) ETA = ETA*2
         IF (NITE(JR).LE.NITEM) GOTO 1040
         WRITE (IMPRIM,200) NITE(JR),JR
         GOTO 1020
C
C      ITERATION INVERSE
C      -----------------
C      PREPARATION DE L ITERATION INVERSE
C      ----------------------------------
C      CONTROLE DE STOCKAGE
C
 1030  IF (JR.GT.NC) THEN
         WRITE (IMPRIM,240)
         GOTO 1020
      ENDIF
 1070 IF (KK.NE.0) THEN
C
C     FACTORISATION DE  A - RC * B = L * D * TL
C     -----------------------------------------
C
         BACKSPACE NFMUA1
         READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
         BETA = -RC
         CALL MUA2PR(N,MEMEPR,1.D00,NCODSA,MUA,A,BETA,NCODSB,MUB,B,MUA,
     +               A)
         CALL CRMC1R(MUA,A,N,EPS,NENTRE,ABS(IMPRE),A,NRETOU)
         IF (NRETOU.NE.0) THEN
            RC = RC*(1.-FAST)
            GOTO 1070
         ENDIF
C
C     CALCUL DE NOV NBRE DE VALEURS PROPRES CALCULEES INFERIEURES A RC
C     ----------------------------------------------------------------
C
         CALL DETETR(A,MUA,N,NSCH,ISC,DETC)
         NES = 0
         JR1 = JR-1
         IF (JR1.GT.0) THEN
            DO 13 I=1,JR1
               IF(EIGV(I).LT.RC) NES = NES+1
 13         CONTINUE
         ENDIF
         NOV = NSCH-NES
         IF (NOV.GT.1) NSK = 1
         EIGV(JR) = RC
         KK = 0
      ENDIF
C
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,150) RC,NOV
      IF (NOV.LT.0) THEN
         WRITE (IMPRIM,160) (EIGV(1)-TETA)/2.
         STOP
      ENDIF
      RT = RC
C
C     INITIALISATION DU VECTEUR PROPRE
C     --------------------------------
C
      DO 14 I=1,N
         XX = ABS(V0(I)-RC*V1(I))
         IF (XX.LT.1.E-20) XX = 1.
         V(I) = V1(I)/XX
 14   CONTINUE
      CALL APBEBR(NCODSB,MUB,B,V,NDSM,N,W)
      CALL DRCR1R(MUA,A,W,N,NDSM,NIVEAU,V)
      GOTO 1080
C
C     ITERATION INVERSE PROPREMENT DITE
C     ---------------------------------
C
 1090 NINV(JR) = NINV(JR)+1
      CALL DRCR1R(MUA,A,W,N,NDSM,NIVEAU,V)
C
C     RQ QUOTIENT DE RAYLEIGH
C
      RQT = 0.
      DO 15 I=1,N
         RQT = RQT+W(I)*V(I)
 15   CONTINUE
      CALL APBEBR(NCODSB,MUB,B,V,NDSM,N,W)
      RQB = 0.
      DO 16 I=1,N
         RQB = RQB+W(I)*V(I)
 16   CONTINUE
      RQ  = RQT/RQB
      RTA = RT
      RT  = RC+RQ
C
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,320) NINV(JR),RT,RC,RQ
      TOL = RT*SCINV
      IF (ABS(RT-RTA).LE.TOL) GOTO 1100
C
C     TEST DE CONV LENTE DE L ITERATION INVERSE
C     -----------------------------------------
C
 1080 IF (NINV(JR).GT.NMAXI) THEN
         NMAXI  = NMAXI+NMAXII
         NINVTE = NINV(JR)+NINVT
               RC  = 0.6 * RB + 0.4 * RC
               ETA = ETA*0.5
               GOTO 1050
      ENDIF
      IF (NINV(JR).LT.NINVTE) GOTO 1110
      TOL = RT*SCLINV
      IF (ABS(RT-RTA).LE.TOL) GOTO 1110
C
C     REPRISE DES CONVERGENCES LENTES DE L ITERATION INVERSE
C     ------------------------------------------------------
C
      NJ     = NJ+1
      NMAXI  = NMAXI+NINVT
      NINVTE = NINV(JR)+NINVT
      GOTO (1120,1130,1130,1130,1130,1250),NJ
 1120 IF (JR.NE.1 .AND. NOV.NE.0) THEN
         EI = EIGV(JR-1)
C
C        3 CAS : EI>RC ET RT ,  EI<RC ET RT , RC OU RT<EI< RT OU RC
C        ----------------------------------------------------------
C
         IF (EI.GE.RC .OR. EI.GE.RT) THEN
            IF (EI.LE.RC .OR. EI.LE.RT) THEN
C
C              RC OU RT < EI < RT OU RC
C              ------------------------
C
               IF (2.*ABS(RT-EI).LT.ABS(RC-EI)) GOTO 1140
               IF (RC-RT) 1130,1130,1140
            ENDIF
C
C           EI>RC ET EI>RT
C           --------------
C
            IF (2.*(EI-RT)-(EI-RC)) 1140,1140,1130
         ENDIF
C
 1140    RC = EI*(1.+SIGN(SCLINV,RT-EI))
         GOTO 1160
      ENDIF
 1130 RC1 = RT*(1.-SCLINV)
 1170 IF (ABS(RC1-RC).LE.RC*SCLINV) THEN
         RC1 = RC1*(1.-SCLINV)
         GOTO 1170
      ENDIF
      RC = RC1
 1160 BACKSPACE NFMUA1
      READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
      BETA = -RC
      CALL MUA2PR(N,MEMEPR,1.D00,NCODSA,MUA,A,BETA,NCODSB,MUB,B,MUA,A)
      CALL CRMC1R(MUA,A,N,EPS,NENTRE,ABS(IMPRE),A,NRETOU)
      IF (NRETOU.NE.0) THEN
         RC = RC*(1.-FAST)
         GOTO 1160
      ENDIF
      CALL DETETR(A,MUA,N,NSCH,ISC,DETC)
      NES = 0
      JR1 = JR-1
      IF (JR1.NE.0) THEN
         DO 17 I=1,JR1
            IF(EIGV(I).LT.RC) NES = NES+1
 17      CONTINUE
      ENDIF
      NOV = NSCH-NES
      IF (NOV.GT.1) NSK = 1
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,270) NINV(JR),RC
C     NIJ = NBRE DE CONVERGENCES LENTES DE L ITERATION INVERSE
      NIJ = NIJ+1
      KK  = 0
C
C     B-ORTHONORMALISATION DE GRAMM-SCHMIDT
C     -------------------------------------
C
 1110 IF (RQB.NE.0.) THEN
         BS = SQRT(RQB)
         DO 18 I=1,N
            W(I) = W(I)/BS
 18      CONTINUE
      ENDIF
      JR1 = JR-1
      IF (JR1.NE.0) THEN
         DO 19 K=1,JR1
            AL=0.
            DO 20 I=1,N
               AL = AL+VV(I,K)*W(I)
 20         CONTINUE
            DO 21 I=1,N
               W(I)=W(I)-AL*WW(I,K)
 21         CONTINUE
 19      CONTINUE
      ENDIF
      IF (NINV(JR).LE.NITIN) GOTO 1090
 1250 WRITE (IMPRIM,330) NINV(JR),RT,JR
      GOTO 1020
C
C     **********************************************************
C     CALCUL DES BORNES D ERREUR,DES VECTEURS ET VALEURS PROPRES
C     ----------------------------------------------------------
C     **********************************************************
C
 1100 CALL APBEBR(NCODSB,MUB,B,V,NDSM,N,W)
      RQT = 0
      DO 22 I=1,N
         RQT = RQT+V(I)*W(I)
 22   CONTINUE
      IF (NEBER.EQ.0) THEN
         RQB = RQT
         GOTO 1260
      ENDIF
      RV = RT*(1.-FAST1)
      KK = KK+1
 1270 BACKSPACE NFMUA1
      READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
      BETA = -RV
      CALL MUA2PR(N,MEMEPR,1.D00,NCODSA,MUA,A,BETA,NCODSB,MUB,B,MUA,A)
      CALL CRMC1R(MUA,A,N,EPS,NENTRE,ABS(IMPRE),A,NRETOU)
      IF (NRETOU.NE.0) THEN
         RV = RV*(1.-FAST1)
         GOTO 1270
      ENDIF
      CALL DRCR1R(MUA,A,V,N,NDSM,NIVEAU,V)
      CALL APBEBR(NCODSB,MUB,B,V,NDSM,N,W)
      RQB = 0.
      DO 23 I=1,N
         RQB = RQB+V(I)*W(I)
 23   CONTINUE
      ERR = SQRT(RQT/RQB)
      ERVL(JR) = ERR
      IF (ABS(IMPRE).GE.3) WRITE (IMPRIM,340) JR,ERR
C
 1260 EIGV(JR) = RT
      IF (ABS(IMPRE).GE.2) WRITE (IMPRIM,350) JR,RT,NJ
      IF (ABS(IMPRE).GE.4) WRITE (IMPRIM,290) JR+1
      NJ = 0
      BS = SQRT(RQB)
      DO 24 I=1,N
         W(I) = W(I)/BS
         V(I) = V(I)/BS
 24   CONTINUE
      DO 25 I=1,N
         WW(I,JR) = W(I)
         VV(I,JR) = V(I)
 25   CONTINUE
C
C     ******************************************************************
C     DEFLATION DES POLYNOMES CARACTERISTIQUES ET STRATEGIE DU CHOIX DE 
C     RB,RR POUR PRESERVER LA STABILITE
C     ******************************************************************
C
      TOL = SSDEF*EIGV(JR)
      IF (RA.LE.0.) THEN
         RA = RB/2
         KK = KK+1
 1180    BACKSPACE NFMUA1
         READ (NFMUA1) LE,(M(IAAA-1+I),I=1,LE)
         BETA = -RA
         CALL MUA2PR(N,MEMEPR,1.D00,NCODSA,MUA,A,BETA,NCODSB,MUB,B,MUA,
     +               A)
         CALL CRMC1R(MUA,A,N,EPS,NENTRE,ABS(IMPRE),A,NRETOU)
         IF (NRETOU.NE.0) THEN
            RA = RA*(1.-FAST)
            GOTO 1180
         ENDIF
         CALL DETETR(A,MUA,N,NSCH,ISC,DETA)
         FA = DETA
      ENDIF
      IF (NOV.LE.0) THEN
C
C        ON N A PAS SAUTE DE NOEUD
C
         IF (ABS(EIGV(JR)-RB).GT.TOL) GOTO 1205
C
C        LE NOEUD EST DONC PROCHE DE RB
C
         RB   = RA
         FB   = FA
         DETB = DETA
         RA   = RR
         FA   = FR
         DETA = DETR
 1205    FA  = FA/(RA-EIGV(JR))
         FB  = FB/(RB-EIGV(JR))
         JR  = JR+1
         ETA = 2
         GOTO 1230
      ENDIF
C
C     ON A SAUTE AU MOINS UN NOEUD
C
      IF (EIGV(JR).GT.RC) NSK = 1
C
C     DONC NSK VAUT1 SOIT SI L ON A SAUTE PLUSIEURS NOEUDS,SOIT SI L ITE
C     TION INVERSE A CONVERGE VERS LE VECT PROP SUIVANT
C
      IF (NSK.NE.1) THEN
         IF (ABS(RC-EIGV(JR)).LT.TOL) GOTO 1220
C
C        LE NOEUD N EST PAS PROCHE DE RC
C
         IF (ABS(EIGV(JR)-RB).GE.TOL) THEN
C
C           LE NOEUD N EST PAS PROCHE DE RB
C
            RA   = RB
            FA   = FB
            DETA = DETB
         ENDIF
         RB   = RC
         FB   = FC
         DETB = DETC
         GOTO 1200
 1220    IF (ABS(EIGV(JR)-RB).LE.TOL) THEN
            RB   = RA
            FB   = FA
            DETB = DETA
            RA   = RR
            FA   = FR
            DETA = DETR
         ENDIF
 1200    FA  = FA/(RA-EIGV(JR))
         FB  = FB/(RB-EIGV(JR))
         JR  = JR+1
         ETA = 2
         GOTO 1230
      ENDIF
C
      IF (ABS(EIGV(JR)-RB).LE.TOL) THEN
         RB   = RA
         FB   = FA
         DETB = DETA
         RA   = RR
         FA   = FR
         DETA = DETR
         KK   = KK+1
      ENDIF
      FA = FA/(RA-EIGV(JR))
      FB = FB/(RB-EIGV(JR))
      FR = FR/(RR-EIGV(JR))
      IF(EIGV(JR).LE.RC) NOV = NOV-1
      JR = JR+1
      EIGV(JR) = RC
      NMAXI = NMAXII
      IF( NOV.GT.0) GOTO 1030
      NSK = 0
      ETA = 2.
      GOTO 1230
C
C     *****************************************************
C     CLASSEMENT DES VAL.ET VEC PROP DANS L ORDRE CROISSANT
C     *****************************************************
C
 1020 IF (ABS(IMPRE).GT.0) WRITE (IMPRIM,360) NOV,RC
      NROOT = JR-1
      IF (NROOT.EQ.0) RETURN
      IF (JR.NE.2) THEN
         JR = JR-2
 1240    IS = 0
         DO 26 I=1,JR
            IF(EIGV(I+1).LT.EIGV(I)) THEN
               IS        = IS+1
               RT        = EIGV(I+1)
               EIGV(I+1) = EIGV(I)
               EIGV(I)   = RT
               IF (NEBER.NE.0) THEN
                  RT        = ERVL(I+1)
                  ERVL(I+1) = ERVL(I)
                  ERVL(I)   = RT
               ENDIF
               K         = NITE(I+1)
               NITE(I+1) = NITE(I)
               NITE(I)   = K
               K         = NINV(I+1)
               NINV(I+1) = NINV(I)
               NINV(I)   = K
               DO 27 K=1,N
                  RT        = VV(K,I+1)
                  VV(K,I+1) = VV(K,I)
                  VV(K,I)   = RT
 27            CONTINUE
            ENDIF
 26      CONTINUE
         IF (IS.GT.0) GOTO 1240
      ENDIF
C
C     RETOUR AUX D.L. INITIAUX EN CAS DE C.L. EN RELATION LINEAIRE
C     ------------------------------------------------------------
C
      NROOT = MIN(NROOT,NROOT1)
      IF (NCLRL.GT.0 .AND. NCL.GT.0) THEN
         DO 28 I=1,NROOT
            CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,VV(1,I),NZBDCL)
 28      CONTINUE
      ENDIF
C
C     TRANSLATION INVERSE DES VALEURS PROPRES
C     ---------------------------------------
C
      IF (TETA.NE.0.) THEN
         DO 29 I=1,NROOT
            EIGV(I) = EIGV(I)-TETA
 29      CONTINUE
      ENDIF
      IF (ABS(IMPRE).LE.3) RETURN
      WRITE (IMPRIM,250)
      WRITE (IMPRIM,180) (NITE(J),J=1,NROOT)
      WRITE (IMPRIM,260)
      WRITE (IMPRIM,180) (NINV(J),J=1,NROOT)
      WRITE (IMPRIM,170) NIJ
      END
