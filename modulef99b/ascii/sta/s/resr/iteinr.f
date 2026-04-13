      SUBROUTINE ITEINR(M,EIGV,V,W,NODLB,LNOBL,NCODSA,MUA,A,NFMUA1,
     +                  NCODSB,MUB,B,NROOT,NTDL,NAPPRO,NEBER,NCLRL,
     +                  NFBDCL,NZBDCL,VV,ERVL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NROOT VECTEURS PROPRES ASSOCIES AUX NROOT VALEURS
C  ---   PROPRES CONNUES .METHODE DE L ITERATION INVERSE AVEC TRANSLATIO
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU
C EIGV   : NROOT VALEURS PROPRES CONNUES EN ENTREE
C V,W    : TABLEAUX AUXILIAIRES DE NTDL VARIABLES
C NODLB  : TABLEAU DE DIMENSION LNOBL DES D.L BLOQUES A LA VALEUR 0.
C MUA,A  : POINTEUR ET MATRICE DE RIGIDITE
C NFMUA1 : FICHIER SUPPORT DE A APRES PRISE EN COMPTE DES CONDITIONS AUX
C          LIMITES . NFMUA1 EST SUPPOSE > 0
C MUB,B  : IDEM MUA POUR B MATRICE DE MASSE
C NROOT  : NBRE DE VALEURS PROPRES
C NAPPRO : 0 PAS D APPROXIMATION DES VECTEURS PROPRES VV
C          1 VV CONTIENT EN ENTREE UNE APPROXIMATION DES VECTEURS PROPRE
C NEBER  : 0 PAS DE BORNE D ERREUR SUR LES VALEURS PROPRES A CALCULER
C          1 SINON
C NFBDCL : NO FICHIER DE LA S.D.E BDCL (CONDITONS AUX LIMITES)
C
C PARAMETRES DE SORTIE :
C ----------------------
C VV     : VECTEURS PROPRES CALCULES EN SORTIE
C          SI NAPPRO=1 VV CONTIENT UNE APPROXIMATION DE CEUX CI
C ERVL   : TABLEAU DES NROOT BORNES D ERREUR DES VALEURS PROPRES
C          A CONDITION QUE NEBER=1 EN ENTREE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS OCTOBRE 1978
C MODIFICATION : AOUT 90  ++
C ......................................................................
      DOUBLE PRECISION X1BX1,X1BX,X,X1,DSQRT,DRC
      DIMENSION M(*),EIGV(*),ERVL(*),VV(NTDL,NROOT),V(NTDL),W(NTDL),
     +          NODLB(*),A(*),B(*),MUA(*),MUB(*),NZBDCL(22)
 100  FORMAT(1X,I6,' DESCENTES-REMONTEES , ',I6,' FACTORISATIONS')
 110  FORMAT('  ENTREE : ',G13.4,'  SORTIE : ',G13.4,
     +       '  DIFFERENCE : ',G13.4)
 120  FORMAT(/' NOMBRE TOTAL DE FACTORISATIONS DE LA MATRICE : ',I6/
     +        ' NOMBRE DE DESCENTES-REMONTEES DU SYSTEME     : ',I6/)
 130  FORMAT(/' %% ABANDON DE ITEINR : 5 MAUVAIS VECTEURS INITIAUX ')
 140  FORMAT(' LES VALEURS PROPRES : '/1X,19('-')/4(I5,G13.4))
 150  FORMAT(' LES BORNES D ERREUR CALCULEES : '/1X,30('-')/4(I5,G13.4))
 160  FORMAT(' VECTEUR PROPRE NUMERO : ',I6/1X,30('-')/4(I5,G13.4))
 170  FORMAT(/' ITERATION INVERSE DU VECTEUR PROPRE : ',I6/1X,35('-'))
 180  FORMAT('  RC : ',G13.4,'    TENTATIVE DE DEPART NUMERO : ',I6)
 190  FORMAT(1X,51('-')/' | ITERATION |     RT     |    RC      |',
     +       ' RAYLEIGHT |'/1X,51('-'))
 200  FORMAT(1X,I6,5X,G13.4,G13.4,G13.4)
 210  FORMAT(' VECTEUR PROPRE ',I5,' TENTATIVE NUMERO : ',I6)
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
C     INITIALISATIONS
C     ---------------
      MEMEPR = 1
      IF (NCODSA.NE.NCODSB) MEMEPR = 0
      FAST   = 5.E-05
      SELOIG = 5.E-03
      EPS    = 1.E-05
      SCLS   = 1.E-02
      SRF    = 1.E-4
C
      NENTRE = 1
      NIVEAU = 3
      NDSM   = 1
      NOEIGV = 0
      NOFAC  = 0
      NODES  = 0
C
C     ITERATIONS SUR LES VECTEURS PROPRES A CALCULER
C     ----------------------------------------------
 1000 NOEIGV = NOEIGV + 1
      ROT1   = 0.
      INIT   = 0
      IDEPAR = 1
      ITER   = 0
      NOFACT = 0
      NODESR = 0
C      I1     = 0    OPTIM
      FAST1  = FAST
      IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,170) NOEIGV
C     ------  A = A - RC * B  ------
      RC    = EIGV(NOEIGV)
      IMPRS = IMPRE
      IMPRE = 0
 1010 BACKSPACE NFMUA1
      READ (NFMUA1) LE,(A(I),I=1,LE)
      DRC = RC
      CALL MUA2PR(NTDL,MEMEPR,1.D00,NCODSA,MUA,A,-DRC,NCODSB,MUB,B,MUA,
     +            A)
C     ------  A = L * D * TL  ------
      CALL CRMC1R(MUA,A,NTDL,EPS,NENTRE,IMPRE,A,NRETOU)
      NOFACT = NOFACT + 1
      IF (NRETOU.NE.0) THEN
         RC    = RC * (1.-FAST1)
         FAST1 = FAST1*3.
         GOTO 1010
      ENDIF
C
C     INITIALISATION DE V 1-ER APPROXIMATION DU VECTEUR PROPRE
C
 1015 IMPRE = IMPRS
      IF (NAPPRO.EQ.0) THEN
C
C     1-ERE METHODE : V = DIAG(B) / DIAG(A)
C     -------------------------------------
         DO 1 I=1,NTDL
            V(I) = 0.
            X    = A(MUA(I+1))
            IF (X.NE.0.) THEN
               NN = I
               IF (NCODSB.NE.0) NN = MUB(I+1)
               V(I) = B(NN)/X
            ENDIF
 1       CONTINUE
       ELSE
C
      DO 2 I=1,NTDL
         V(I) = VV(I,NOEIGV)
 2    CONTINUE
      ENDIF
C
C     PRISE EN COMPTE DES CONDITIONS AUX LIMITES
C     -----------------------------------------
 1020 IF (LNOBL.GT.0) THEN
         DO 3 I=1,LNOBL
            V(NODLB(I)) = 0.
 3       CONTINUE
      ENDIF
C     ------  W = B * V  ------
      IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,180) RC,IDEPAR
      CALL APBEBR(NCODSB,MUB,B,V,NDSM,NTDL,W)
C     ------  XN+1 = ( L * D * TL )**-1 * (B*XN)  ------
 1030 CALL DRCR1R(MUA,A,W,NTDL,NDSM,NIVEAU,V)
      NODESR = NODESR + 1
      ROT    = ROT1
C     ------  X1BX = ( XN+1 * B * XN )  ------
      X1BX   = 0.D0
      DO 4 I=1,NTDL
         X1BX = X1BX+DBLE(V(I))*W(I)
 4    CONTINUE
C     ------  W = B * V = B * XN+1  ------
      CALL APBEBR(NCODSB,MUB,B,V,NDSM,NTDL,W)
C     ------  X1BX1 = ( XN+1 * B * XN+1 )  ------
      X1BX1 = 0.D0
      DO 5 I=1,NTDL
         X1BX1 = X1BX1 + DBLE(V(I))*W(I)
 5    CONTINUE
C
C     ROT1 = QUOTIENT DE RAYLEIGHT
C
      ITER = ITER + 1
      ROT1 = X1BX / X1BX1
      X1   = RC + ROT1
      IF (IABS(IMPRE).GE.4) THEN
         IF (ITER.EQ.1) WRITE (IMPRIM,190)
         WRITE (IMPRIM,200) ITER,X1,RC,ROT1
      ENDIF
C
C     TEST POUR SAVOIR SI ON NE S ELOIGNE PAS DE LA VALEUR PROPRE NOEIGV
C
      IF (ABS(ROT1).GT.SELOIG*ABS(RC) ) GO TO 9
C
C     ON RESTE PRES DE LA VALEUR PROPRE INITIALE
C     TEST DE CONVERGENCE
C     -------------------
         IF (ABS(ROT1-ROT).LE.ABS(ROT1)*SCLS .OR. ITER.LT.2) THEN
            GO TO 15
         ELSE
            GO TO 1035
         ENDIF
C
 1050    DO 11 I=1,LNOBL
            V(NODLB(I)) = 0.
 11      CONTINUE
         GO TO 1035
C
C     PAS ENCORE DE CONVERGENCE.B-ORTHONORMALISATION DE V ET W
C     --------------------------------------------------------
 1035       CALL GRAMMR(NOEIGV,VV,NCODSB,MUB,B,NTDL,V,W)
            IF (INIT.EQ.0) GOTO 1030
            INIT = 0
            GOTO 1020
C
C     CONVERGENCE REALISEE
C     --------------------
 15        X = EIGV(NOEIGV) - X1
         IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,110) EIGV(NOEIGV),X1,X
         EIGV(NOEIGV) = X1
C
C     EVENTUEL CALCUL DE LA BORNE D ERREUR
C     ------------------------------------
         IF (NEBER.NE.0) THEN
            SIGMA = X1BX1
            IMPRE = 0
            IF (ABS(ROT1).GE.ABS(RC)*SRF) THEN
               RC = EIGV(NOEIGV)
1040           BACKSPACE NFMUA1
               READ (NFMUA1) LE,(A(I),I=1,LE)
               DRC = RC
               CALL MUA2PR(NTDL,MEMEPR,1.D00,NCODSA,MUA,A,-DRC,NCODSB,
     +                     MUB,B,MUA,A)
               CALL CRMC1R(MUA,A,NTDL,EPS,NENTRE,IMPRE,A,NRETOU)
               NOFACT = NOFACT+1
               IF (NRETOU.NE.0) THEN
                  RC = RC * (1.-FAST)
                  GOTO 1040
               ENDIF
            ENDIF
C
            IMPRE = IMPRS
            CALL DRCR1R(MUA,A,W,NTDL,NDSM,NIVEAU,V)
            NODESR = NODESR + 1
            CALL APBEBR(NCODSB,MUB,B,V,NDSM,NTDL,W)
            X1BX1 = 0.D0
            DO 6 I=1,NTDL
               X1BX1 = X1BX1 + DBLE(V(I))*W(I)
 6          CONTINUE
            ERVL(NOEIGV) = DSQRT(SIGMA/X1BX1)
         ENDIF
C
C     B-NORMALISATION DU VECTEUR PROPRE NOEIGV
C     ----------------------------------------
         CALL GRAMMR(NOEIGV,VV,NCODSB,MUB,B,NTDL,V,W)
         DO 7 I=1,NTDL
            VV(I,NOEIGV) = V(I)
 7       CONTINUE
         IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,100) NODESR,NOFACT
         NOFAC = NOFAC + NOFACT
         NODES = NODES + NODESR
C
C     AVONS NOUS TOUS LES VECTEURS PROPRES?
C     -------------------------------------
         IF (NOEIGV.LT.NROOT) GOTO 1000
C
C     EVENTUEL RETOUR AUX D.L. INITIAUX
C     ---------------------------------
         IF (NCLRL.GT.0 .AND. LNOBL.NE.0) THEN
            DO 8 I=1,NROOT
               CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,VV(1,I),NZBDCL(2))
 8          CONTINUE
         ENDIF
         IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,120) NOFAC,NODES
         RETURN
9      CONTINUE
C
C     RECHERCHE D UN MEILLEUR VECTEUR INITIAL
C     CELUI TRAITE A SA COMPOSANTE NULLE SUR CE VECTEUR PROPRE RECHERCHE
C
      IF (NAPPRO.NE.0 .AND. IDEPAR.EQ.1) GOTO 1015
      IDEPAR = IDEPAR + 1
      IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,210) NOEIGV,IDEPAR
      INIT = 1
      IF (IDEPAR.EQ.1) THEN
         GOTO 1015
C
C     2-ERE METHODE : V=E(I) TQ A(I,I)/B(I,I) EST LE PLUS PETIT
C     ----------------------------------------------------------
      ELSE IF (IDEPAR.EQ.2) THEN
         X1 = 0.D0
         I1 = 1
         NN = 1
         DO 99 I=1,NTDL
            V(I) = 0.
            IF (LNOBL.GT.0 .AND. I.EQ.NODLB(NN)) THEN
               NN = NN+1
            ELSE
               X = A(MUA(I+1))
               IF (DABS(X).GT.EPS) THEN
                  NN = I
                  IF (NCODSB.NE.0) NN = MUB(I+1)
                  X = DABS(B(NN)/X)
                  IF (X.GT.X1) THEN
                     I1 = I
                     X1 = X
                  ENDIF
               ENDIF
            ENDIF
 99       CONTINUE
         V(I1) = 1.
         GOTO 1035
C
C     3-EME METHODE : V=1. PARTOUT
C     ----------------------------
      ELSE IF (IDEPAR.EQ.3) THEN
         DO 10 I=1,NTDL
            V(I) = 1.
 10      CONTINUE
         IF (LNOBL) 1035,1035,1050
C
C     4-EME METHODE : V=DIAG(A)
C     -------------------------
      ELSE IF (IDEPAR.EQ.4) THEN
C         I1=0    OPTIM
         DO 12 I=1,NTDL
            SIGMA = A(MUA(I+1))
            IF (ABS(SIGMA).GT.1.E+20) SIGMA = 1.
            V(I) = SIGMA
 12      CONTINUE
         IF (LNOBL) 1035,1035,1050
C
C     5-EME METHODE : V=DIAG(B)
C     -------------------------
      ELSE IF (IDEPAR.EQ.5) THEN
C          I1=0     OPTIM
         DO 13 I=1,NTDL
            NN = I
            IF (NCODSB.NE.0) NN = MUB(I+1)
            V(I) = B(NN)
 13      CONTINUE
         IF (LNOBL) 1035,1035,1050
C
C     LES 5 METHODES DE CALCUL DU VECTEUR INITIAL SONT INSUFFISANTES
C    --------------------------------------------------------------
      ELSE IF (IDEPAR.EQ.6) THEN
         WRITE (IMPRIM,130)
         WRITE (IMPRIM,140) (I,EIGV(I),I=1,NROOT)
         I1 = NOEIGV-1
         IF (NEBER.NE.0) WRITE (IMPRIM,150) (I,ERVL(I),I=1,I1)
         DO 14 K=1,I1
            WRITE (IMPRIM,160) K,(I,VV(I,K),I=1,NTDL)
 14      CONTINUE
      ENDIF
      END
