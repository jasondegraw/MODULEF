      SUBROUTINE SIMGCD(EPS,NTDL,NCODSA,MAT4,MAT5,DMAT6,
     +                  NDSM,INITB0,B0,V,R,Z,X,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : METHODE DE GRADIENT CONJUGUE SANS PRECONDITIONNEMENT
C ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE:
C --------------------
C EPS    : PARAMETRE REEL SIMPLE PRECISION D ARRET DES ITERATIONS
C          DU GRADIENT CONJUGUE
C NTDL   : ORDRE DE LA MATRICE A
C NCODSA : CODE DE STOCKAGE DE LA MATRICE 0 => DIAGONALE
C                                         1 => SYMETRIQUE
C MAT4   : MAT4(1)=0 , MAT4(I+1)=ADRESSE DANS DMAT6C DU I-EME
C                                  COEFFICIENT DIAGONAL
C MAT5   : MAT5(K)=NO DE LA COLONNE DU COEFFICIENT DMAT6(K)
C DMAT6  : COEFFICIENTS DE LA MATRICE DU SYSTEME A RESOUDRE
C NDSM   : NBRE DE SECONDS MEMBRES OU SYSTEMES A RESOUDRE
C INITB0 : 0 INITIALISATION DU GRADIENT CONJUGUE PAR ZERO
C          1 INITIALISATION DU GRADIENT CONJUGUE PAR LE TABLEAU B0
C B0     : TABLEAU DES VALEURS INITIALES DU G.C. (B0(NDSM,NTDL))
C V,R,Z,X: VECTEURS AUXILIAIRES DE NTDL COMPOSANTES
C B      : TABLEAU DES NDSM SOLUTIONS (B(NDSM,NTDL))
C PARAMETRES DE SORTIE:
C ---------------------
C B    :LE TABLEAU B EST ECRASE PAR LES SOLUTIONS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET  LABO ANALYSE NUMERIQUE PARIS DECEMBRE 79
C ......................................................................
      DOUBLE PRECISION DMAT6,B0,B,V,R,Z,X,AMU,ALAMBD,RKRK,RK1RK1,
     +                 AVKVK,PROSCD,BNORME,AUX
      DIMENSION MAT4(*),MAT5(*),DMAT6(*),B0(NDSM,*),B(NDSM,*),V(*),R(*),
     +          Z(*),X(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/NX(29),IMPRE,IFILL(3)
C
C     INITIALISATIONS DES CONSTANTES
C     ------------------------------
      IMPR1  = IABS(IMPRE)
C
C     BOUCLE SUR LES NDSM SYSTEMES A RESOUDRE
C     ---------------------------------------
            DO 11 J=1,NDSM
C
C           CALCUL DE LA NORME DE B(J,.) ET INITIALISATIONS
C           -----------------------------------------------
            BNORME = 0.D0
   13            DO 9 I=1,NTDL
                 AUX  = B(J,I)
                 R(I) = AUX
                 V(I) = AUX
                 BNORME = BNORME + AUX * AUX
                 IF(INITB0.NE.0) GOTO 7
                 X(I) = 0.D0
                 GOTO 9
    7            X(I) = B0(J,I)
    9            CONTINUE
            IF(INITB0 .EQ. 0) GOTO 17
C
C           (R) = (B) - ((A)) * (B0)
C           -----------------------
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,DMAT6,X,Z)
            CALL CL2VED(NTDL,1.D0,R,-1.D0,Z,R)
C
   17       K = 0
            EPS1 = EPS * EPS * BNORME
            RKRK = BNORME
C
            IF(IMPR1.GE.3) WRITE (IMPRIM,102) J,BNORME,NTDL,EPS1
            IF ( IMPR1 .GE. 4 ) WRITE ( IMPRIM,6)
            IF(BNORME.NE.0.D0) GOTO 8
            IF(INITB0.EQ.0) GOTO 10
            INITB0 = 0
            GOTO 13
C
C           ITERATIONS DU GRADIENT CONJUGUE
C           -------------------------------
    8       K = K + 1
C
C           (ZK) = ((A)) * (VK)
C           -------------------
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,DMAT6,V,Z)
C
C           MUK = (R K,R K) / (A VK,VK)
C           ---------------------------
            AVKVK = PROSCD(V,Z,NTDL)
            AMU   = RKRK / AVKVK
C
C           (XK+1) = (XK) + MUK * (VK)
C           --------------------------
            CALL CL2VED(NTDL,1.D0,X,AMU,V,X)
C
C           (R K+1) = (R K) - MUK * ((A)) * (VK)
C           ------------------------------------
            CALL CL2VED(NTDL,1.D0,R,-AMU,Z,R)
C
C           RK1RK1 = (R K+1 ,R K+1)
C           -----------------------
            RK1RK1=PROSCD(R,R,NTDL)
            IF(IMPR1.GE.4) WRITE (IMPRIM,61) K,ALAMBD,RK1RK1
C
C           TEST D'ARRET DES ITERATIONS
C           ---------------------------
            IF(RK1RK1.LE.EPS1) GO TO 10
C
C           TEST D'ARRET DU PROGRAMME
C           -------------------------
            IF(K.GE.NTDL) GO TO 12
            IF(IMPR1.GE.7) WRITE (IMPRIM,16) (I,X(I),I=1,10)
C
C           LAMBDA K+1 = (R K+1 / R K+1) / (R K , R K)
C           ------------------------------------------
            ALAMBD = RK1RK1 / RKRK
            RKRK   = RK1RK1
C
C           (V K+1) = (R K+1) + LAMBDA K * (V K)
C           ------------------------------------
            CALL CL2VED(NTDL,1.D0,R,ALAMBD,V,V)
            GO TO 8
C
C           FIN DE LA BOUCLE SUR LES ITERATIONS DU GRADIENT CONJUGUE
C           --------------------------------------------------------
   10       IF ( IMPR1 .GE. 4 ) WRITE (IMPRIM,62)
                 DO 14 I=1,NTDL
                 B(J,I) = X(I)
   14            CONTINUE
            IF(IMPR1.NE.0) WRITE (IMPRIM,1000) J,K
            IF(IMPR1.GE.8) WRITE (IMPRIM,15) J,(I,X(I),I=1,NTDL)
   11       CONTINUE
      RETURN
   12 WRITE (IMPRIM,1001)
      STOP
C
C 102 FORMAT(/' SYSTEM NUMBER : ',I6/1X,14('-')/                        #GB
C    +' NORM OF B : ',G13.6,                                            #GB
C    +' MAXIMUM NUMBER OF ITERATIONS : ',I6/                            #GB
C    +' STOP TEST (EPS1) : ',G13.6/)                                    #GB
C   6 FORMAT(/2X,50('-')/                                               #GB
C    +       '  | ITERATION | LAMBDA       | RESIDUAL ( NORME L2 ) |'/  #GB
C    +        2X,52('-'))                                               #GB
C  61 FORMAT(2X,'|',4X,I6,' |',G13.6,' |',G13.6,9X,' |')                #GB
C  62 FORMAT(2X,52('-')/)                                               #GB
C  16 FORMAT(5(' X(',I5,')=',G14.7))                                    #GB
C1000 FORMAT(' NUMBER OF ITERATIONS OF SYSTEM NUMBER ',I5,' : ',I7/)    #GB
C  15 FORMAT(' SOLUTION OF SYSTEM NUMBER : ',I6/1X,26('-')/             #GB
C    +5(' X(',I5,')=',G14.7))                                           #GB
C1001 FORMAT(' %% ERROR SIMGCD : NO CONVERGENCE AFTER',I8,              #GB
C    +       ' ITERATIONS'/)                                            #GB
C
  102 FORMAT(/' SYSTEME NUMERO : ',I6/1X,14('-')/                       #F
     +' NORME DE B : ',G13.6,                                           #F
     +' NOMBRE MAXIMUM D''ITERATIONS : ',I6/                            #F
     +' TEST D''ARRET (EPS1) : ',G13.6/)                                #F
    6 FORMAT(/2X,50('-')/                                               #F
     +       '  | ITERATION | LAMBDA       | RESIDU ( NORME L2 ) |'/    #F
     +        2X,50('-'))                                               #F
   61 FORMAT(2X,'|',4X,I6,' |',G13.6,' |',G13.6,7X,' |')                #F
   62 FORMAT(2X,50('-')/)                                               #F
   16 FORMAT(5(' X(',I5,')=',G14.7))                                    #F
 1000 FORMAT(' NOMBRE D''ITERATIONS DU SYSTEME NUMERO ',I5,' : ',I7/)   #F
   15 FORMAT(' SOLUTION DU SYSTEME NUMERO : ',I6/1X,26('-')/            #F
     +5(' X(',I5,')=',G14.7))                                           #F
 1001 FORMAT(' %% ERREUR SIMGCD : NON CONVERGENCE APRES',I8,            #F
     +       ' ITERATIONS'/)                                            #F
C
      END
