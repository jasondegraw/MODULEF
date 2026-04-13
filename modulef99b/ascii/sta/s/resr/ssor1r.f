      SUBROUTINE SSOR1R(NTDL,NDSM,OMEGA,EPS,NCODSA,INITB0,
     +                  MAT4,MAT5,A,B0,B,V,R,Z,X)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP SSOR1R
C                  ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : METHODE DE GRADIENT CONJUGUE AVEC PRECONDITIONNEMENT DE
C   ------ RELAXATION . METHODE SSOR DUE A AXELSSON
C          VERSION REELLE SIMPLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   --------------------
C   NTDL   : ORDRE DE LA MATRICE A
C   NDSM   : NBRE DE SECONDS MEMBRES
C   OMEGA  : PARAMETRE DE RELAXATION A CHOISIR ENTRE 0 ET 2
C   EPS    : PARAMETRE D ARRET DES ITERATIONS DU GRADIENT CONJUGUE
C   NCODSA : CODE DE STOCKAGE DE LA MATRICE 0 => DIAGONALE
C                                         1 => SYMETRIQUE
C   INITB0 : 0 INITIALISATION DU GRADIENT CONJUGUE PAR ZERO
C          1 INITIALISATION DU GRADIENT CONJUGUE PAR LE TABLEAU B0
C   MAT4   : POINTEUR AMAT4 SUR LES COEFFICIENTS DIAGONAUX
C   MAT5   : POINTEUR AMAT5 SUR LES COLONNES
C   A      : MATRICE
C   B0     : TABLEAU DES VALEURS INITIALES DU G.C.
C   B      : SECOND MEMBRE
C   V      : VECTEUR AUXILIAIRE
C   R      : VECTEUR AUXILIAIRE
C   Z      : VECTEUR AUXILIAIRE
C   X      : VECTEUR AUXILIAIRE
C
C   PARAMETRES DE SORTIE:
C   ---------------------
C   B    :LE TABLEAU B EST ECRASE PAR LES SOLUTIONS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : X.DESROCHES  LABO ANALYSE NUMERIQUE PARIS 15/10/79
C                 A.PERRONNET  LABO ANALYSE NUMERIQUE PARIS DECEMBRE 79
C ......................................................................
      DOUBLE PRECISION AUX,ALAMBD,ZKRK2,ZKRK21,
     +                 AVKVK2,AMU,AMU1,RKNORM,BNORME
      DIMENSION MAT4(*),MAT5(*),A(*),B0(NDSM,*),B(NDSM,*),V(*),R(*),Z(*)
     +         ,X(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/NX(29),IMPRE,IFILL(3)

C
C     INITIALISATIONS DES CONSTANTES
C     ------------------------------
      IMPR1  = IABS(IMPRE)
      NIVO   = 1
      ITEMAX = NTDL / 2
C
C    BOUCLE SUR LES NDSM SYSTEMES A RESOUDRE
C    ---------------------------------------
            DO 11 J=1,NDSM
C
C           CALCUL DE LA NORME DE B(J,.) ET INITIALISATIONS
C           -----------------------------------------------
            BNORME = 0.D0
   13            DO 9 I=1,NTDL
                 AUX = B(J,I)
                 R(I)= AUX
                 BNORME = BNORME + AUX * AUX
                 IF(INITB0.NE.0) GOTO 7
                 X(I) = 0.
                 GOTO 9
    7            X(I) = B0(J,I)
    9            CONTINUE
            IF(INITB0 .EQ. 0) GOTO 17
C
C           (R) = (B) - ((A)) * (B0)
C           -----------------------
            CALL AMATBR(NCODSA,NTDL,MAT4,MAT5,A,X,Z)
            CALL CL2VER(NTDL,1.,R,-1.,Z,R)
C
   17       K = 0
            EPS1 = EPS * EPS * BNORME
C
            IF(IMPR1.GE.3) WRITE (IMPRIM,102) J,OMEGA,BNORME,ITEMAX,EPS1
            IF ( IMPR1 .GE. 4 ) WRITE (IMPRIM,6)
C
            IF(BNORME .NE. 0.) GOTO 8
            IF(INITB0 .EQ. 0 ) GOTO 10
            GO TO 11
C
C           ITERATIONS DU GRADIENT CONJUGUE
C           -------------------------------
    8       K = K + 1
C
C           (Z) = ((CONDITIONNEMENT))**-1  *  (R)
C            ------------------------------------
            CALL SSOR2R(NIVO,OMEGA,NTDL,R,MAT4,MAT5,A,Z)
            ZKRK2=PROSCR(Z,R,NTDL)
C
C           SAUT SI L ITERATION N EST PAS LA PREMIERE
C           -----------------------------------------
            IF(K.NE.1) GO TO 2
C
                 DO 3 I=1,NTDL
                 V(I)=Z(I)
    3            CONTINUE
            GO TO 5
C
C           LAMBDAK = (ZK ,RK) / (ZK-1 , RK-1)
C           ----------------------------------
    2       ALAMBD=ZKRK2/ZKRK21
C
C           (V) = (VK) = (ZK) + LAMBDAK * (VK-1)
C           ------------------------------------
            CALL CL2VER(NTDL,1.,Z,SNGL(ALAMBD),V,V)
C
C           (Z) = ((A)) * (VK)
C
    5       CALL AMATBR(NCODSA,NTDL,MAT4,MAT5,A,V,Z)
C
C           MUK = (ZK , RK) / ((A)*VK , VK)
C           -------------------------------
            AVKVK2=PROSCR(Z,V,NTDL)
            AMU=ZKRK2/AVKVK2
C
C           (XK+1) = (XK) + MUK * (VK)
C           --------------------------
            CALL CL2VER(NTDL,1.,X,SNGL(AMU),V,X)
            AMU1=-AMU
C
C           (RK+1) = (RK) - MUK * ((A)) * (VK)
C           ----------------------------------
            CALL CL2VER(NTDL,1.,R,SNGL(AMU1),Z,R)
C
C           RKNORM = (RK+1 ,RK+1)
C           ---------------------
            RKNORM=PROSCR(R,R,NTDL)
            IF(IMPR1.GE.4) WRITE (IMPRIM,61) K,ALAMBD,RKNORM
C
C           TEST D'ARRET DES ITERATIONS
C           ---------------------------
            IF(RKNORM.LE.EPS1) GO TO 10
C
C           TEST D'ARRET DU PROGRAMME
C           -------------------------
            IF(K.GE.ITEMAX) GO TO 12
            IF(IMPR1.GE.7) WRITE (IMPRIM,16) (I,X(I),I=1,10)
C
            ZKRK21=ZKRK2
            GO TO 8
C
C           FIN DE LA BOUCLE SUR LES ITERATIONS DU GRADIENT CONJUGUE
C           --------------------------------------------------------
   10       IF ( IMPR1 .GE. 4 ) WRITE (IMPRIM,62)
            DO 14 I=1,NTDL
                 B(J,I) = X(I)
   14            CONTINUE
            IF(IMPR1.GE.3) WRITE (IMPRIM,1000) J,K
            IF(IMPR1.GE.8) WRITE (IMPRIM,15) J,(I,X(I),I=1,NTDL)
   11       CONTINUE
      RETURN
   12 WRITE (IMPRIM,1001)
      STOP
C
C 102 FORMAT(/' SYSTEM NUMBER : ',I6/1X,14('-')/                        #GB
C    +' OMEGA : ',G13.6,                                                #GB
C    +' NORM OF B : ',G13.6,                                            #GB
C    +' MAXIMUM NUMBER OF ITERATIONS : ',I6/                            #GB
C    +' STOP TEST (EPS1) : ',G13.6/)                                    #GB
C   6 FORMAT(/2X,50('-')/                                               #GB
C    +       '  | ITERATION | LAMBDA       | RESIDUAL ( NORM L2 ) |'/   #GB
C    +        2X,51('-'))                                               #GB
C  61 FORMAT(2X,'|',4X,I6,' |',G13.6,' |',G13.6,8X,' |')                #GB
C  62 FORMAT(2X,51('-')/)                                               #GB
C  16 FORMAT(5(' X(',I5,')=',G14.7))                                    #GB
C1000 FORMAT(' NUMBER OF ITERATIONS OF SYSTEM NUMBER ',I5,' : ',I7/)    #GB
C  15 FORMAT(' SOLUTION OF SYSTEM NUMBER : ',I6/1X,26('-')/             #GB
C    +5(' X(',I5,')=',G14.7))                                           #GB
C1001 FORMAT(' %% ERROR SSOR1R : NO CONVERGENCE AFTER',I8,              #GB
C    +       ' ITERATIONS'/)                                            #GB
C
  102 FORMAT(/' SYSTEME NUMERO : ',I6/1X,14('-')/                       #F
     +' OMEGA : ',G13.6,                                                #F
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
 1001 FORMAT(' %% ERREUR SSOR1R : NON CONVERGENCE APRES',I8,            #F
     +       ' ITERATIONS'/)                                            #F
C
      END
