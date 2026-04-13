      SUBROUTINE ICHR1D(EPS,NTDL,NCODSC,MAT4C,MAT5C,DMAT6C,DRCHR,
     &                  NCODSA,MAT4,MAT5,DMAT6,NDSM,INITB0,B0,V,R,Z,X,B)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : METHODE DE GRADIENT CONJUGUE AVEC PRECONDITIONNEMENT PAR
C  ---   FACTORISATION INCOMPLETE DE CHOLESKY OU CROUT
C        VERSION REELLE SIMPLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C EPS    : PARAMETRE REEL SIMPLE PRECISION D ARRET DES ITERATIONS
C          DU GRADIENT CONJUGUE
C NTDL   : ORDRE DE LA MATRICE A
C NCODSC : CODE STOCKAGE DE LA MATRICE DE PRECONDITIONNEMENT
C          0 DIAGONALE , 1 SYMETRIQUE (-1 INTERDIT)
C MAT4C  : MAT4C(1)=0 , MAT4C(I+1)=ADRESSE DANS DMAT6C DU I-EME
C                                  COEFFICIENT DIAGONAL
C MAT5C  : MAT5C(K)=NO DE LA COLONNE DU COEFFICIENT DMAT6C(K)
C DMAT6C : COEFFICIENTS DE LA MATRICE DE PRECONDITIONNEMENT
C DRCHR  : SOUS PROGRAMME DE DESCENTE REMONTEE DU PRECONDITIONNEMENT
C          SOIT DRCHIR (CHOLESKY) SOIT DRCRIR (CROUT)
C NCODSA : CODE DE STOCKAGE DE LA MATRICE 0 => DIAGONALE
C                                         1 => SYMETRIQUE
C MAT4,MAT5,DMAT6 : IDEM POUR LA MATRICE
C NDSM   : NBRE DE SECONDS MEMBRES OU SYSTEMES A RESOUDRE
C INITB0 : 0 INITIALISATION DU GRADIENT CONJUGUE PAR ZERO
C          1 INITIALISATION DU GRADIENT CONJUGUE PAR LE TABLEAU B0
C B0     : TABLEAU DES VALEURS INITIALES DU G.C. (B0(NDSM,NTDL))
C V,R,Z,X: VECTEURS AUXILIAIRES DE NTDL COMPOSANTES
C B      : TABLEAU DES NDSM SOLUTIONS (B(NDSM,NTDL))
C
C PARAMETRES DE SORTIE :
C --------------------
C B    : LE TABLEAU B EST ECRASE PAR LES SOLUTIONS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU   INRIA
C  .....................................................................
      DOUBLE PRECISION DMAT6,B0,B,V,R,Z,X,AUX,ALAMBD,ZKRK2,ZKRK21,
     +                 AVKVK2,AMU,RKNORM,BNORME,DMAT6C,DDOT,UN
      PARAMETER (UN=1.D0)
      EXTERNAL DRCHR
      DIMENSION MAT4(NTDL+1),MAT5(*),DMAT6(*),B0(NDSM,NTDL),
     &          B(NDSM,NTDL),V(NTDL),R(NTDL),
     &          Z(NTDL),X(NTDL),MAT4C(NTDL+1),MAT5C(*),DMAT6C(*)

C
C     INITIALISATIONS DES CONSTANTES
C     ------------------------------
      IMPR1  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      ALAMBD = 0.
      NIVO   = 3
      ITEMAX = NTDL
C
C     BOUCLE SUR LES NDSM SYSTEMES A RESOUDRE
C     ---------------------------------------
      DO 11 J=1,NDSM
C
C        CALCUL DE LA NORME DE B(J,.) ET INITIALISATIONS
C        -----------------------------------------------
         CALL DCOPY(NTDL,B(J,1),NDSM,R,1)
         BNORME = DDOT(NTDL,R,1,R,1)
         IF (INITB0 .EQ. 0) THEN
            DO 9 I = 1,NTDL
               X(I) = 0.
  9         CONTINUE
         ELSE
            CALL DCOPY(NTDL,B0(J,1),NDSM,X,1)
C
C           (R) = (B) - ((A)) * (B0)
C           -----------------------
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,DMAT6,X,Z)
            CALL DAXPY(NTDL,-UN,Z,1,R,1)
         END IF
C
         EPS1 = EPS * EPS * BNORME
         RKNORM = DDOT(NTDL,R,1,R,1)
         IF ( RKNORM .LE. EPS1 ) GO TO 10
C
         IF(IMPR1.GE.3) WRITE (IMPRIM,102) J,BNORME,ITEMAX,EPS1
C
         IF(IMPR1.GE.4) WRITE (IMPRIM,6)
         IF (BNORME .NE. 0 ) THEN
            CALL DRCHR(NIVO,NTDL,NCODSC,MAT4C,MAT5C,DMAT6C,R, Z)
            ZKRK2 = DDOT(NTDL,Z,1,R,1)
            CALL DCOPY(NTDL,Z,1,V,1)
C
C           ITERATIONS DU GRADIENT CONJUGUE
C           -------------------------------
            DO 8 K=1,ITEMAX
C
C           MUK = (ZK , RK) / ((A)*VK , VK)
C           -------------------------------
C
C           (Z) = ((A)) * (VK)
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,DMAT6,V,Z)
            AVKVK2 = DDOT(NTDL,Z,1,V,1)
            AMU    = ZKRK2/AVKVK2
C
C           (XK+1) = (XK) + MUK * (VK)
C           --------------------------
            CALL DAXPY(NTDL,AMU,V,1,X,1)
C
C           (RK+1) = (RK) - MUK * ((A)) * (VK)
C           ----------------------------------
            CALL DAXPY(NTDL,-AMU,Z,1,R,1)
C
C           TEST D'ARRET DES ITERATIONS
C           ---------------------------
C
C           RKNORM = (RK+1 ,RK+1)
            RKNORM = DDOT(NTDL,R,1,R,1)
            IF(IMPR1 .GE. 4) WRITE (IMPRIM,61) K,ALAMBD,RKNORM
            IF(IMPR1 .GE. 7) WRITE (IMPRIM,16) (I,X(I),I=1,10)
            IF(RKNORM .LE. EPS1) GO TO 10
C
C           (Z) = ((CONDITIONNEMENT))**-1  *  (R)
C           ------------------------------------
            CALL DRCHR(NIVO,NTDL,NCODSC,MAT4C,MAT5C,DMAT6C,R, Z)
            ZKRK21 = ZKRK2
            ZKRK2  = DDOT(NTDL,Z,1,R,1)
C
C           LAMBDAK = (ZK ,RK) / (ZK-1 , RK-1)
C           ----------------------------------
            ALAMBD=ZKRK2/ZKRK21
C
C           (V) = (VK) = (ZK) + LAMBDAK * (VK-1)
C           ------------------------------------
            CALL DSCAL(NTDL,ALAMBD,V,1)
            CALL DAXPY(NTDL,UN,Z,1,V,1)
  8       CONTINUE
C
C        TEST D'ARRET DU PROGRAMME
C        -------------------------
            WRITE (IMPRIM,1001) ITEMAX
            STOP
         END IF
C        FIN DE LA BOUCLE SUR LES ITERATIONS DU GRADIENT CONJUGUE
C        --------------------------------------------------------
   10    IF(IMPR1.GE.4) WRITE (IMPRIM,62)
         CALL DCOPY(NTDL,X,1,B(J,1),NDSM)
         IF(IMPR1.NE.0) WRITE (IMPRIM,1000) J,K
         IF(IMPR1.GE.8) WRITE (IMPRIM,15) J,(I,X(I),I=1,NTDL)
   11 CONTINUE
C
C 102 FORMAT(/' SYSTEM NUMBER : ',I6/1X,14('-')/                        #GB
C    &' NORM OF B : ',G13.6,                                            #GB
C    &' MAXIMUM NUMBER OF ITERATIONS : ',I6/                            #GB
C    &' STOP TEST (EPS1) : ',G13.6/)                                    #GB
C   6 FORMAT(/2X,51('-')/                                               #GB
C    &       '  | ITERATION | LAMBDA       | RESIDUAL ( NORM L2 ) |'/   #GB
C    &        2X,51('-'))                                               #GB
C  61 FORMAT(2X,'|',4X,I6,' |',G13.6,' |',G13.6,8X,' |')                #GB
C  62 FORMAT(2X,51('-')/)                                               #GB
C  16 FORMAT(3('   X(',I5,')=',G14.7))                                  #GB
C1000 FORMAT(' NUMBER OF ITERATIONS OF SYSTEM NUMBER ',I5,' : ',I7/)    #GB
C  15 FORMAT(' SOLUTION OF SYSTEM NUMBER : ',I6/1X,26('-')/             #GB
C    &3('   X(',I5,')=',G14.7))                                         #GB
C1001 FORMAT(/' %% ERROR ICHR1D : NO CONVERGENCE AFTER',I8,             #GB
C    &       ' ITERATIONS'/)                                            #GB
C
  102 FORMAT(/' SYSTEME NUMERO : ',I6/1X,14('-')/                       #F
     &' NORME DE B : ',G13.6,                                           #F
     &' NOMBRE MAXIMUM D''ITERATIONS : ',I6/                            #F
     &' TEST D''ARRET (EPS1) : ',G13.6/)                                #F
    6 FORMAT(/2X,50('-')/                                               #F
     &       '  | ITERATION | LAMBDA       | RESIDU ( NORME L2 ) |'/    #F
     &        2X,50('-'))                                               #F
   61 FORMAT(2X,'|',4X,I6,' |',G13.6,' |',G13.6,7X,' |')                #F
   62 FORMAT(2X,50('-')/)                                               #F
   16 FORMAT(3('   X(',I5,')=',G14.7))                                  #F
 1000 FORMAT(' NOMBRE D''ITERATIONS DU SYSTEME NUMERO ',I5,' : ',I7/)   #F
   15 FORMAT(' SOLUTION DU SYSTEME NUMERO : ',I6/1X,26('-')/            #F
     &3('   X(',I5,')=',G14.7))                                         #F
 1001 FORMAT(/' %% ERREUR ICHR1D : NON CONVERGENCE APRES',I8,           #F
     &       ' ITERATIONS'/)                                            #F
C
      END
