      SUBROUTINE GCDIAD(EPS,NTDL,LMAT5,NCODSA,MAT4,MAT5,AMAT6,
     &                  NDSM,INITB0,B0,V,R,Z,X,B)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : METHODE DE GRADIENT CONJUGUE AVEC PRECONDITIONNEMENT DIAGONAL
C  ---   VERSION REELLE DOUBLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C EPS    : PARAMETRE REEL SIMPLE PRECISION D ARRET DES ITERATIONS
C          DU GRADIENT CONJUGUE
C NTDL   : ORDRE DE LA MATRICE A
C NCODSA : CODE DE STOCKAGE DE LA MATRICE 0 => DIAGONALE
C                                         1 => SYMETRIQUE
C MAT4   : POINTEUR SUR LES ELEMENTS DIAGONAUX S.D. AMAT
C MAT5   : POINTEUR SUR LES COLONNES           S.D. AMAT
C AMAT6  : COEFFIECIENTS DE  LA MATRICE        S.D. AMAT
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
      DOUBLE PRECISION AMAT6,B0,B,V,R,Z,X,ALAMBD,ZKRK2,ZKRK21,
     +                 AVKVK2,AMU,RKNORM,PROSCD,BNORME
      DIMENSION MAT4(NTDL+1),MAT5(LMAT5),AMAT6(LMAT5),B0(NDSM,NTDL),
     &          B(NDSM,NTDL),V(NTDL),R(NTDL),Z(NTDL),X(NTDL)
  102 FORMAT(/' SYSTEME NUMERO : ',I6/1X,14('-')/
     &' NORME DE B : ',G13.6,
     &' NOMBRE MAXIMUM D''ITERATIONS : ',I6/
     &' TEST D''ARRET (EPS1) : ',G13.6/)
    6 FORMAT(/2X,50('-')/
     &       '  | ITERATION | LAMBDA       | RESIDU ( NORME L2 ) |'/
     &        2X,50('-'))
   61 FORMAT(2X,'|',4X,I6,' |',G13.6,' |',G13.6,7X,' |')
   62 FORMAT(2X,50('-')/)
   16 FORMAT(3('   X(',I5,')=',G14.7))
 1000 FORMAT(' NOMBRE D''ITERATIONS DU SYSTEME NUMERO ',I5,' : ',I7/)
   15 FORMAT(' SOLUTION DU SYSTEME NUMERO : ',I6/1X,26('-')/
     &3('   X(',I5,')=',G14.7))
 1001 FORMAT(/' %% ERREUR GCDIAD : NON CONVERGENCE APRES',I8,
     &       ' ITERATIONS'/)
C
C     INITIALISATIONS DES CONSTANTES
C     ------------------------------
      IMPR1  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      ALAMBD = 0.
      ITEMAX = NTDL
C
C     BOUCLE SUR LES NDSM SYSTEMES A RESOUDRE
C     ---------------------------------------
      DO 11 J=1,NDSM
C
C        CALCUL DE LA NORME DE B(J,.) ET INITIALISATIONS
C        -----------------------------------------------
         DO 10001 K = 1,NTDL
            R(K) = B(J,K)
10001    CONTINUE
         BNORME = PROSCD(R,R,NTDL)
         IF (INITB0 .EQ. 0) THEN
            DO 9 I = 1,NTDL
               X(I) = 0.
  9         CONTINUE
         ELSE
            DO 10002 K = 1,NTDL
               X(K) = B0(J,K)
10002       CONTINUE
C
C           (R) = (B) - ((A)) * (B0)
C           -----------------------
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,AMAT6,X,Z)
            CALL CL2VED(NTDL,1.D0,R,-1.D0,Z,R)
         END IF
C
         EPS1 = EPS * EPS * BNORME
         RKNORM = PROSCD(R,R,NTDL)
         IF ( RKNORM .LE. EPS1 ) GO TO 10
C
         IF(IMPR1.GE.3) WRITE (IMPRIM,102) J,BNORME,ITEMAX,EPS1
C
         IF(IMPR1.GE.4) WRITE (IMPRIM,6)
         IF (BNORME .NE. 0 ) THEN
            CALL INVE1D(NTDL,MAT4,AMAT6,LMAT5,R, Z)
            ZKRK2 = PROSCD(Z,R,NTDL)
            DO 10003 K = 1,NTDL
               V(K) = Z(K)
10003       CONTINUE
C
C           ITERATIONS DU GRADIENT CONJUGUE
C           -------------------------------
            DO 8 K=1,ITEMAX
C
C           MUK = (ZK , RK) / ((A)*VK , VK)
C           -------------------------------
C
C           (Z) = ((A)) * (VK)
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,AMAT6,V,Z)
            AVKVK2 = PROSCD(Z,V,NTDL)
            AMU=ZKRK2/AVKVK2
C
C           (XK+1) = (XK) + MUK * (VK)
C           --------------------------
            CALL CL2VED(NTDL,1.D0,X,AMU,V,X)
C
C           (RK+1) = (RK) - MUK * ((A)) * (VK)
C           ----------------------------------
            CALL CL2VED(NTDL,1.D0,R,-AMU,Z,R)
C
C           TEST D'ARRET DES ITERATIONS
C           ---------------------------
C
C           RKNORM = (RK+1 ,RK+1)
            RKNORM = PROSCD(R,R,NTDL)
            IF(IMPR1 .GE. 4) WRITE (IMPRIM,61) K,ALAMBD,RKNORM
            IF(IMPR1 .GE. 7) WRITE (IMPRIM,16) (I,X(I),I=1,10)
            IF(RKNORM .LE. EPS1) GO TO 10
C
C           (Z) = ((CONDITIONNEMENT))**-1  *  (R)
C           ------------------------------------
            CALL INVE1D(NTDL,MAT4,AMAT6,LMAT5,R, Z)
            ZKRK21 = ZKRK2
            ZKRK2  = PROSCD(Z,R,NTDL)
C
C           LAMBDAK = (ZK ,RK) / (ZK-1 , RK-1)
C           ----------------------------------
            ALAMBD=ZKRK2/ZKRK21
C
C           (V) = (VK) = (ZK) + LAMBDAK * (VK-1)
C           ------------------------------------
            CALL CL2VED(NTDL,1.D0,Z,ALAMBD,V,V)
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
         DO 10004 K = 1,NTDL
               B(J,K) = X(K)
10004    CONTINUE
         IF(IMPR1.NE.0) WRITE (IMPRIM,1000) J,K
         IF(IMPR1.GE.8) WRITE (IMPRIM,15) J,(I,X(I),I=1,NTDL)
   11 CONTINUE
      END
