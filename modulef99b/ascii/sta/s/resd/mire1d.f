      SUBROUTINE MIRE1D(NTDL,NDSM,EPS,NCODSA,INITB0,
     +                  MAT4,MAT5,A,B0,B,V,R,Z,X,D,W)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP MIRE1D
C                  ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : METHODE DE GRADIENT CONJUGUE AVEC PRECONDITIONNEMENT
C   ----- METHODE MIRE DUE A AXELSSON
C          VERSION REELLE DOUBLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   --------------------
C   NTDL   : ORDRE DE LA MATRICE A
C   NDSM   : NBRE DE SECONDS MEMBRES
C   EPS    : PARAMETRE D ARRET DES ITERATIONS DU GRADIENT CONJUGUE
C   NCODSA : CODE DE STOCKAGE DE LA MATRICE 0 => DIAGONALE
C                                         1 => SYMETRIQUE
C                                        -1 => NON SYMETRIQUE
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
C   D      : VECTEUR AUXILIAIRE
C   W      : VECTEUR AUXILIAIRE
C
C   PARAMETRES DE SORTIE:
C   ---------------------
C   B    :LE TABLEAU B EST ECRASE PAR LES SOLUTIONS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY       LABO ANALYSE NUMERIQUE PARIS OCTOBRE 1980
C ......................................................................
      DOUBLE PRECISION ZKRK,VKZK,RKNORM,ZKNORM,LAMBDK,BETAK,PROSCD
      DOUBLE PRECISION A(*),B(NDSM,*),B0(NDSM,*),D(*),R(*),W(*),X(*),
     +Z(*),V(*)
      DIMENSION MAT4(*),MAT5(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/NX(29),IMPRE,IFILL(3)
  102 FORMAT('0SYSTEME NO',I8/1X,130('-')/
     +,' RKNORM=',G13.6,' ITER MAX=',I6)
    6 FORMAT(' ITERATION',I6,' DU G.C. : ZKNORM =',G13.6,' NORME L2 RESI
     +DU =',G13.6,' EPS1 =',G13.6)
   16 FORMAT(5(' X(',I5,')=',G14.7))
 1000 FORMAT('0NB D ITERATIONS DU',I5,'-EME SYSTEME=',I7/)
   15 FORMAT('0SOLUTION DU ',I5,'-EME SYSTEME'/1X,130('-')/
     +5(' X(',I5,')=',G14.7))
 1001 FORMAT('0ERREUR MIRE1D:NON CONVERGENCE APRES',I8,' ITERATIONS'/)
C
C     INITIALISATIONS DES CONSTANTES
C     ------------------------------
C
      IMPR1  = IABS(IMPRE)
      NIVO   = 1
      ITEMAX = NTDL / 2
C
C    BOUCLE SUR LES NDSM SYSTEMES A RESOUDRE
C    ---------------------------------------
C
            DO 11 J=1,NDSM
C
C           CALCUL DE LA NORME DE B(J,.) ET INITIALISATIONS
C           -----------------------------------------------
C
   13            DO 9 I=1,NTDL
                 R(I)= B(J,I)
                 IF(INITB0.NE.0) GOTO 7
                 X(I) = 0.
                 GOTO 9
    7            X(I) = B0(J,I)
    9            CONTINUE
C
C           (Z) =  ((A)) * (B0) - (B)
C           -----------------------
C
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,A,X,Z)
            CALL CL2VED(NTDL,1.D0,Z,-1.D0,R,Z)
            CALL MIRE2D(NIVO,NTDL,Z,MAT4,MAT5,A,R)
            RKNORM=PROSCD(R,R,NTDL)
            DO 20 I=1,NTDL
   20       D(I)=-R(I)
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,A,D,W)
            CALL MIRE2D(NIVO,NTDL,W,MAT4,MAT5,A,Z)
            ZKNORM=PROSCD(Z,Z,NTDL)
            K = 0
            EPS1 = EPS * EPS * RKNORM
C
            IF(IMPR1.GE.3) WRITE (IMPRIM,102) J,RKNORM,ITEMAX
C
            IF(RKNORM .NE. 0.) GOTO 8
            IF(INITB0 .EQ. 0 ) GOTO 10
            INITB0 = 0
            GOTO 13
C
C           ITERATIONS DU GRADIENT CONJUGUE
C           -------------------------------
C
    8       K = K + 1
            ZKRK=PROSCD(Z,R,NTDL)
C
C           LAMBDAK = - ( RK-1 , ZK-1 ) / ZKNORM
C           -----------------------------------
C
            LAMBDK=-ZKRK/ZKNORM
C
C           (X) = (XK) = (XK-1) + LAMBDAK * (DK-1)
C           (R) = (RK) = (RK-1) + LAMBDAK * (ZK-1)
C           -------------------------------------
C
            DO 21 I=1,NTDL
            X(I)=X(I)+LAMBDK*D(I)
   21       R(I)=R(I)+LAMBDK*Z(I)
C
C           RKNORME = ( RK , RK )
C           --------------------
C
            RKNORM=PROSCD(R,R,NTDL)
C
C
C
C           TEST D'ARRET DES ITERATIONS
C           ---------------------------
C
            IF(RKNORM.LE.EPS1) GO TO 10
C           (W) = ((A)) * (RK)
C           -----------------
C
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,A,R,W)
C
C           (V) = ((CONDITIONNEMENT))**-1  * (W)
C           -----------------------------------
C
            CALL MIRE2D(NIVO,NTDL,W,MAT4,MAT5,A,V)
C
C           VKZK = ( VK , ZK )
C           ------------------
C
            VKZK=PROSCD(V,Z,NTDL)
            BETAK=VKZK/ZKNORM
C
C           (DK) = - (RK) + BETAK * (DK-1)
C           (ZK) = - (V)  + BETAK * (ZK-1)
C           -----------------------------
C
            DO 22 I=1,NTDL
            D(I)=-R(I)+BETAK*D(I)
   22       Z(I)=-V(I)+BETAK*Z(I)
            ZKNORM=PROSCD(Z,Z,NTDL)
            IF(IMPR1.GE.4) WRITE (IMPRIM,6) K,ZKNORM,RKNORM,EPS1
C
C           TEST D'ARRET DU PROGRAMME
C           -------------------------
C
            IF(K.GE.ITEMAX) GO TO 12
            IF(IMPR1.GE.7) WRITE (IMPRIM,16) (I,X(I),I=1,10)
C
            GO TO 8
C
C           FIN DE LA BOUCLE SUR LES ITERATIONS DU GRADIENT CONJUGUE
C           --------------------------------------------------------
C
   10            DO 14 I=1,NTDL
                 B(J,I) = X(I)
   14            CONTINUE
            IF(IMPR1.GE.3) WRITE (IMPRIM,1000) J,K
            IF(IMPR1.GE.8) WRITE (IMPRIM,15) J,(I,X(I),I=1,NTDL)
   11       CONTINUE
      RETURN
C
   12 WRITE (IMPRIM,1001)
      STOP
      END
