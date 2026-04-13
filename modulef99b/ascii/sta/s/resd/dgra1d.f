      SUBROUTINE  DGRA1D(NTDL,NDSM,EPS,INITB0,K,
     &                  MAT4,MAT5,A,B0,B,MAC4,MAC5,CA,MAC7,
     &                  R1,R2,P1,P2,AP,ATP,Z,X)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP  DGRA1D
C                  ---------
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : ITERATIONS DE DOUBLE GRADIENT CONJUGUE ACCELEREES
C   ----- AVEC PRECONDITIONNEMENT
C
C          VERSION DOUBLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   --------------------
C   NTDL   : ORDRE DE LA MATRICE A
C   NDSM   : NBRE DE SECONDS MEMBRES
C   EPS    : PARAMETRE D ARRET DES ITERATIONS DU GRADIENT CONJUGUE
C   INITB0 : 0 INITIALISATION  PAR ZERO
C            1 INITIALISATION  PAR LE TABLEAU B0
C   MAT4   : POINTEUR AMAT4 SUR LES COEFFICIENTS DIAGONAUX
C   MAT5   : POINTEUR AMAT5 SUR LES COLONNES
C   A      : MATRICE DU SYSTEME LINEAIRE
C   B0     : TABLEAU DES VALEURS INITIALES DU G.C.
C   B      : SECOND MEMBRE
C   MAC4   : POINTEUR AMAC4 SUR LES COEFFICIENTS DIAGONAUX
C   MAC5   : POINTEUR AMAC5 SUR LES COLONNES
C   CA     : MATRICE DE PRECONDITIONNEMENT
C   MAC7   : POINTEUR SUR L ET U DANS CA
C   R1     : VECTEUR AUXILIAIRE
C   R2     : VECTEUR AUXILIAIRE
C   P1     : VECTEUR AUXILIAIRE
C   P2     : VECTEUR AUXILIAIRE
C   AP     : VECTEUR AUXILIAIRE
C   ATP    : VECTEUR AUXILIAIRE
C   Z      : VECTEUR AUXILIAIRE
C   X      : VECTEUR AUXILIAIRE
C
C   PARAMETRES DE SORTIE:
C   ---------------------
C   B      : LE TABLEAU B EST ECRASE PAR LES SOLUTIONS
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION RKNORM,ALPHAK,BETAK,R0R,R0AG,PROSCD
      DOUBLE PRECISION A(*),B(NDSM,*),B0(NDSM,*),R1(*),R2(*),P1(*),P2(*)
     &,AP(*),ATP(*),Z(*),X(*),CA(*)
      DIMENSION MAT4(*),MAT5(*),MAC4(*),MAC5(*),MAC7(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/NX(29),IMPRE,IFILL(3)
C
C     INITIALISATIONS DES CONSTANTES
C     ------------------------------
C
      IMPR1  = IABS(IMPRE)
      ITEMAX = NTDL / 5
      NCODSA = -1
C
C    BOUCLE SUR LES NDSM SYSTEMES A RESOUDRE
C    ---------------------------------------
C
       DO 11 J=1,NDSM
C
C    INITIALISATIONS
C    ---------------
C
   13    DO 9 I=1,NTDL
         Z(I)= B(J,I)
         IF(INITB0.NE.0) GOTO 7
         X(I) = 0.D0
         GOTO 9
    7    X(I) = B0(J,I)
    9    CONTINUE
C
C     (R) = (B) - ((A)) * (B0)
C     (G) = (B) - ((A)) * (B0)
C     (U) = (B) - ((A)) * (B0)
C     ------------------------
C
         CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,A,X,AP)
         CALL CL2VED(NTDL,1.D0,Z,-1.D0,AP,ATP)
         CALL DGRA2D(NTDL,MAC4,MAC5,CA,MAC7,ATP,R1)
         DO 30 I=1,NTDL
         R2(I)=R1(I)
         P1(I)=R1(I)
         P2(I)=R1(I)
   30    CONTINUE
C
         RKNORM=PROSCD(R1,R1,NTDL)
         R0R=RKNORM
C
         K = 0
         EPS1 = EPS * EPS * RKNORM
         IF(IMPR1.GE.3) WRITE (IMPRIM,1002) J,RKNORM,ITEMAX
         IF(RKNORM .NE. 0.) GOTO 8
         IF(INITB0 .EQ. 0 ) GOTO 10
         INITB0 = 0
         GOTO 13
C
C      ITERATIONS DE L'ALGORITHME
C      --------------------------
C
    8       K = K + 1
C
C           ALPHAK  = ( R0 , R ) / ( R0 , (A) * G )
C           ---------------------------------------
C
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,A,R2,ATP)
            CALL DGRA2D(NTDL,MAC4,MAC5,CA,MAC7,ATP,AP)
            R0AG = PROSCD(R1,AP,NTDL)
            ALPHAK = R0R / R0AG
C
C           (H) =  (U) -  ALPHAK * ((A)) * (G)
C           (X) =  (X) +  ALPHAK * ( U + H )
C           ----------------------------------
C
            DO 21 I=1,NTDL
            AP(I)=P1(I)-ALPHAK*AP(I)
            ATP(I)=P1(I)+AP(I)
   21       X(I)=X(I)+ALPHAK*ATP(I)
C
C           (R) = (R) - ALPHAK * ((A)) * ( U + H )
C           --------------------------------------
C
            CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,A,ATP,Z)
            CALL DGRA2D(NTDL,MAC4,MAC5,CA,MAC7,Z,ATP)
            DO 22 I=1,NTDL
   22       P2(I)=P2(I)-ALPHAK*ATP(I)
C
C           RKNORME = ( R , R )
C           -------------------
C
            RKNORM = PROSCD(P2,P2,NTDL)
C
C           TEST D'ARRET DES ITERATIONS
C           ---------------------------
C
            IF(RKNORM.LE.EPS1) GO TO 10
            IF(IMPR1.GE.4) WRITE (IMPRIM,1005) K,RKNORM,EPS1
C
C           TEST D'ARRET DU PROGRAMME
C           -------------------------
C
            IF(K.GE.ITEMAX) GO TO 12
            IF(IMPR1.GE.7) WRITE (IMPRIM,1004) (I,X(I),I=1,10)
C
C           BETAK =  ( R0 , RK+1 ) / ( RO , RK )
C           ------------------------------------
C
            BETAK = 1.D0 / R0R
            R0R = PROSCD(R1,P2,NTDL)
            BETAK = BETAK * R0R
C
C           (U) = (R) + BETAK * (H)
C           (G) = (U) + BETAK * ( BETAK * G + H )
C           -------------------------------------
C
            DO 23 I=1,NTDL
            P1(I)=P2(I)+BETAK*AP(I)
   23       R2(I)=P1(I)+BETAK*(BETAK*R2(I)+AP(I))
            GO TO 8
C
C     FIN DE LA BOUCLE SUR LES ITERATIONS DE L'ALGORITHME
C     ---------------------------------------------------
C
   10    CALL AMATBD(NCODSA,NTDL,MAT4,MAT5,A,X,AP)
         DO 14 I=1,NTDL
         R1(I)=B(J,I)-AP(I)
         B(J,I) = X(I)
   14    CONTINUE
         RKNORM=PROSCD(R1,R1,NTDL)
         RKNORM=DSQRT(RKNORM)
      IF(IMPR1.GE.2) WRITE (IMPRIM,1000) J,K,RKNORM
      IF(IMPR1.GE.8) WRITE (IMPRIM,1003) J,(I,X(I),I=1,NTDL)
   11 CONTINUE
      RETURN
C
   12 WRITE (IMPRIM,1001) ITEMAX
C
C1000 FORMAT(' NB OF ITERATIONS OF',I5,'-EME SYSTEME=',I7,              #GB
C    S ' NORME DU RESIDU',G13.6)                                        #GB
C1001 FORMAT(' ERROR DGRA1D : NO CONVERGENCE AFTER',I8,' ITERATIONS'/)  #GB
C1002 FORMAT(' SYSTEM NO',I8/1X,130('-')/                               #GB
C    &,' RKNORM=',G13.6,' ITEMAX=',I5)                                  #GB
C1003 FORMAT(' SOLUTION OF ',I5,'-EME SYSTEM'/1X,130('-')/              #GB
C    &5(' X(',I5,')=',G14.7))                                           #GB
C1004 FORMAT(5(' X(',I5,')=',G14.7))                                    #GB
C1005 FORMAT(' ITERATION',I5,' L2 NORME RESIDU=',                       #GB
C    &G13.6,' EPS1 =',G13.6)                                            #GB
C
 1000 FORMAT(' NB D ITERATIONS DU',I5,'-EME SYSTEME=',I7,               #F
     S ' NORME DU RESIDU',G13.6)                                        #F
 1001 FORMAT(' ERREUR DGRA1D : NON CONVERGENCE APRES',I8,' ITERATIONS'/)#F
 1002 FORMAT(' SYSTEME NO',I8/1X,130('-')/                              #F
     &,' RKNORM=',G13.6,' ITEMAX=',I5)                                  #F
 1003 FORMAT(' SOLUTION DU ',I5,'-EME SYSTEME'/1X,130('-')/             #F
     &5(' X(',I5,')=',G14.7))                                           #F
 1004 FORMAT(5(' X(',I5,')=',G14.7))                                    #F
 1005 FORMAT(' ITERATION',I5,' NORME L2 RESIDU=',                       #F
     &G13.6,' EPS1 =',G13.6)                                            #F
C
      STOP
      END
