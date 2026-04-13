      SUBROUTINE CALPSD(ELMODF,ADRESS,INTERN,N,I,P,J,Q,V,LTRAVI,PS)
C ********************************************************************
C     CALPSD:EFFECTUE LE PRODUIT SCALAIRE DE V AVEC LES TERMES
C            B'(J,K) ET B'(K,J) J EXTERNE FIXE K VARIANT DE PROFIB'(J)
C            A N K INTERNE
C ********************************************************************
C     DONNEES
C            N ENTIER;NOMBRE DE DEGRES DE LIBERTES DU SYSTEME
C            ADRESS(1:N+1) TABLEAU ENTIER ;ADRESS(1)=0
C                                          ADRESS(I+1)=ADRESSE DANS
C                          LE TABLEAU ELMODF DU COEFFICIENT DIAGONAL
C                          DU IEME DEGRE DE LIBERTE
C            INTERN(1:N)   TABLEAU LOGIQUE;INTERN(I) EST VRAI SI LE
C                                 DEGRE DE LIBERTE I EST A ELIMINER
C            ELMODF(1:ADRESS(N+1)) TABLEAU REEL CONTIENT LES COEFFICIENT
C                                  S DE LA MATRICE FACTORISEE SUIVANT LE
C                                  MODE 'SYMETRIQUE-PROFIL'
C       I ENTIER DESIGNE LE D.L. COURANT(EXTERNE)
C       P ENTIER ;PROFIL(I)I.E. +PETIT ENTIER T.Q.B'(I,P)=/0.
C       J ENTIER DESIGNE LE D.L. COURANT(EXTERNE)
C       Q ENTIER ;PROFIL(J)I.E. +PETIT ENTIER T.Q.B'(J,P)=/0.
C
C     RESULTATS
C     PS REEL; PRODUIT SCALAIRE DE V AVEC LES B'(J,P) ET B'(P,J)
C
C     TABLEAUX INTERMEDIAIRES
C  V(1:LTRAVI) CONTIENT LES TERMES B'(I,K)*D(K,K)ET B'(K,I)*D(K,K)
C ********************************************************************
C
C DECLARATION DES OBJETS DE LA SEQUENCE D APPEL
C  DEBUT
C   VARIABLES INTERMEDIAIRES
      INTEGER N,ADRESS(*),I,P,LTRAVI,J,Q
      LOGICAL INTERN(*)
      DOUBLE PRECISION ELMODF(*),V(*)
      DOUBLE PRECISION PS
      INTEGER ADV,ADL,K,R,DECAL,D
C  SI P<Q LE PRODUIT SCALAIRE S EFFECTUE A PARTIR DE Q => CALCUL DE L EN
C  TIER DECAL:NOMBRE DE D.L. INTERNES >OU= P ET<Q
C
      PS=0.
      IF(P.LT.Q) GOTO 1
         DECAL=0
         D=P-Q
         K=P
         GOTO 2
    1 D=0
      DECAL=0
      K=P
C
C    TANT QUE K<Q REPETER  (1)
C
    3 IF(K.GE.Q) GOTO 2
         IF(.NOT.INTERN(K)) GOTO 5
         DECAL=DECAL+1
    5 CONTINUE
      K=K+1
      GOTO 3
    2 CONTINUE
C    FIN TANT QUE          (1)
C
C OMMENT.  K=MAX(P,Q) DECAL EST CALCULE
      ADV=DECAL
      ADL=ADRESS(J)+D
C
C     TANT QUE K<J REPETER   (2)
    8    IF(K.GE.J) GOTO 6
         ADL=ADL+1
              IF(.NOT.INTERN(K)) GOTO 7
              ADV=ADV+1
              PS=PS+V(ADV)*ELMODF(ADL)
    7    K=K+1
         GOTO 8
C    FIN TANT QUE            (2)
C
C OMMENT. K=J TANT QUE K<OU=N REPETER  (3)
    6    IF(K.GT.N) GOTO 9
              IF(.NOT.INTERN(K)) GOTO 10
              R=K+1+ADRESS(K)-ADRESS(K+1)
C             R EST LE 'PROFIL' DE K,3 CAS SONT A ENVISAGER (J<OU=I)
C             1ER:R<OU=J<OU=I ALORS B'(K,J)=/0.
C             2EME J<R<OU=I ALORS B'(K,J)=0. MAIS B'(K,I)=/0. OR
C             V(ADV)=B'(K,I)*D(K)=>ADV:=ADV+1
C             3EME J<=I<R ALORS B'(K,J) ET B'(K,I) SONT NULS=>K:=K+1
C
                  IF(R.GT.J) GOTO 11
                  ADV=ADV+1
                  ADL=ADRESS(K+1)+J-K
                  PS=PS+V(ADV)*ELMODF(ADL)
                  GOTO 10
   11                  IF(R.GT.I) GOTO 12
                       ADV=ADV+1
   12                  CONTINUE
   10            CONTINUE
              K=K+1
              GOTO 6
C     FIN TANT QUE          (3)
    9 RETURN
      END
