      SUBROUTINE CAPPLD(ELMODF,INTERN,N,I,J,V,LTRAVI,PS)
C ********************************************************************
C     CAPPLD:EFFECTUE LE PRODUIT SCALAIRE DE V AVEC LES TERMES
C            B'(J,K) ET B'(K,J) J EXTERNE FIXE K VARIANT DE 1
C            A N,K INTERNE
C ********************************************************************
C     DONNEES
C            N ENTIER;NOMBRE DE DEGRES DE LIBERTES DU SYSTEME
C            INTERN(1:N)   TABLEAU LOGIQUE;INTERN(I) EST VRAI SI LE
C                                 DEGRE DE LIBERTE I EST A ELIMINER
C            ELMODF(1:N*(N+1)/2 TABLEAU REEL CONTIENT LES COEFFICIENT
C                                  S DE LA MATRICE FACTORISEE SUIVANT LE
C                                  MODE 'SYMETRIQUE-PLEIN'
C            I ENTIER (CALCUL DE C'(I,J)=C(I,J)-PS)
C            J ENTIER (CALCUL DE C'(I,J)=C(I,J)-PS)
C            V(1:LTRAVI) TABLEAU REEL
C                        CONTIENT LES TERMES B(I,K)*D(K)ET B(K,I)*D(K)
C            LTRAVI ENTIER
C
C     RESULTATS
C          PS REEL; PRODUIT SCALAIRE DES L(I,P)*D(P)*L(J,P),P INTERNE,<J
C
C
C **********************************************************************
C DECLARATION DES OBJETS DE LA SEQUENCE D APPEL
C  DEBUT
C   VARIABLES INTERMEDIAIRES
      INTEGER N,I,LTRAVI,J
      LOGICAL INTERN(*)
      DOUBLE PRECISION ELMODF(*),V(*)
      DOUBLE PRECISION PS
      INTEGER ADV,ADL,K,R
C
      PS=0.D0
      ADV=0
      ADL=J*(J-1)/2
      K=1
C
C     TANT QUE K<J REPETER            (1)
    8    IF(K.GE.J) GOTO 6
         ADL=ADL+1
              IF(.NOT.INTERN(K)) GOTO 7
              ADV=ADV+1
              PS=PS+V(ADV)*ELMODF(ADL)
    7         CONTINUE
         K=K+1
         GOTO 8
C     FIN TANT QUE K                   (1)
C        K=J TANTQUE K<OU=N REPETER    (2)
    6    IF(K.GT.N) GOTO 9
              IF(.NOT.INTERN(K)) GOTO 10
                  ADV=ADV+1
                  ADL=K*(K-1)/2+J
                  PS=PS+V(ADV)*ELMODF(ADL)
   10         K=K+1
              GOTO 6
C            FIN TANT QUE K            (2)
    9 RETURN
      END
