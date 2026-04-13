      SUBROUTINE CAVPLD(ELMODF,INTERN,N,I,TRAVSC,LTRAVI)
C ****************************************************************
C     CAVPLD:POUR TOUT I D.L. EXTERNE STOCKAGE DANS TRAVSC DES
C            TERMES B'(I,K)*D(K) ET B'(K,I)*D(K) K VARIANT DE
C            1 A N,K INTERNE
C ****************************************************************
C
C     DONNEES
C            N ENTIER;NOMBRE DE DEGRES DE LIBERTES DU SYSTEME
C            INTERN(1:N)   TABLEAU LOGIQUE;INTERN(I) EST VRAI SI LE
C                                 DEGRE DE LIBERTE I EST A ELIMINER
C            ELMODF(1:N*(N+1)/2) TABLEAU REEL CONTIENT LES COEFFICIENT
C                                  S DE LA MATRICE FACTORISEE SUIVANT LE
C                                  MODE 'SYMETRIQUE-PLEINE'
C            I ENTIER DESIGNE LE D.L. CORRESPONDANT A LA LIGNE DE C'
C            CALCULEE
C     RESULTATS
C     TRAVSC(1:LTRAVI) CONTIENT LES TERMES L(I,K)*D(K)ET L(K,I)*D(K)
C                                     K INTERNES,<I
C     LTRAVI ENTIER NBRE DE TERMES DANS TRAVSC
C DECLARATION DES OBJETS DE LA SEQUENCE D APPEL
C  DEBUT
C   VARIABLES INTERMEDIAIRES
      INTEGER N,I,LTRAVI
      LOGICAL INTERN(*)
      DOUBLE PRECISION ELMODF(*),TRAVSC(*)
      INTEGER ADD,ADL,K
      ADD=1
      ADL=I*(I-1)/2
      K=1
      LTRAVI=0
C
C    CALCUL DES L(I,K)*D(K) K INTERNE K<I
C    TANT QUE K<I REPETER
    3 IF(K.GE.I) GOTO 1
         ADL=ADL+1
         ADD=ADD+1
         IF(.NOT.INTERN(K)) GOTO 2
              LTRAVI=LTRAVI+1
              TRAVSC(LTRAVI)=ELMODF(ADL)*ELMODF(ADD*(ADD-1)/2)
    2    CONTINUE
         K=K+1
         GOTO 3
C
C          STOCKAGE DES L(K,I)*D(K)DANS TRAVSC
C OMMENT.  K=I TANT QUE K<OU=N REPETER
C
    1      IF(K.GT.N) GOTO 4
               ADD=ADD+1
               IF(.NOT.INTERN(K)) GOTO 5
                     LTRAVI=LTRAVI+1
                     ADL=K*(K-1)/2+I
                     TRAVSC(LTRAVI)=ELMODF(ADL)*ELMODF(ADD*(ADD-1)/2)
    5       CONTINUE
            K=K+1
C FIN TANT QUE K
            GOTO 1
    4    RETURN
      END
