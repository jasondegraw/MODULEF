      SUBROUTINE CALVED(ELMODF,ADRESS,INTERN,N,I,P,TRAVSC,LTRAVI)
C ****************************************************************
C CALVED:POUR TOUT I D.L. EXTERNE STOCKAGE DANS TRAVSC DES
C       TERMES B'(I,K)*D(K) ET B'(K,I)*D(K) K VARIANT DE
C       PROFIL(I) A N,K INTERNE
C ****************************************************************
C
C     DONNEES
C            N ENTIER;NOMBRE DE DEGRES DE LIBERTES DU SYSTEME
C                     (SECONDS INCLUS)
C            ADRESS(1 :N+1) TABLEAU ENTIER ;ADRESS(1)=0
C                                          ADRESS(I+1)=ADRESSE DANS
C                          LE TABLEAU ELMODF DU COEFFICIENT DIAGONAL
C                          DU IEME DEGRE DE LIBERTE
C            INTERN(1:N)   TABLEAU LOGIQUE;INTERN(I) EST VRAI SI LE
C                                 DEGRE DE LIBERTE I EST A ELIMINER
C            ELMODF(1:ADRESS(N+1)) TABLEAU REEL CONTIENT LES COEFFICIENT
C                                  S DE LA MATRICE FACTORISEE SUIVANT LE
C                                  MODE 'SYMETRIQUE-PROFIL'
C  I ENTIER DESIGNE LE D.L. COURANT(EXTERNE)
C  P ENTIER ;PROFIL(I)I.E. +PETIT ENTIER T.Q.B(I,P)=/0.
C     TABLEAUX INTERMEDIAIRES
C  TRAVSC(1:LTRAVI) CONTIENT LES TERMES B(I,K)*D(K)ET B(K,I)*D(K)
C
C DECLARATION DES OBJETS DE LA SEQUENCE D APPEL
C  DEBUT
C   VARIABLES INTERMEDIAIRES
      INTEGER N,ADRESS(*),I,P,LTRAVI
      LOGICAL INTERN(*)
      DOUBLE PRECISION ELMODF(*),TRAVSC(*)
      INTEGER ADD,ADL,K,Q
      ADD=P
      ADL=ADRESS(I)
      K=P
      LTRAVI=0
C
C    CALCUL DES B(I,K)*D(K) K INTERNE K<I
C    TANT QUE K<I REPETER (1)
    3 IF(K.GE.I) GOTO 1
         ADL=ADL+1
         ADD=ADD+1
         IF(.NOT.INTERN(K)) GOTO 2
              LTRAVI=LTRAVI+1
              TRAVSC(LTRAVI)=ELMODF(ADL)*ELMODF(ADRESS(ADD))
    2    K=K+1
         GOTO 3
C          FIN TANT QUE    (1)
C         K=I TANT QUE K<OU=N REPETER  (2)
C
C          STOCKAGE DES B(K,I)*D(K)DANS TRAVSC
    1      IF(K.GT.N) GOTO 4
               ADD=ADD+1
               IF(.NOT.INTERN(K)) GOTO 5
               Q=K+1+ADRESS(K)-ADRESS(K+1)
C              PROFIL(K)>I => B(K,I)=0.
               IF(Q.GT.I) GOTO 6
                     LTRAVI=LTRAVI+1
                     ADL=ADRESS(K+1)+I-K
                     TRAVSC(LTRAVI)=ELMODF(ADL)*ELMODF(ADRESS(ADD))
    6          CONTINUE
    5       K=K+1
C FIN TANT QUE                   (2)
C
            GOTO 1
    4    RETURN
      END
