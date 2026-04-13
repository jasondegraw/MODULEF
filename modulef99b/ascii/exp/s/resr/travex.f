       SUBROUTINE TRAVEX(N,ADRESS,INTERN,ELINIT,ELMODF,TRAVSC,I)
C *****************************************************************
C      TRAVEX:
C             CALCUL DES COEFFICIENTS B'(I,J) POUR TOUS LES J
C             INTERNES COMPRIS ENTRE PROFIL(I) ET I
C      DONNEES :
C              N ENTIER;NBRE DE DEGRES DE LIBERTES
C              ADRESS(1:N+1) TABLEAU ENTIER ADRESS(1)=0
C                                           ADRESS(I+1) ADRESSE DANS
C                            ELINIT/ELMODF DU COEFFICIENT DIAGONAL I
C              INTERN(1:N) TABLEAU LOGIQUE VRAI SI LE D.L. EST INTERNE
C              ELINIT(1:ADRESS(N+1)) TABLEAU REEL ;CONTIENT LES
C              COEFFICIENTS DE LA MATRICE
C              I ENTIER;NUMERO DE LA LIGNE EXTERNE MODIFIEE PAR TRAVEX
C      DONNEES MODIFIEES
C              ELMODF(1:ADRESS(N+1)) TABLEAU REEL ;CONTIENT LES COEF
C              DE LA FACTORISEE
C      TABLEAU DE TRAVAIL : TRAVSC(1:LTRAV) TABL. REEL;CONTIENDRA
C                     A I FIXE LES TERMES L(I,K)*D(K,K) K VARIANT DE 1
C                         A I-1 /INTERN(K) VRAI
C      DEBUT
        INTEGER N,ADRESS(*),I
        REAL ELINIT(*),ELMODF(*),TRAVSC(*)
        LOGICAL INTERN(*)
        INTEGER P,ADM0,J,T,T1,T2,ADM,R
        DOUBLE PRECISION PSI,PSJ
        ADM0=ADRESS(I)
        P=ADM0-ADRESS(I+1)+1+I
        PSI=0.D0
        ADM=ADM0+1
        J=P
        T1=0
C     TANT QUE J < = I REPETER        (1)
    2   IF(J.GT.I) GOTO 1
             IF(.NOT.INTERN(J)) GOTO 3
             PSJ=0.D0
             CALL PROSWR(I,J,P,N,ELMODF,ADRESS,TRAVSC,INTERN,R,T1,T2,PSJ
     +)
             T=T2
             T1=T
             TRAVSC(T)=ELINIT(ADM)-PSJ
             ELMODF(ADM)=TRAVSC(T)/ELMODF(R)
C             PSI=PSI+TRAVSC(T)*ELMODF(ADM)      OPTIM
             ADM=ADM+1
             GOTO 4
    3              ELMODF(ADM)=ELINIT(ADM)
                   ADM=ADM+1
    4        CONTINUE
        J=J+1
        GOTO 2
    1   CONTINUE
C     FIN TANT QUE J
        END
