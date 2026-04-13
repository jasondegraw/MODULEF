       SUBROUTINE ELEPLD(N,INTERN,ELINIT,ELMODF,TRAVSC,I)
C *****************************************************************
C      ELEPLD:
C             CALCUL DES COEFFICIENTS B'(I,J) POUR TOUS LES J
C             INTERNES COMPRIS ENTRE 1 ET I/I EXTERNE
C
C *******************************************************************
C  DONNEES :
C           N    ENTIER;NBRE DE DEGRES DE LIBERTES
C           INTERN(1:N) TABLEAU LOGIQUE VRAI SI LE D.L. EST INTERNE
C              N.B.LES SECONDS MEMBRES SONT CONSIDEREES COMME NBSM
C                  LIGNES DE TYPE EXTERNES
C           ELINIT(1:N*(N+1)/2)   TABLEAU REEL;CONTIENT LES COEFFICIENTS
C              DE LA MATRICE RANGES SUIVANT LE MODE SYMETRIQUE PLEIN
C           I   ENTIER N0 DE LA LIGNE DE ELMODF CALCULEE(EXTERNE)
C
C RESULTAT :
C              ELMODF(1:N*(N+1)/2) MEME TYPE ET MEME MODE DE RANGEMENT
C              QUE ELINIT COEFFICIENTS DE LA FACTORISEE
C
C      TABLEAU DE TRAVAIL : TRAVSC(1:LTRAV) TABLEAU REEL;CONTIENDRA
C                     A I FIXE LES TERMES L(I,K)*D(K,K) K VARIANT DE 1
C                         A I-1 /SI INTERN(K)
C                         LTRAV DOIT ETRE AU MOINS EGAL AU NOMBRE DE
C                         DEGRES DE LIBERTE INTERNES
C *********************************************************************
C      DEBUT
        INTEGER N,I
        DOUBLE PRECISION ELINIT(*),ELMODF(*),TRAVSC(*)
        LOGICAL INTERN(*)
        INTEGER ADM0,J,T,T1,T2,ADM,R
        DOUBLE PRECISION PSI,PSJ
        ADM0=I*(I-1)/2
        PSI=0.D0
        ADM=ADM0+1
        J=1
        T1=0
C     TANT QUE J < = I REPETER         (1)
    2   IF(J.GT.I) GOTO 1
             IF(.NOT.INTERN(J)) GOTO 3
             PSJ=0.D0
             CALL PROPLD(J,N,ELMODF,TRAVSC,INTERN,R,T1,T2,PSJ)
             T=T2
             T1=T
             TRAVSC(T)=ELINIT(ADM)-PSJ
             ELMODF(ADM)=TRAVSC(T)/ELMODF(R)
C             PSI=PSI+TRAVSC(T)*ELMODF(ADM)    OPTIM
             ADM=ADM+1
             GOTO 4
    3              ELMODF(ADM)=ELINIT(ADM)
                   ADM=ADM+1
    4        CONTINUE
        J=J+1
        GOTO 2
C     FIN TANT QUE J                   (1)
C
    1   CONTINUE
        END
