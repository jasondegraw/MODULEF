       SUBROUTINE ELISND(N,ADRESS,ELINIT,ELMODF,TRAVSC)
C **********************************************************************
C      ELISND:FACTORISATION A=L.D.TL
C      DONNEES :
C              N ENTIER;NBRE DE DEGRES DE LIBERTES
C              ADRESS(1:N+1) TABLEAU ENTIER ADRESS(1)=0
C                                           ADRESS(I+1) ADRESSE DANS
C                            ELINIT/ELMODF DU COEFFICIENT DIAGONAL I
C              ELINIT(1:ADRESS(N+1)) TABLEAU REEL; COEFFICIENTS DE A
C              STOCKES SUIVANT LE MODE 'SYMETRIQUE/PROFIL'
C      RESULTAT :
C              ELMODF(1:ADRESS(N+1)) TABLEAU REEL;COEFFICIENTS DE L ET D
C              MEME STOCKAGE QUE ELINIT
C      TABLEAU DE TRAVAIL : TRAVSC(1:LTRAV) TABLEAU REEL;CONTIENDRA
C                     A I FIXE LES TERMES L(I,K)*D(K) K VARIANT DE P(I)
C                         A I-1 /INTERN(K) VRAI
C                     LTRAV DOIT EGAL A MAX(I-P(I)) I DE 1 A N
C                                             P(I)=PROFIL DE I
C
C VERSION DOUBLE PRECISION
C
C
C **********************************************************************
C      DEBUT
        INTEGER N,ADRESS(*)
        DOUBLE PRECISION ELINIT(*),ELMODF(*),TRAVSC(*)
        INTEGER P,ADM0,J,T,T1,T2,ADM,R
        DOUBLE PRECISION PSI,PSJ
        DOUBLE PRECISION EPS,ABSOL
        DATA EPS/10.D-10/
 1001   FORMAT(1X,'/DEGRE DE LIBERTE N0/',I6)
 1002   FORMAT(1X,'/VALEUR ABSOLUE DU TERME DIAGONAL/',E13.6)
        IMPRIM = IINFO('I')
        DO 1000 I=1,N
        ADM0=ADRESS(I)
        P=ADM0-ADRESS(I+1)+1+I
        PSI=0.D0
        ADM=ADM0+1
        J=P
        T1=0
C     TANT QUE J < = I-1 REPETER (1)
    2   IF(J.GE.I) GOTO 1
             PSJ=0.D0
C            CALCUL DE PSJ=SOMME POUR K VARIANT DE MAX(P(I),P(J)) A J-1
C            DES L(I,K)*D(K)*L(J,K)
             CALL PROSND(I,J,P,N,ELMODF,ADRESS,TRAVSC,R,T1,T2,PSJ)
             T=T2
             T1=T
             TRAVSC(T)=ELINIT(ADM)-PSJ
             ELMODF(ADM)=TRAVSC(T)/ELMODF(R)
C            PSI=SOMME POUR K VARIANT DE P(I) A I-1 DE D(K)*L(I,K)**2
             PSI=PSI+TRAVSC(T)*ELMODF(ADM)
             ADM=ADM+1
             J=J+1
             GOTO 2
C     FIN TANT QUE J              (1)
    1       CONTINUE
C
C   CALCUL DU TERME DIAGONAL
        ELMODF(ADM)=ELINIT(ADM)-PSI
        ABSOL=DABS(ELMODF(ADM))
        IF(ABSOL.GT.EPS) GOTO 1000
        WRITE(IMPRIM,1001) I
        WRITE(IMPRIM,1002) ABSOL
        GOTO 5
 1000  CONTINUE
    5  RETURN
       END
