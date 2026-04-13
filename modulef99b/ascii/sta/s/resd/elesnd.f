       SUBROUTINE ELESND(NI,ADRESS,ELINIT,ELMODF,TRAVSC,NE)
C ******************************************************************
C      ELESND EFFECTUE LES INVERSIONS B'=D(-1).L(-1).B
C                                     FI'=D(-1).L(-1).FI
C      DONNEES :
C              NI ENTIER;NOMBRE DE DEGRES DE LIBERTES INTERNES
C              NE ENTIER;NOMBRE DE D.L. EXTERNES (SECONDS MEMBRES INCLUS
C              ADRESS(1:N+1) TABLEAU ENTIER ADRESS(1)=0
C                                           ADRESS(I+1) ADRESSE DANS
C                            ELINIT/ELMODF DU COEFFICIENT DIAGONAL I
C              ELINIT(1:ADRESS(N+1)) TABLEAU REEL ;COEFFICIENTS DE A
C              TB C F
C      DONNEES MODIFIEES
C              ELMODF(1:ADRESS(N+1)) TABLEAU REEL ;EN DONNEES
C              L D TB F C
C                                                  EN RESULTAT
C             L D TB'FI' FE C
C      TABLEAU DE TRAVAIL : TRAVSC(1:LTRAV) TABL. REEL;CONTIENDRA
C                     A I FIXE LES TERMES L(I,K)*D(K,K) K VARIANT DE 1
C                         A I-1 /INTERN(K) VRAI
C
C VERSION DOUBLE PRECISION
C
C *********************************************************************
C      DEBUT
        INTEGER NI,ADRESS(*),NE
        DOUBLE PRECISION ELINIT(*),ELMODF(*),TRAVSC(*)
        INTEGER P,ADM0,J,T,T1,T2,ADM,R,N1,I,NEE
        DOUBLE PRECISION PSJ
        N1=NI+1
        NEE=NI+NE
        DO 1000 I=N1,NEE
        ADM0=ADRESS(I)
        P=ADM0-ADRESS(I+1)+1+I
        ADM=ADM0+1
        J=P
        T1=0
C       TANT QUE J < = NI REPETER (1)
    2   IF(J.GT.NI) GOTO 1
             PSJ=0.D0
             CALL PROSND(I,J,P,NI,ELMODF,ADRESS,TRAVSC,R,T1,T2,PSJ)
             T=T2
             T1=T
             TRAVSC(T)=ELINIT(ADM)-PSJ
             ELMODF(ADM)=TRAVSC(T)/ELMODF(R)
             ADM=ADM+1
             J=J+1
             GOTO 2
C        FIN TANT QUE J           (1)
C
C J=NI+1  TANT QUE J< = I REPETER    (2)
    1   IF(J.GT.I) GOTO 1000
          ELMODF(ADM)=ELINIT(ADM)
          ADM=ADM+1
          J=J+1
          GOTO 1
C         FIN TANT QUE                (2)
 1000        CONTINUE
        END
