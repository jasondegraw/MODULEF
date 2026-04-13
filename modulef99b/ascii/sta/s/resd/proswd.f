      SUBROUTINE PROSWD(I,J,P,N,ELMODF,ADRESS,V,INTERN,R,T1,T2,PSJ)
C     PROSWD EFFECTUE LE PRODUIT SCALAIRE DES T1 VALEURS STOCKEES DANS
C     LE TABLEAU V AVEC LES L(J,K) K VARIANT DE P(J) A J-1
C DONNEES :
C         I ENTIER;V CONTIENT LES L(I,K)*D(K)
C         J ENTIER ;NO DE LA LIGNE DONT ON FAIT LE PRODUIT SCALAIRE
C                    AVEC V
C         P   '    ;NO DU 1ER D.L. DE LA LIGNE I(PROFIL)
C         N '      ; NBRE DE D.L.
C         ELMODF(1:ADRESS(N+1)) TAB.ENTIER;COEFF DE LA FACTORISEE
C         V(1:  )                '   REEL COEF L(I,K)*D(K)
C         ADRESS(1:N+1)          ''  ENTIER ADRESSE DANS ELMODF DES
C                                  COEF DIAGONAUX
C         T1 ENTIER;NBRE DE VALEURS STOCKEES DANS V
C RESULTATS :
C           R ENTIER;ADRESSE DANS ELMODF DU COEF DIAG DE LA LIGNE J
C           PSJ REEL ;PRODUIT SCALAIRE
C           T2 ENTIER;INDICE DE LA PROCHAINE VALEUR DE V QUI SERA CALCUL
C                EE DANS TRAVID
C
C  DECLARATION DES OBJETS
C
C  DEBUT
C DECLARATION DES VARIABLES INTERMEDIAIRES
      INTEGER J,P,N,R,T1,T2,ADRESS(*),I
      DOUBLE PRECISION ELMODF(*),V(*)
      DOUBLE PRECISION PSJ
      LOGICAL INTERN(*)
      INTEGER ADM0,ADM,Q,DECAL,T,K,J1
C
      ADM0=ADRESS(J)
      Q=ADM0-ADRESS(J+1)+J+1
      PSJ=0.D0
      IF(Q.GT.P) GOTO 1
C     LE PRODUIT SCALAIRE EST EFFECTUE A PARTIR DE P:MAX DE P ET Q
C     PAS DE DECALAGE DANS V
      T=1
      ADM=1+ADM0+P-Q
      K=P
C
C             TANT QUE K INF A J REPETER (1)
   11         IF(K.GE.J) GOTO 2
                   IF(.NOT.INTERN(K)) GOTO 3
                   PSJ=PSJ+ELMODF(ADM)*V(T)
                   ADM=ADM+1
                   T=T+1
                   GOTO 12
    3         ADM=ADM+1
   12         K=K+1
              GOTO 11
C             FIN TANT QUE K INF A J     (1)
    2   GOTO 10
C      Q:PROFIL(J) EST PLUS GRAND QUE P ON SAUTE DECAL TERMES DANS V
C
    1   DECAL=0
C
C     TANT QUE K INF OU EGAL A Q-1 REPETER (2)
         K=P
    5    IF(K.GE.Q) GOTO 4
           IF(INTERN(K)) DECAL=DECAL+1
         K=K+1
         GOTO 5
C     FIN TANT QUE K                       (2)
C
    4    T=DECAL+1
         ADM=ADM0+1
         K=Q
C        TANT QUE K INF A J REPETER         (3)
   14    IF (K.GE.J) GOTO 10
              IF(.NOT.INTERN(K)) GOTO 6
              PSJ=PSJ+ELMODF(ADM)*V(T)
              T=T+1
              ADM=ADM+1
              GOTO 13
    6         ADM=ADM+1
   13    K=K+1
C        FIN TANT QUE                        (3)
         GOTO 14
C  FIN DU SI Q.GT.P
   10    CONTINUE
         R=ADM
         T2=T
         END
