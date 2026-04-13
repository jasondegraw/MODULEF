      SUBROUTINE PROSND(I,J,P,N,ELMODF,ADRESS,V,R,T1,T2,PSJ)
C *********************************************************************
C PROSND:PRODUIT SCALAIRE DES L(I,K)*D(K) STOCKES DANS V
C        AVEC LES L(J,K) K VARIANT DE MAX(P(J),P(I))
C        A INF(NI,I-1)
C DONNEES :
C         I ENTIER;
C         J ENTIER ;NO DE LA LIGNE DONT ON FAIT LE PRODUIT SCALAIRE
C                    AVEC V
C         P   '    ;NO DU 1ER D.L. DE LA LIGNE I(PROFIL)
C         N '      ; NBRE DE D.L. INTERNES
C         ELMODF(1:ADRESS(N+1)) TAB.ENTIER;COEFF DE LA FACTORISEE
C         V(1:  )                '   REEL COEF L(I,K)*D(K)
C         ADRESS(1:N+1)          ''  ENTIER ADRESSE DANS ELMODF DES
C                                  COEF DIAGONAUX
C         T1 ENTIER;NBRE DE VALEURS STOCKEES DANS V
C RESULTATS :
C           R ENTIER;ADRESSE DANS ELMODF DU COEF DIAG DE LA LIGNE J
C           PSJ REEL ;PRODUIT SCALAIRE
C           T2 ENTIER;INDICE DE LA DERNIERE VALEUR DE V UTILISEE POUR
C                      CALCULER PSJ
C
C VERSION DOUBLE PRECISION
C
C *******************************************************************
C  DECLARATION DES OBJETS DE LA SEQUENCE D'APPEL
C
C  DEBUT
C DECLARATION DES VARIABLES INTERMEDIAIRES
      INTEGER J,P,N,R,T1,T2,ADRESS(*),I
      DOUBLE PRECISION ELMODF(*),V(*)
      DOUBLE PRECISION PSJ
      INTEGER ADM0,ADM,Q,DECAL,T,K,J1
C
      ADM0=ADRESS(J)
      Q=ADM0-ADRESS(J+1)+J+1
      PSJ=0.D0
C LE PRODUIT SCALAIRE DES L(I,K)*D(K) ET L(J,K) S EFFECTUE A PARTIR
C  DE MAX DE P,Q
C
      IF(Q.GT.P) GOTO 3
C     SI Q.LE.P ALORS
      DECAL=0
      ADM=ADM0+1+P-Q
      K=P
      GOTO 4
C     SINON
    3     DECAL=Q-P
          ADM=ADM0+1
          K=Q
    4     T=DECAL+1
C             TANT QUE K<J REPETER   (1)
    1         IF(K.GE.J) GOTO 2
              PSJ=PSJ+ELMODF(ADM)*V(T)
              ADM=ADM+1
              T=T+1
              K=K+1
              GOTO 1
C             FIN TANT QUE K INF A J (1)
    2    T2=T
         R=ADM
         END
