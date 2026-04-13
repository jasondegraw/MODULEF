      SUBROUTINE PROPLD(J,N,ELMODF,TRAVSC,INTERN,R,T1,T2,PSJ)
C     PROPLD EFFECTUE LE PRODUIT SCALAIRE DES T1 VALEURS STOCKEES DANS
C     LE TABLEAU TRAVSC AVEC LES L(J,K) K VARIANT DE 1 A J-1,K INTERNES
C *********************************************************************
C      DONNEES :
C              INTERN(1:N) TABLEAU LOGIQUE VRAI SI LE D.L. EST INTERNE
C              N.B.LES SECONDS MEMBRES SONT CONSIDEREES COMME NBSM
C                  LIGNES DE TYPE EXTERNES
C
C              ELMODF(1:N*(N+1)/2) TABLEAU REEL COEFFICIENTS DE LA
C              FACTORISEE ,STOCKAGE SYMETRIQUE/PLEIN
C
C              J ENTIER:PROPLD EFFECTUE LE PRODUIT SCALAIRE DES TERMES
C                       L(J,K) K<J/INTERN(K) AVEC LES VALEURS DU TABLEAU
C                       TRAVSC:L(I,K)*D(K) K<OU=I/INTERN(K)AU NOMBRE DE
C              T1 ENTIER
C      RESULTAT :
C              PSJ  REEL DOUBLE PRECISION PRODUIT SCALAIRE
C              R ENTIER;ADRESSE DANS ELMODF DU TERME D(I)
C              T2 ENTIER;ADRESSE DE LA DERNIERE VALEUR DE TRAVSC UTILI
C                        SEE POUR LE PRODUIT SCALAIRE
C      TABLEAU DE TRAVAIL : TRAVSC(1:LTRAV) TABLEAU REEL;CONTIENDRA
C                     A I FIXE LES TERMES L(I,K)*D(K,K) K VARIANT DE 1
C                         A I-1 /SI INTERN(K)
C *********************************************************************
C
C
C  DEBUT
C DECLARATION DES VARIABLES INTERMEDIAIRES
      INTEGER J,N,R,T1,T2
      DOUBLE PRECISION ELMODF(*),TRAVSC(*)
      DOUBLE PRECISION PSJ
      LOGICAL INTERN(*)
      INTEGER ADM0,ADM,T,K,J1
C
      ADM0=J*(J-1)/2
      PSJ=0.D0
         T=1
         ADM=1+ADM0
              K=1
C
C TANT QUE K INF A J REPETER        (1)
   11         IF(K.GE.J) GOTO 2
                   IF(.NOT.INTERN(K)) GOTO 3
                   PSJ=PSJ+ELMODF(ADM)*TRAVSC(T)
                   ADM=ADM+1
                   T=T+1
                   GOTO 12
    3              ADM=ADM+1
   12         K=K+1
              GOTO 11
    2   CONTINUE
C FIN TANT QUE K INF A J            (1)
         R=ADM
         T2=T
         END
