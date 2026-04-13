      SUBROUTINE  TR2DCD (NOCAL,LOPT,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                    SURFAC,LSURFA,V,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT TRIA2DCD THERMIQUE
C ---   ISOTROPE DECENTRE , CORRESPONDANT A L'EQUATION :
C
C       - KAPPA * DIV(GRAD(T))  +  ( V , GRAD(T) )  =  F
C
C
C PARAMETRES D ENTREE :
C -------------------
C NOCAL  : NO APPEL DU SP  1 => INITIALISATION DES CARACTERISTIQUES
C                               DE LA MATRICE DE RIGIDITE
C                               (NMMAST,NTYTA,NINDI,NSTOC)
C                               ET NBRE DE MOTS DE SURFAC (LSURFA)
C                          2 => CALCUL DE CETTE MATRICE
C LOPT  : OPTION DE TRAITEMENT DE L ELEMENT
C NMMAST : NBRE DE MOTS DE LA MATRICE (=9)
C NTYTA  : TYPE DE LA MATRICE (5:REELLE DOUBLE PRECISION)
C NINDI  : NBRE D INDICE (2)
C NSTOC  : CODE DE STOCKAGE (-1 NON SYMETRIQUE)
C X,Y    : COORDONNEES DES POINT DE L ELEMENT
C SURFAC : SURFAC(1)=KAPPA=INVERSE DU NOMBRE DE PECLET
C          SURFAC(I)=VITESSES AUX SOMMETS , I=2,3,..7 .
C LSURFA : NBRE DE MOTS DU TABLEAU SURFAC
C NFPOBA : NUMERO DU FICHIER SUPPORT DES TABLEAUX AUXILIAIRES ( <0 )
C LOPT   : POUR NOCAL=2 NBRE D APPELS DE CE SOUS PROGRAMME
C
C PARAMETRES RESULTATS :
C --------------------
C AE     : AE(1) A AE(NMMAST) CONTIENT LA MATRICE DE RIGIDITE
C          CETTE  MATRICE  EST  STOCKEE  COLONNES PAR COLONNES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PH. CAUSSIGNAC , EPFL , JANVIER 84.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION AE(3,3),X(3),Y(3),SURFAC(*),V(2,3),U(2,3),PHI(3,3),
     +          C(2,3),IP(2,3)
      COMMON/THELA0/IN1,INDICS,IN2(2),X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              DELT1,AL(3),NWW(1009)
      DATA IP /2,3,3,1,1,2/
      DATA PHI /1.,0.,0.,0.,1.,0.,0.,0.,1./
C
      NSTOC = -1
      NMMAST = 9
      IF (NOCAL.EQ.1)  THEN
         NTYTA = 2
         NINDI = 2
         LSURFA = 7
         RETURN
      END IF
C
      IF (INDICS.EQ.0)  THEN
         X21 = X(2) - X(1)
         X31 = X(3) - X(1)
         X32 = X(3) - X(2)
         Y21 = Y(2) - Y(1)
         Y31 = Y(3) - Y(1)
         Y32 = Y(3) - Y(2)
         DELTA = X21*Y31 - X31*Y21
         INDICS = 1
      END IF
C
C     INITIALISATIONS . U CONTIENT LES COMP. DE LA VITESSE SELON LES
C     VECTEURS FORMANT LES COTES DE L'ELEMENT .
C
      PECLS2 = 0.5 / SURFAC(1)
      AL(3) = SQRT(X21*X21+Y21*Y21)
      AL(1) = SQRT(X32*X32+Y32*Y32)
      AL(2) = SQRT(X31*X31+Y31*Y31)
C
      S = X21*Y31 - Y21*X31
      U(1,1) = (Y31*V(1,1) - X31*V(2,1)) / S
      U(2,1) = (X21*V(2,1) - Y21*V(1,1)) / S
      S = X21*Y32 - Y21*X32
      U(1,2) = (X21*V(2,2) - Y21*V(1,2)) / S
      U(2,2) = (X32*V(2,2) - Y32*V(1,2)) / S
      S = X31*Y32 - Y31*X32
      U(1,3) = (X32*V(2,3) - Y32*V(1,3)) / S
      U(2,3) = (Y31*V(1,3) - X31*V(2,3)) / S
C
C     REMPLIR LE TAB. C : C(I,J) = ALPHA SI U(I,J)>0 , 0 SINON
C
      DO 2 J=1,3
         DO 1 I=1,2
            S=AL(IP(3-I,J))
            ALPHA = PECLS2 * U(I,J) * S*S
            IF (ALPHA .GT. 1.0)  THEN
               C(I,J) = 1.0 - 1.0/ALPHA
            ELSE
               C(I,J) = 0.0
            END IF
    1    CONTINUE
    2 CONTINUE
C
C     CONTRIBUTION DU LAPLACIEN
C
      ALF = SURFAC(1) / (2.0 * DELTA)
      AE(1,1)  =  ALF  *  (X32*X32 + Y32*Y32)
      AE(2,1)  = -ALF  *  (Y31*Y32 + X31*X32)
      AE(3,1)  =  ALF  *  (Y21*Y32 + X21*X32)
      AE(1,2)  =  AE(2,1)
      AE(2,2)  =  ALF  *  (Y31*Y31 + X31*X31)
      AE(3,2)  = -ALF  *  (Y21*Y31 + X21*X31)
      AE(1,3)  =  AE(3,1)
      AE(2,3)  =  AE(3,2)
      AE(3,3)  =  ALF  *  (Y21*Y21 + X21*X21)
C
C     TERME DE CONVECTION
C
      AS3 = DELTA / 6.0
      DO 40 J=1,3
         DO 30 I=1,3
            S = 0.0
            DO 20 K=1,3
               DO 10 L=1,2
                  S = S + U(L,K) * (C(L,K)*PHI(I,IP(L,K)) +
     +                                  (1.0 - C(L,K))*PHI(I,K))
     +                           * (PHI(J,IP(L,K)) - PHI(J,K))
   10          CONTINUE
   20       CONTINUE
            AE(I,J)  =  AE(I,J)  +  AS3 * S
   30    CONTINUE
   40 CONTINUE
      END
