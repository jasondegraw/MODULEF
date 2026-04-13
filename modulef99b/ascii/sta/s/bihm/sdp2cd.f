      SUBROUTINE   SDP2CD(X,Y,N,F,N1,BE,LONG)
C ********************************
C *                              *
C *       SOUS-PROGRAMME SDP2CD  *
C *       ---------------------- *
C *                              *
C ********************************
C
C ......................................................................
C     BUT:
C     ---
C     CALCUL DES SECONDS MEMBRES ELEMENTAIRES POUR UN PROBLEME DE
C     DIRICHLET  INTERPOLATION  P2  ISOPARAMETRIQUE
C ----------------------------------------------------------------------
C     LES PARAMETRES:
C     ---------------
C     X(I),Y(I): COORDONNEES DU I-EME POINT
C     N        : DIMENSION DES VECTEURS X,Y  (ICI 6)
C     F(I)     : VALEUR DU SECOND MEMBRE AU POINT I
C     N1       : DIMENSION DE F
C     BE       : SECOND MEMBRE ELEMENTAIRE
C     LONG     : DIMENSION DU SECOND  MEMBRE
C ----------------------------------------------------------------------
C     PROGRAMMEUR: MARINA VIDRASCU         *** IRIA ***
C     - 1978 -
C ----------------------------------------------------------------------
      DOUBLE PRECISION BE,F,DELTA,X21,X31,X41,X42,X54,X61,X63,X65,
     +                 Y21,Y31,Y41,Y42,Y54,Y61,Y63,Y65
      DIMENSION  BE(6),X(6),Y(6),F(6),DELTA(6)
C
C     FORMULE D'INTEGRATION UTILISEE : FORMULE EXACTE POUR PRODUIT DE
C     2 POLYNOMES DE DEGRE 2,UTILISE LES 6 NOEUDS
C
C
      X21=X(2)-X(1)
      X31=X(3)-X(1)
      X41=X(4)-X(1)
      X42=X(4)-X(2)
      X54=X(5)-X(4)
      X61=X(6)-X(1)
      X63=X(6)-X(3)
      X65=X(6)-X(5)
C
      Y21=Y(2)-Y(1)
      Y31=Y(3)-Y(1)
      Y41=Y(4)-Y(1)
      Y42=Y(4)-Y(2)
      Y54=Y(5)-Y(4)
      Y61=Y(6)-Y(1)
      Y63=Y(6)-Y(3)
      Y65=Y(6)-Y(5)
C
C
C     CALCUL DE DELTA  AUX NOEUDS
C     ---------------------------
C
      DELTA(1)=((3.0*X41+X42)*(Y63+3.0*Y61)-(X63+3.0*X61)*
     +         (3.0*Y41+Y42))/6.0*F(1)
      DELTA(2)=( -(X41+3.0*X42)*(4.0*Y54-Y31)+(4.0*X54-X31)*
     +            (Y41+3.0*Y42))/6.0*F(2)
      DELTA(3)=((X21+4.0*X65)*(3.0*Y63+Y61)-(3.0*X63+X61)*
     +          (Y21+4.0*Y65))/6.0*F(3)
      DELTA(4)=( X21*(2.0*Y54+Y61+Y63)-(2.0*X54+X61+X63)*Y21)/6.0*
     +         F(4)
      DELTA(5)=(-(2.0*X65+X41+X42)*(2.0*Y54-Y61-Y63)+
     +           (2.0*Y65+Y41+Y42)*(2.0*X54-X61-X63))/6.0*F(5)
      DELTA(6)=(-(2.0*X65-X41-X42)*Y31+X31*(2.0*Y65-Y41-Y42))/6.0
     +          *F(6)
C
      BE(1)=DELTA(1)/10.0-(DELTA(2)+DELTA(3))/60.0-DELTA(5)/15.0
      BE(2)=DELTA(2)/10.0-(DELTA(1)+DELTA(3))/60.0-DELTA(6)/15.0
      BE(3)=DELTA(3)/10.0-(DELTA(1)+DELTA(2))/60.0-DELTA(4)/15.0
C
      BE(4)=8.0*DELTA(4)/15.0+4.0*(DELTA(5)+DELTA(6))/15.0-
     +      DELTA(3)/15.0
      BE(5)=8.0*DELTA(5)/15.0+4.0*(DELTA(6)+DELTA(4))/15.0-
     +      DELTA(1)/15.0
      BE(6)=8.0*DELTA(6)/15.0+4.0*(DELTA(4)+DELTA(5))/15.0-
     +      DELTA(2)/15.0
      END
