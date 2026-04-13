      DOUBLE PRECISION FUNCTION VDQ2R2 (R,X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                             SP  VDQ2R2
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT
C     ---
C     CALCUL DE LA VALEUR AU POINT DE COORDONNEES X,Y
C     D UN POLYNOME Q DE Q2(R2)
C     PARAMETRES D ENTREE
C     -------------------
C     Q           :POLYNOME DONT ON CHERCHE LA VALEUR
C     X           :1-ERE COORDONNEE DU POINT
C     Y           :2-EME COORDONNEE DU POINT
C     PARAMETRES RESULTATS
C     --------------------
C     VDQ2R2(Q,X,Y)    :VALEUR DE Q EN (X,Y)
C
C     PROGRAMMEUR : J.N. RICHET LAN189 PARIS  MARS 1979
C ......................................................................
      DOUBLE PRECISION R(3,3),X,Y
      VDQ2R2=R(1,1)+(R(2,1)+R(3,1)*X)*X
     + +Y*(R(1,2)+(R(2,2)+R(3,2)*X)*X
     + +Y*(R(1,3)+(R(2,3)+R(3,3)*X)*X))
      END
