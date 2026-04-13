      DOUBLE PRECISION FUNCTION VDQ2R3 (Q,X,Y,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                             SP  VDQ2R3
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT
C     ---
C     CALCUL DE LA VALEUR AU POINT DE COORDONNEES X,Y,Z
C     D UN POLYNOME Q DE Q2(R3)
C     PARAMETRES D ENTREE
C     -------------------
C     Q           :POLYNOME DONT ON CHERCHE LA VALEUR
C     X           :1-ERE COORDONNEE DU POINT
C     Y           :2-EME COORDONNEE DU POINT
C     Z           :3-EME COORDONNEE DU POINT
C     PARAMETRES RESULTATS
C     --------------------
C     VDQ2R3(Q,X,Y,Z)    :VALEUR DE Q EN (X,Y,Z)
C
C     PROGRAMMEUR : J.N. RICHET LAN189 PARIS  MARS 1979
C ......................................................................
      DOUBLE PRECISION Q(3,3,3) ,X,Y,Z
      VDQ2R3=    Q(1,1,1)+(Q(2,1,1)+Q(3,1,1)*X)*X
     +        +Y*(Q(1,2,1)+(Q(2,2,1)+Q(3,2,1)*X)*X
     +        +Y*(Q(1,3,1)+(Q(2,3,1)+Q(3,3,1)*X)*X))
     +        +Z*(Q(1,1,2)+(Q(2,1,2)+Q(3,1,2)*X)*X
     +        +Y*(Q(1,2,2)+(Q(2,2,2)+Q(3,2,2)*X)*X
     +        +Y*(Q(1,3,2)+(Q(2,3,2)+Q(3,3,2)*X)*X))
     +        +Z*(Q(1,1,3)+(Q(2,1,3)+Q(3,1,3)*X)*X
     +        +Y*(Q(1,2,3)+(Q(2,2,3)+Q(3,2,3)*X)*X
     +        +Y*(Q(1,3,3)+(Q(2,3,3)+Q(3,3,3)*X)*X))))
      END
