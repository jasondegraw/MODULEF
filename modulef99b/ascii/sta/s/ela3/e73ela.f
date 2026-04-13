      SUBROUTINE E73ELA(VOL,NOTEL,ELAS)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. E73ELA
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CET UTILITAIRE CALCULE EN ELASTICITE TRIDIM :
C  ---                    ELAS LA MATRICE D ELASTICITE
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOTEL   : CODE D ISOTROPIE: -2 (ANI*) -1 (ORTHO*) 1(ISO*)
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   ELAS     : LE RESULTAT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA DECEMBRE 1982
C ...................................................................
      DOUBLE PRECISION VOL(*),ELAS(6,*),XLAM,XMU,XL2MU
C
      NOTE = NOTEL + 3
      GO TO (1,4,7,7),NOTE
C
C  -----  CAS ANISOTROPE ( GENERAL)  -----
C
    1 CONTINUE
      L = 0
      DO 3 J=1,6
         DO 2 I=1,J
            L = L + 1
            ELAS(I,J) = VOL(L)
            ELAS(J,I) = VOL(L)
    2    CONTINUE
    3 CONTINUE
C
      RETURN
C
C -----  CAS ANISOTROPE (ORTHOTROPE )  -----
C
    4 CONTINUE
      CALL AZEROD(1,1,36,ELAS)
      L = 0
      DO 6 J=1,3
         DO 5 I=1,J
            L = L + 1
            ELAS(I,J) = VOL(L)
            ELAS(J,I) = VOL(L)
    5    CONTINUE
    6 CONTINUE
      ELAS(4,4) = VOL(7)
      ELAS(5,5) = VOL(8)
      ELAS(6,6) = VOL(9)
      RETURN
C
C  -----  CAS ISOTROPE  -----
C
    7 CONTINUE
      CALL AZEROD(1,1,36,ELAS)
      XMU   = VOL(1)/(2.D0*(1.D0+VOL(2)))
      XLAM  = VOL(1)*VOL(2)/((1.D0+VOL(2))*(1.D0-2.D0*VOL(2)))
      XL2MU = XLAM + 2.D+00 * XMU
      DO 9 I=1,3
         ELAS(I,I)   = XL2MU
         I3 = I + 3
         ELAS(I3,I3) = XMU
    9 CONTINUE
      ELAS(1,2) = XLAM
      ELAS(1,3) = XLAM
      ELAS(2,3) = XLAM
      DO 10 J=2,3
         J1 = J - 1
         DO 10 I=1,J1
            ELAS(J,I) = ELAS(I,J)
   10 CONTINUE
      END
