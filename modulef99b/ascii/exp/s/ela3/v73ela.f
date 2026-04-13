      SUBROUTINE V73ELA(VOL,NOTEL,ELAS)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. V73ELA
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CET UTILITAIRE CALCULE EN VISCO-ELASTICITE TRIDIM :
C  ---                    ELAS LA MATRICE DE VISCO-ELASTICITE
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOTEL   : CODE D ISOTROPIE: -2 (ANI*) -1 (ORTHO*) 1(ISO*)
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES COMPLEXES
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   ELAS     : LE RESULTAT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA DECEMBRE 1982   
C                NADIA LABED UNIVERSITE PARIS 6 1992
C                (AJOUT ELT FINI VTET3P1D - TETRAEDRE P1 COMPLEXE)
C ...................................................................
      DOUBLE PRECISION VOL,ELAS,XLAM,XMU,XL2MU 
      DIMENSION VOL(*),ELAS(6,*),NOTEL(*)
C
      DO 100 I=1,6
          DO 101 J=1,6
                ELAS(I,J)=0.D+00
 101       CONTINUE
100   CONTINUE
C
      NOTE = NOTEL(1) + 3  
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
C
      RETURN
C
      END
