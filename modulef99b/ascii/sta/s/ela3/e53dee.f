      SUBROUTINE E53DEE(VOL,NOTEL,DE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. E53DEE
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CET UTILITAIRE CALCULE EN ELASTICITE TRIDIM :
C  ---      D * E  OU D EST LA MATRICE DES DEFORMATION
C                     E EST LA MATRICE D ELASTICITE
C  UTILISE DANS LES SECONDS MEMBRES ELEMENTAIRES
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOTEL   : CODE D ISOTROPIE ( -2 ANI* ; -1 ORTHO* ; 0 ISO* )
C   VOL     : DONNEES PHYSIQUES VOLUMIQUES ( EIJ )
C  PARAMETRE DE SORTIE  :
C  --------------------
C   DE      : LE RESULTAT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA NOVEMBRE 1982
C ...................................................................
      DOUBLE PRECISION VOL(*),DE(*),VOLS(21)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NOTE = NOTEL + 3
C
      GO TO (1,3,4,4),NOTE
C
C -----  CAS ANISOTROPE GENERAL  -----
C
    1 CONTINUE
      CALL TRTATA(VOL,VOLS,21*NBREMO)
    2 CONTINUE
      DE(  1) = VOLS(1)
      DE(  2) = VOLS(7)
      DE(  3) = VOLS(16)
      DE(  4) = VOLS(2)
      DE(  5) = VOLS(8)
      DE(  6) = VOLS(17)
      DE(  7) = VOLS(4)
      DE(  8) = VOLS(9)
      DE(  9) = VOLS(18)
C
      DE( 10) = VOLS(7)
      DE( 11) = VOLS(2)
      DE( 12) = VOLS(11)
      DE( 13) = VOLS(8)
      DE( 14) = VOLS(3)
      DE( 15) = VOLS(12)
      DE( 16) = VOLS(9)
      DE( 17) = VOLS(5)
      DE( 18) = VOLS(13)
C
      DE( 19) = VOLS(16)
      DE( 20) = VOLS(11)
      DE( 21) = VOLS(4)
      DE( 22) = VOLS(17)
      DE( 23) = VOLS(12)
      DE( 24) = VOLS(5)
      DE( 25) = VOLS(18)
      DE( 26) = VOLS(13)
      DE( 27) = VOLS(6)
C
      DE( 28) = VOLS(7)
      DE( 29) = VOLS(10)
      DE( 30) = VOLS(19)
      DE( 31) = VOLS(11)
      DE( 32) = VOLS(14)
      DE( 33) = VOLS(20)
      DE( 34) = VOLS(16)
      DE( 35) = VOLS(19)
      DE( 36) = VOLS(21)
C
      DE( 37) = VOLS(10)
      DE( 38) = VOLS(8)
      DE( 39) = VOLS(14)
      DE( 40) = VOLS(14)
      DE( 41) = VOLS(12)
      DE( 42) = VOLS(15)
      DE( 43) = VOLS(19)
      DE( 44) = VOLS(17)
      DE( 45) = VOLS(20)
C
      DE( 46) = VOLS(19)
      DE( 47) = VOLS(14)
      DE( 48) = VOLS(9)
      DE( 49) = VOLS(20)
      DE( 50) = VOLS(15)
      DE( 51) = VOLS(13)
      DE( 52) = VOLS(21)
      DE( 53) = VOLS(20)
      DE( 54) = VOLS(18)
C
      RETURN
C
C -----   CAS ANISOTROPE ( ORTHOTROPE)  -----
C
    3 CONTINUE
      CALL AZEROD(1,1,21,VOLS)
      CALL TRTATA(VOL,VOLS,6*NBREMO)
      VOLS( 10) = VOL(7)
      VOLS( 15) = VOL(8)
      VOLS( 21) = VOL(9)
      GO TO 2
C
C -----   CAS ISOTROPE  -----
C
    4 CONTINUE
      DE(  1) = VOL(1)*(1.D0-VOL(2))/((1.D0+VOL(2))*
     +             (1.D0-2.D0*VOL(2)))
      DE(  2) = VOL(1)/(2.D0*(1.D0+VOL(2)))
      DE(  3) = VOL(1)*VOL(2)/((1.D0+VOL(2))*(1.D0-2.D0*VOL(2)))
      CALL AZEROD(1,1,21,VOLS)
      VOLS(  1) = DE( 1)
      VOLS(  2) = DE( 3)
      VOLS(  3) = VOLS( 1)
      VOLS(  4) = VOLS( 2)
      VOLS(  5) = VOLS( 2)
      VOLS(  6) = VOLS( 1)
      VOLS( 10) = DE( 2)
      VOLS( 15) = VOLS(10)
      VOLS( 21) = VOLS(10)
      GO TO 2
      END
