      SUBROUTINE GFACE ( NDIM , NCOGEL , K ,  ALFA )
C /UPDATE ADD NAME=GFACE,SSI=82121621
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                            SP GFACE
C                            --------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ETABLIR LE PARAMETRAGE DE LA K-EME FACE D UN ELEMENT ET LE
C ----- TABLEAU ALFA(NDIM,NDIM) TEL QUE LA RESTRICTION DE G DE
C       L APPLICATION F DE L ELEMENT DE REFERENCE
C       TRIDIMENSIONNEL A LA FACE K S ECRIVE
C       G( PSI , ETA ) = F( ALFA(1,1) + ALFA(1,2) * PSI + ALFA(1,3)*ETA,
C                           ALFA(2,1) + ALFA(2,2) * PSI + ALFA(2,3)*ETA,
C                           ALFA(3,1) + ALFA(3,2) * PSI + ALFA(3,3)*ETA)
C       BIDIMENSIONNEL A LA FACE K S ECRIVE
C       G(    PSI    ) = F( ALFA(1,1) + ALFA(1,2) * PSI ,
C                           ALFA(2,1) + ALFA(2,2) * PSI )
C
C PARAMETRES D ENTREE :
C ---------------------
C NDIM   : DIMENSION DE L ESPACE DE L ELEMENT (R ** 2 OU R ** 3)
C NCOGEL : CODE GEOMETRIQUE DE L ELEMENT (3:TRIANGLE,...)
C K      : NO DE LA FACE DANS L ELEMENT
C
C PARAMETRE RESULTAT :
C --------------------
C ALFA   : MATRICE (NDIM,NDIM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : ALAIN PERRONNET LAN189 ET INRIA   OCTOBRE 1981
C ......................................................................
      DOUBLE PRECISION ALFA(NDIM,NDIM)
      COMMON / UNITES / LECTEU , IMPRIM , NUNITE(30)
10010 FORMAT('0ERREUR GFACE:ELEMENT',I5,' NON TRAITE'/)
C
C     MISE A ZERO DE ALFA
C     ===================
C
      CALL AZEROD( NDIM,NDIM,1,ALFA )
C
      GOTO( 10 , 10 , 300 , 400 , 500 , 600 , 700 , 10 ) , NCOGEL
C
C     ELEMENT NON TRAITE
C     ==================
C
   10 WRITE( IMPRIM , 10010 ) NCOGEL
      CALL ARRET( 100 )
C
C     TRIANGLE ARETE (12) (23) (31)
C     =============================
C
  300 GOTO( 410 , 320 , 440 ) , K
C
C     G(PSI) = F(1-PSI,PSI)
C     ---------------------
C
  320 ALFA(1,1) =  1D0
      ALFA(1,2) = -1D0
      ALFA(2,2) =  1D0
      GOTO 1000
C
C     QUADRANGLE ARETE (12) (23) (34) (41)
C     ====================================
C
  400 GOTO( 410 , 420 , 430 , 440 ) , K
C
C     G(PSI) = F(PSI,0)
C     -----------------
C
  410 ALFA(1,2) =  1D0
      GOTO 1000
C
C     G(PSI) = F(1,PSI)
C     -----------------
C
  420 ALFA(1,1) =  1D0
      ALFA(2,2) =  1D0
      GOTO 1000
C
C     G(PSI) = F(1-PSI,1)
C     -------------------
C
  430 ALFA(1,1) =  1D0
      ALFA(1,2) = -1D0
      ALFA(2,1) =  1D0
      GOTO 1000
C
C     G(PSI) = F(0,1-PSI)
C     -------------------
C
  440 ALFA(2,1) =  1D0
      ALFA(2,2) = -1D0
      GOTO 1000
C
C     TETRAEDRE  FACES (132) (143) (124) (234)
C     ========================================
C
  500 GOTO ( 710 , 720 , 730 , 540 ) , K
C
C     G(PSI,ETA) = F(1-PSI-ETA,PSI,ETA)
C     ---------------------------------
C
  540 ALFA(1,1) =  1D0
      ALFA(1,2) = -1D0
      ALFA(1,3) = -1D0
      ALFA(2,2) =  1D0
      ALFA(3,3) =  1D0
      GOTO 1000
C
C     PENTAEDRE  FACES (132) (1463) (1254) (456) (2365)
C     =================================================
C
  600 GOTO ( 710 , 720 , 730 , 740 , 650 ) , K
C
C     G(PSI,ETA) = F(1-PSI,PSI,ETA)
C     -----------------------------
C
  650 ALFA(1,1) =  1D0
      ALFA(1,2) = -1D0
      GOTO 755
C
C     HEXAEDRE  FACES (1432) (1584) (1265) (5678) (2376) (4873)
C     =========================================================
C
  700 GOTO ( 710 , 720 , 730 , 740 , 750 , 760 ) , K
C
C     G(PSI,ETA) = F(ETA,PSI,0)
C     -------------------------
C
  710 ALFA(1,3) =  1D0
      ALFA(2,2) =  1D0
      GOTO 1000
C
C     G(PSI,ETA) = F(0,ETA,PSI)
C     -------------------------
C
  720 ALFA(2,3) =  1D0
      ALFA(3,2) =  1D0
      GOTO 1000
C
C     G(PSI,ETA) = F(PSI,0,ETA)
C     -------------------------
C
  730 ALFA(1,2) =  1D0
      ALFA(3,3) =  1D0
      GOTO 1000
C
C     G(PSI,ETA) = F(PSI,ETA,1)
C     -------------------------
C
  740 ALFA(1,2) =  1D0
      ALFA(2,3) =  1D0
      ALFA(3,1) =  1D0
      GOTO 1000
C
C     G(PSI,ETA) = F(1,PSI,ETA)
C     -------------------------
C
  750 ALFA(1,1) =  1D0
  755 ALFA(2,2) =  1D0
      ALFA(3,3) =  1D0
      GOTO 1000
C
C     G(PSI,ETA) = F(ETA,1,PSI)
C     -------------------------
C
  760 ALFA(1,3) =  1D0
      ALFA(2,1) =  1D0
      ALFA(3,2) =  1D0
C
 1000 RETURN
      END
