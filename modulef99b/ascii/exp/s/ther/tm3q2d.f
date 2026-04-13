      SUBROUTINE TM3Q2D(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,Z,VOL,LVOL,NFPOBA,LCPT,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE MASSE DE L ELEMENT HEXA3Q2D THERMIQUE
C  ---
C  PARAMETRES D''ENTREE :  VOIR TM2P1D
C  --------------------
C  NOTELM  : OPTION DE TRAITEMENT DE LA MASSE
C            NOTEL > 0  ISOTROPE    ( + 20 )
C            NOTEL < 0  ANISOTROPE  ( - 20 )
C            NOTEL = +-1    INTEGRATION NUMERIQUE
C            NOTEL = +-2    INTEGRATION NUMERIQUE AVEC STOCKAGE DE VPVP
C            NOTEL = +-3    INTEGRATION EXACTE
C  PARAMETRES RESULTATS :
C  ----------------------
C  AE     : MATRICE DE MASSE DE L ELEMENT
C          SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS ET DE LA GAUCHE
C          VERS LA DROITE EST STOCKEE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :J.N.RICHET    LAN189   1979   PL.GEORGE
C  ..................................................................
      DIMENSION M(*),X(*),Y(*),Z(*),AE(*),VOL(*),NOTELM(*)
      DATA IAPOID,IVDPQ1,IAVP,IAVPVP /4*0/
C
      NPOID  = ICHAR4('3T2I')
      NVDPQ1 = ICHAR4('3T1D')
      NVP    = ICHAR4('3T2V')
      NVPVP  = ICHAR4('3T2Q')
      NSTOC = 1
      NMMAST = 210
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LVOL   = 1
         NOTEL = NOTELM(1)
         IF ( NOTELM(1) .GE. 20 ) THEN
            NOTEL = NOTELM(1) - 20
         ELSE IF ( NOTELM(1) .LE. - 20 ) THEN
            NOTEL = NOTELM(1) + 20
         END IF
         INDIC = ABS( NOTEL ) - 1
         CALL FINDEL(M,2,NPOID,IAPOID,NFPOBA)
         CALL FINDEL(M,2,NVDPQ1,IVDPQ1,NFPOBA)
         IF ( INDIC .LT. 0 ) THEN
            CALL FINDEL(M,2,NVP,IAVP,NFPOBA)
         ELSE
            CALL FINDEL(M,2,NVPVP,IAVPVP,NFPOBA)
         END IF
         RETURN
      END IF
C
      ITRAIT = 0
      NOTEL = NOTELM(1)
      IF ( NOTELM(1) .GE. 20 ) THEN
          NOTEL = NOTELM(1) - 20
          ITRAIT = 1
      ELSE IF ( NOTELM(1) .LE. - 20 ) THEN
          NOTEL = NOTELM(1) + 20
          ITRAIT = 1
      END IF
      IF ( ITRAIT .EQ. 1 ) THEN
         XG = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8) ) / 8.
         YG = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8) ) / 8.
         ZG = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8) ) / 8.
         LONG = 1
         CALL SPUTTH('CAPA',NDSDE,XG,YG,ZG,LONG,VOL)
      END IF
      INDIC = ABS( NOTEL ) - 1
C
      CALL FINDIA(NPOID,IAPOID)
      CALL FINDIA(NVDPQ1,IVDPQ1)
      ITROUV = 1
      IF ( INDIC .LT. 0 ) THEN
         CALL FINDIA(NVP,IAVP)
         IF ( IAVP .LE. 0 ) ITROUV = 0
      ELSE
         CALL FINDIA(NVPVP,IAVPVP)
         IF ( IAVPVP .LE. 0 ) ITROUV = 0
      END IF
      IF ( IAPOID .LE. 0  .OR.  IVDPQ1 .LE. 0 ) ITROUV = 0
      IF ( ITROUV .EQ. 0 ) THEN
         CALL FINDEL(M,2,NPOID,IAPOID,NFPOBA)
         CALL FINDEL(M,2,NVDPQ1,IVDPQ1,NFPOBA)
         IF ( INDIC .LT. 0 ) THEN
            CALL FINDEL(M,2,NVP,IAVP,NFPOBA)
         ELSE
            CALL FINDEL(M,2,NVPVP,IAVPVP,NFPOBA)
         END IF
      END IF
C
      NTYP = 0
      NPI  = M(IAPOID)
      NPE  = 8
      IF ( INDIC .LT. 0 ) THEN
      CALL TM3Q2X(INDIC,NTYP,NPE,X,Y,Z,VOL,NPI,M(IAPOID+2),M(IVDPQ1),
     +            M,M(IAVP),M,AE)
      ELSE
      CALL TM3Q2X(INDIC,NTYP,NPE,X,Y,Z,VOL,NPI,M(IAPOID+2),M(IVDPQ1),
     +            M,M,M(IAVPVP),AE)
      END IF
      END
