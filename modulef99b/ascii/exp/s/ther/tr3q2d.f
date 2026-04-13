      SUBROUTINE TR3Q2D(M,NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,Z,VOL,LVOL,SURF,LSURF,NOREF,NFPOBA,LCPT,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT HEXA3Q2D THERMIQUE
C ---
C PARAMETRES D'ENTREE :  VOIR TR2P1D
C -------------------
C PARAMETRES RESULTATS :
C ----------------------
C AE     : MATRICE DE RIGIDITE DE L ELEMENT
C          SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS ET DE LA GAUCHE
C          VERS LA DROITE EST STOCKEE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :J.N.RICHET    LAN189  1979 PL.GEORGE
C  ..................................................................
      DIMENSION M(*),X(*),Y(*),Z(*), AE(*),VOL(*),COND(3,3),SURF(*),
     +          NOREF(*),NOTEL(1),NOTELM(*)
      DATA IAPOID,IVDPQ1,IAVDP,IVDPS1,IAVPS /0,0,0,0,0/
C
      NPOID  = ICHAR4('3T2I')
      NVDPQ1 = ICHAR4('3T1D')
      NVDP   = ICHAR4('3T2D')
      NVDPS1 = ICHAR4('2T1D')
      NVPS   = ICHAR4('2T2V')
      NMMAST = 210
      NSTOC = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LVOL   = 6
         LSURF  = 9
         CALL FINDEL(M,2,NPOID,IAPOID,NFPOBA)
         CALL FINDEL(M,2,NVDP,IAVDP,NFPOBA)
         CALL FINDEL(M,2,NVDPS1,IVDPS1,NFPOBA)
         CALL FINDEL(M,2,NVDPQ1,IVDPQ1,NFPOBA)
         CALL FINDEL(M,2,NVPS,IAVPS,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(NPOID,IAPOID)
      CALL FINDIA(NVDP ,IAVDP )
      CALL FINDIA(NVDPS1,IVDPS1)
      CALL FINDIA(NVDPQ1,IVDPQ1)
      CALL FINDIA(NVPS,IAVPS)
      IF(IAPOID .LE. 0 .OR. IAVDP .LE. 0 .OR. IVDPS1 .LE. 0
     +                 .OR. IAVPS .LE. 0 .OR. IVDPQ1 .LE. 0 ) THEN
         CALL FINDEL(M,2,NPOID,IAPOID,NFPOBA)
         CALL FINDEL(M,2,NVDP,IAVDP,NFPOBA)
         CALL FINDEL(M,2,NVDPS1,IVDPS1,NFPOBA)
         CALL FINDEL(M,2,NVDPQ1,IVDPQ1,NFPOBA)
         CALL FINDEL(M,2,NVPS,IAVPS,NFPOBA)
      END IF
C
C     LE CALCUL DE LA MATRICE D ELASTICITE
C
      NTYP = 0
      NPE  = 8
      NPFACE =4
      NPIS = M(IAPOID+1)
      NPI  = M(IAPOID)
C
      NOTEL(1) = NOTELM(1)
      IF ( NOTELM(1) .GE. 20 ) THEN
          NOTEL(1) = NOTELM(1) - 20
      ELSE IF ( NOTELM(1) .LE. - 20 ) THEN
          NOTEL(1) = NOTELM(1) + 20
      END IF
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
C
         XG = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8) ) / 8.
         YG = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8) ) / 8.
         ZG = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8) ) / 8.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 6
         CALL SPUTTH('COND',NDSDE,XG,YG,ZG,LONG,VOL(1))
      END IF
      CALL T73CON(VOL,NOTEL,COND)
C
      CALL TR3Q2X(NTYP,NPE,X,Y,Z,COND,NPI,M(IAPOID+2),NPIS,M(IAPOID+29),
     +            NPFACE,NOREF,NOTELM,SURF,M(IVDPQ1),M(IAVDP),M(IVDPS1),
     +            M,M(IAVPS),AE)
      END
