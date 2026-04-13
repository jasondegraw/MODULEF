       SUBROUTINE TS2Q2C(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     +                   NDSDE,X,Y,SUR,LSUR,ARET,LARET,NOREF,NDSM,
     +                   LCPT,NFPOBA,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( THERMIQUE )
C  ---    INTERPOLATION LAGRANGE Q2' SUR UN QUADRANGLE ISOPARAMETRIQUE
C  PARAMETRES D'ENTREE : VOIR TS2P1D
C  -------------------
C  PARAMETRE RESULTAT :
C  -------------------
C  BE     : BE(NDSM,8) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :   PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DIMENSION M(*),SUR(NDSM,*),BE(NDSM,*),ARET(NDSM,*)
      INTEGER NOREF(*),NOTEL(*)
      DATA IA2Q2C/0/
C
      NO2Q2C = ICHAR4('2T25')
      NMMAST  = 8*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         NTYTA  = 2
         LSUR   = 9*NDSM
         LARET  = 3*NDSM
         CALL FINDEL(M,2,NO2Q2C,IA2Q2C,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(NO2Q2C,IA2Q2C)
      IF ( IA2Q2C .LE. 0 ) CALL FINDEL(M,2,NO2Q2C,IA2Q2C,NFPOBA)
C
      NBPOLY = M(IA2Q2C     )
      NPI    = M(IA2Q2C + 1 )
      IAPOID =  IA2Q2C + 2
      IAPOL  =  IAPOID + NPI
      IADP   =  IAPOL  + NPI*NBPOLY
C
C     -- LE S.P. DE CALCUL PROPREMENT DIT
C
      CALL TS2Q2X(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),NDSDE,NOTEL,
     +            X,Y,SUR,ARET,NOREF,NDSM,BE)
      END
