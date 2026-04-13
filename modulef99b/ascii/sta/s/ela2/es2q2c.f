      SUBROUTINE ES2Q2C(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +               X,Y,SUR,LSUR,ARET,LARET,NOREF,NDSM,LCPT,NFPOBA,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C  ---    INTERPOLATION LAGRANGE Q2' SUR UN QUADRANGLE ISOPARAMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :   PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(8),Y(8)
      DOUBLE PRECISION SUR(NDSM,18),BE(NDSM,16),ARET(*)
      DIMENSION NOREF(*),M(*),NOTEL(*)
      DATA IA2Q2C/0/
C
      NO2Q2C   = ICHAR4('2Q25')
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST   = 16 * NBREMO * NDSM
      NSTOC    = -1
      IF(NOCAL.LE.1) THEN
        NINDI  = 2
        LSUR   = 18 * NBREMO * NDSM
        LARET  =  6 * NBREMO * NDSM
        RETURN
      ENDIF
C
      IF ( LCPT - 1 ) 3,3,4
    3 CALL FINDEL(M,NTYTA,NO2Q2C,IA2Q2C,NFPOBA)
      GO TO 5
    4 CONTINUE
      CALL FINDIA(NO2Q2C,IA2Q2C)
      IF ( IA2Q2C .LE. 0 ) GO TO 3
    5 CONTINUE
      NBPOLY = M(IA2Q2C + 1 )
      NPI    = M(IA2Q2C + 2 )
      IAPOID =  IA2Q2C + 6
      IAPOL  =  IAPOID + NBREMO*NPI
      IADP   =  IAPOL  + NBREMO*NPI*NBPOLY
C
C  ------ LE S.P. DE CALCUL PROPREMENT DIT  -----
C
      CALL ES2Q2X(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),NOTEL,NDSDE,
     +            X,Y,SUR,ARET,NOREF,NDSM,BE)
      END
