      SUBROUTINE EC2Q2C(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,LCPT,NFPOBA,NSIGMA,SIGMAE,DSIGMA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CONTRAINTES ELEMENTAIRES  ELEMENT QUAD 2Q2C
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  -----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :      PL GEORGE . INRIA .
C  ....................................................................
      REAL X(8),Y(8)
      DOUBLE PRECISION SUR(6),DSIGMA(48 )
      DIMENSION NSIGMA( 10),SIGMAE(  2),M(*),IJT(16),NOTEL(*)
      DATA IA2Q2C/0/
      DATA IJT/ 1, 3, 5, 7, 9, 11, 13, 15, 2, 4, 6, 8, 10, 12, 14, 16/
C
      NO2Q2C = ICHAR4('2Q25')
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 12 + 48 * NBREMO
      NSTOC  = -1
      IF(NOCAL.LE.1) THEN
        NINDI  = 1
        LSUR   = 6 * NBREMO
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
      CALL EC2Q2X(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),NOTEL,NDSDE,
     +            X,Y,SUR,IJT,NSIGMA,SIGMAE,DSIGMA)
      END
