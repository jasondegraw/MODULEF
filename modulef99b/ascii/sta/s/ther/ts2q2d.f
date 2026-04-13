       SUBROUTINE TS2Q2D(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +           X,Y,SUR,LSUR,ARET,LARET,NOREF,NDSM,LCPT,NFPOBA,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( THERMIQUE )
C    ---    INTERPOLATION LAGRANGE Q2
C    PARAMETRES D'ENTREE :  VOIR TS2P1D
C    -------------------
C    PARAMETRE RESULTAT :
C    -------------------
C    BE     : BE(NDSM,9) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :   B CARDOT  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DIMENSION M(*),SUR(NDSM,*),BE(NDSM,*),ARET(NDSM,*)
      INTEGER NOREF(*),NOTEL(*)
      DATA IA2Q2D/0/
C
      NO2Q2D = ICHAR4('2T30')
      NMMAST  = 9*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         NTYTA  = 2
         LSUR   = 9*NDSM
         LARET  = 3*NDSM
         CALL FINDEL(M,2,NO2Q2D,IA2Q2D,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(NO2Q2D,IA2Q2D)
      IF ( IA2Q2D .LE. 0 ) CALL FINDEL(M,2,NO2Q2D,IA2Q2D,NFPOBA)
C
      NBPOLY = M(IA2Q2D     )
      NPI    = M(IA2Q2D + 1 )
      IAPOID =  IA2Q2D + 2
      IAPOL  =  IAPOID + NPI
      IADP   =  IAPOL  + NPI*NBPOLY
C
C     -- LE S.P. DE CALCUL PROPREMENT DIT
C
      CALL TS2Q2Y(NBPOLY,NPI,M(IAPOID),M(IAPOL),M(IADP),NOTEL,NDSDE,
     +            X,Y,SUR,ARET,NOREF,NDSM,BE)
      END
