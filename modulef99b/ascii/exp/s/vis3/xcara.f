      SUBROUTINE XCARA(X,Y,J,NLIS,NC,HX,HY,COSA,SINA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DE CARACTERES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
C  ...................................................................
      CHARACTER*(*) NLIS
      COMMON/F3DSIM/NUMER,XCM,YCM,XXF,YYF
      EXTERNAL SEGESP,POLIC3
C      COMMON/KARSFT/POSIT(3),DIRECR(3),DIRBAS(3),ANGSHR,ESP
      REAL POSIT(3),DIRECR(3),DIRBAS(3),ANGSHR,ESP
      COMMON/ZXPOSI/COOR(3)
      COMMON/ZIMPRE/IMPRE,NUOUT
C
 1000 FORMAT(/' %% ERREUR XCARA : X,Y,J EN ENTREE ',2E14.5,I8)
 2000 FORMAT( '           POSIT : ',3E14.5)
C
C     POSITIONNEMENT
C
      IF ( J .LT. 2 ) THEN
         XCM = X
         YCM = Y
      ELSE
         XCM = XCM + X
         YCM = YCM + Y
      END IF
      ANGSHR = 0.
      POSIT(1) = XCM
      POSIT(2) = YCM
      POSIT(3) = 0.
      DIRECR(1) = HX * COSA
      DIRECR(2) = HX * SINA
      DIRECR(3) = 0.
      DIRBAS(1) = DIRECR(1)
      DIRBAS(2) = DIRECR(2)
      DIRBAS(3) = 0.
      IF ( IMPRE .GT. 0 ) THEN
         WRITE (NUOUT,1000) X,Y,J
         WRITE (NUOUT,2000) POSIT(1),POSIT(2),POSIT(3)
      END IF
      TX = HX * .7
      CALL STRSFT(NLIS,NC,POSIT,DIRECR,DIRBAS,ANGSHR,TX,HY,SEGESP,
     +            POLIC3)
      XCM = COOR(1)
      YCM = COOR(2)
      END
