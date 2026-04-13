      SUBROUTINE IMGEOM(M,NFSD,NIVEAU,IMPRE)
C ********************************************************************
C    BUT  :  IMPRIMER LA S.D GEOM
C   -------
C *********************************************************************
      DIMENSION M(*)
      COMMON/ALGEOM/NZGEOM(25)
C
C     RESTAURATION DE LA S.D
C     -----------------------
      CALL SDREST(M,'GEOM',NFSD,NIVEAU,NZGEOM,25,NCSD,IACSD)
      I0 = NZGEOM(3)
      I1 = NZGEOM(6)
      I2 = NZGEOM(9)
      I3 = NZGEOM(12)
      I4 = NZGEOM(15)
      I5 = NZGEOM(18)
      I6 = NZGEOM(21)
      I7 = NZGEOM(24)
      IF (IMPRE .GE. 2)  THEN
C
C     RESTAURATION DU TABLEAU GEO0 ,GEO1 ET TABLEAU ASSOCIES
C
      CALL IMTA01(M,M(I0),M(I1),IMPRE)
      ENDIF
      CALL IMGEO2(M(I2),M(I3),M(I2+4),M(I4),M(I2+3),M(I5),M(I2+2),M(I6)
     +           ,M(I7),M(I2),M(I2+1),IMPRE)
      END
