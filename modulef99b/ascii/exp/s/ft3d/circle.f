      SUBROUTINE CIRCLE(RAYON,NBSEGM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE (2D) LE POLYGONE DE NBSEGM COTE APPROCHANT LE CERCLE
C  ---   CENTRE A L'ORIGINE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL PI,RAYON
      INTEGER NBSEGM
      DATA PI/3.141592653/
C
      CALL POLGON(RAYON,2.*PI,NBSEGM)
      END
