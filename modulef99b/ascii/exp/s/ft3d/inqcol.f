      SUBROUTINE INQCOL(R,V,B)
      REAL R,V,B
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3NQ+
C  BUT :   RETOURNE DANS R,V,B (0...1) LA  COULEUR  COURANTE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER IBID(2)
      REAL RR(1),VV(1),BB(1)

      CALL PERFGN(23,RR,VV,BB,0,0,0,IBID,' ')
      R=RR(1)
      V=VV(1)
      B=BB(1)
      END
