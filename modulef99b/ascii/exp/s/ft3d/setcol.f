      SUBROUTINE SETCOL(R,V,B)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT :   FORCE LA COULEUR R,V,B (0..1) A ETRE  COURANTE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL R,V,B
      INTEGER IBID(2)
      REAL RR(1),VV(1),BB(1)
C
      RR(1)=R
      VV(1)=V
      BB(1)=B
      CALL PERFGN(24,RR,VV,BB,0,0,0,IBID,' ')
      END
