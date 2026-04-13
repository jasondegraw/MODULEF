      SUBROUTINE MTIR(XD,Y1,RAP,XO,STI)
C ************************************************************
C TRACE TIRETS GRADUATION
C --------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      XP=XD*RAP+XO
      CALL XTRA(XP,Y1,0)
      CALL XTRA(0.,STI,3)
      CALL XTRA(XP,Y1,0)
      END
