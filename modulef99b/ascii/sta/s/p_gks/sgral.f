      SUBROUTINE SGRAL(X,Y,carac,mouse,n)
C *******************************
      integer n
      CHARACTER*1 CARAC,mouse
      REAL X(*),Y(*)
      INTEGER IERR,IOL,NPRIO,ISTAT,NTR,ISTR
      CALL GQENTN(1,IERR,IOL,NPRIO)
      CALL GSVPIP(1,NPRIO,0)
      CALL GSELNT(1)
      CALL GRQLC(1,1,ISTAT,NTR,X,Y)
      CALL GRQST(1,1,ISTAT,ISTR,CARAC)
      END
