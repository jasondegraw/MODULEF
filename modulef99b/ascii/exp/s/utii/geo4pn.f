      SUBROUTINE GEO4PN(NBFAC,GEO4,PNTFAC)
C ======================================================================
C BUT : CONSTRUIRE DES POINTEURS DANS GEO4
C ======================================================================
C ENTREE : GEO2,GEO4
C SORTIE : PNTFAC : LISTE DE POINTEUR ( SUR NBRAR DE LA FACE I )
C                 >0 SI FACE FRONTIERE
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      INTEGER GEO4(*),PNTFAC(*)
C
      IPNT = 2
      I = 1
   1  NBRAR = GEO4(IPNT)
      IF ( NBRAR .GE. 0 ) THEN
         PNTFAC(I) = IPNT
      ELSE
         PNTFAC(I) = -IPNT
      ENDIF
      NBRAR = ABS(NBRAR)
      IPNT = IPNT + NBRAR + 3
C
      IF ( I .EQ. NBFAC ) THEN
         RETURN
      ELSE
         I = I + 1
         GOTO 1
      ENDIF
C
      END
