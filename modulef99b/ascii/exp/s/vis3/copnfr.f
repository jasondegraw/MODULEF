      SUBROUTINE COPNFR(NBFAC,GEO4,LISTPO)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT ; CONSTRUIRE UNE LISTE DE POINTEURS PAR FACE FRONTIERE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE :
C ------
C     NBVOL  : NOMBRE DE VOLUMES
C     NBFAC  : NOMBRE DE FACE
C     GEO4
C
C SORTIE :
C ------
C     LISTPO(NBFF) :  LISTE DE POINTEUR DANS GEO4
C                     LE POINTEUR POINTE SUR 'NBRAR' DANS GEO4
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB    INRIA AOUT-1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      INTEGER GEO4(*),LISTPO(*)
C
      IPNT = 2
      I = 1
      NBFF = 0
   1  NBRAR = GEO4(IPNT)
      IF ( NBRAR .GT. 0 ) THEN
         NBFF = NBFF + 1
         LISTPO(NBFF) = IPNT
      ENDIF
      IPNT = IPNT + ABS(NBRAR) + 3
C
      IF ( I .EQ. NBFAC ) THEN
         RETURN
      ELSE
         I = I + 1
         GOTO 1
      ENDIF
C
      END
