      SUBROUTINE MHDLG2(HX,HY)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDLG2
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     TRANSMISSION DE LA LEGENDE A SUBROUTINE EQUI
C
C ----------------------------------------------------------------------
C     PROGRAMMEUR: MICHEL SERMANGE,INRIA,JANVIER 82
C ----------------------------------------------------------------------
C
      CHARACTER*72 CHAR72
      COMMON /MHDL2/ NLEG(20)
      WRITE (CHAR72,'(18A4)') (NLEG(I),I=1,18)
      CALL PCARA(0.,0.,2,CHAR72,72,HX,HY,1.,0.)
      END
