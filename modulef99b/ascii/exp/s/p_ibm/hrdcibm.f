      SUBROUTINE HRDCIBM
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : Hardcopy de l'ecran sur un driver
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
 
      INTEGER*4  PARRAY(2) /0,4/
C     CHARACTER  FNAME*8, DESCRIPTOR*7
      CHARACTER  FNAME*8, DESCRIPTOR*80
      DIMENSION ISEGARRAY(1)
*
      ICON = IINFO('CONSOLE')
      WRITE(ICON,*) 'HARDCOPY FILE NAME?'
      READ(ICON,'(A8)') FNAME
      WRITE(ICON,*) 'DESCRIPTION (MAX 80 CHAR.)?'
      READ(ICON,'(A)') DESCRIPTOR
C     DESCRIPTOR = 'MODULEF'
*
      CALL GSSCLS
 
      ICOUNT1= 0
      ISEGARRAY(1)= 0
      ICOUNT2= 2
C     ICOUNT3= 7
      ICOUNT3= 80
      CALL GSSAVE
     &( ICOUNT1, ISEGARRAY, FNAME, ICOUNT2, PARRAY,ICOUNT3,DESCRIPTOR)
 
      RETURN
      END
