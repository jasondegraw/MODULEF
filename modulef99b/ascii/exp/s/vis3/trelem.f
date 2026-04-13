      SUBROUTINE TRELEM(IPELEM,GEO3,GEO4,GEO5,GEO6)
C ======================================================================
C BUT : TRACER UN ELEMENT DE POINTEUR DONNE DANS GEO3
C ======================================================================
C ENTREE :
C     IPELEM : POINTEUR DANS GEO3 DE L'ELEMENT
C     GEO3 , ... , GEO6 : SD GEOM
C ======================================================================
C     ARDESHIR GOLGOLAB    INRIA JUIN 1988
C ======================================================================
C
      INTEGER GEO3(*),GEO4(*),GEO5(3,*),GEO6(3,*)
      INTEGER IPFA(6),NUAR(20),NONOE(20),EFRONT,NPOI(2)
      REAL COOR(3,2)
C
      CALL COOREL(IPELEM,GEO3,GEO4,GEO5,NCGE,
     +      IPFA,NBFACE,NUAR,NBARET,NONOE,NBPOIN,EFRONT)
C
      DO 1 I = 1 , NBARET
         NPOI(1) = ABS( GEO5(1,NUAR(I)) )
         NPOI(2) = ABS( GEO5(2,NUAR(I)) )
         CALL COORPO(2,NPOI,GEO6,COOR)
         CALL MOV3TO(COOR(1,1),COOR(2,1),COOR(3,1))
         CALL LIN3TO(COOR(1,2),COOR(2,2),COOR(3,2))
    1 CONTINUE
      END
