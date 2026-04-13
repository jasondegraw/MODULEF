      SUBROUTINE POSTE1(M,IANOP2,IANOP4,IANOP5,NE,NPOIN,NDIM,NBRE,
     +                  NREFE,NNOD,NPOI,COOR,NREF,ART,F,E1,R)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  .................................................................
      DOUBLE PRECISION ART,F,R,SURF,E1
      DIMENSION NTOT(7),NHEX(4,6),NREFE(NBRE),NNOD(*),NPOI(*),
     +          COOR(NDIM,*),NREF(*),ART(NPOIN,NDIM,NDIM,NE),R(NDIM),
     +          F(NPOIN,NDIM,NDIM,NE),E1(*),M(*),IPREC(3)
      DATA NTOT/ 1, 3, 6, 8,    14, 20, 26/
      DATA NHEX /1,4,3,2,   1,5,8,4,   1,2,6,5,    5,6,7,8,
     +            2,3,7,6,   3,4,8,7/
      DATA IPREC /3,1,2/
      IA     = IANOP5
      DO 10 L=1,NE
         CALL CLNOPO(M,M,IANOP2,IANOP4,IA,NCGE,NDSDE,NNO,NNOD,
     +               NPO,NPOI,COOR,NREF)
         LONG  = NTOT(NCGE)
         NBS   = NBSOME(NCGE)
         NFA   = NBARET(NCGE)
         IDEB  = NBS + NFA+1
         DO 2 K=IDEB,LONG
            DO 2 NO = 1,NBRE
            IF ( NREF(K) .EQ. NREFE(NO)) THEN
               NOFAC = K - IDEB+1
               DO 1 J = 1,NDIM
                  J1  = IPREC(J)
                  J2  = IPREC(J1)
                  SURF= (COOR(J1,NHEX(2,NOFAC))-COOR(J1,NHEX(1,NOFAC)))
     +                 *(COOR(J2,NHEX(4,NOFAC))-COOR(J2,NHEX(1,NOFAC)))
     +                 +(COOR(J1,NHEX(4,NOFAC))-COOR(J1,NHEX(3,NOFAC)))
     +                 *(COOR(J2,NHEX(2,NOFAC))-COOR(J2,NHEX(3,NOFAC)))
     +                 -(COOR(J2,NHEX(2,NOFAC))-COOR(J2,NHEX(1,NOFAC)))
     +                 *(COOR(J1,NHEX(4,NOFAC))-COOR(J1,NHEX(1,NOFAC)))
     +                 -(COOR(J2,NHEX(4,NOFAC))-COOR(J2,NHEX(3,NOFAC)))
     +                 *(COOR(J1,NHEX(2,NOFAC))-COOR(J1,NHEX(3,NOFAC)))
                  DO 11 KK = 1,NDIM
                     R(KK) = R(KK) - (E1(NDSDE)*F(1,KK,J,L) -
     +                       ART(1,KK,J,L)) * SURF*.5
   11            CONTINUE
    1         CONTINUE
              GO TO 10
           END IF
    2    CONTINUE
   10 CONTINUE
      WRITE(IINFO('I'),100) (I,R(I),I=1,NDIM)
  100 FORMAT(' REACTION : ',3('R(',I1,')=  ',D15.7))
      END
