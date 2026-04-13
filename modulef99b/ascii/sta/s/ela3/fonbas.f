      SUBROUTINE FONBAS(NDIM,NDIMS,NNO,NPO,NPI,VP,VP1,VDPQ2,VDPQ1,X,Y,Z,
     +                 VDPELC,XINT,YINT,ZINT,DELTA,DFINV,DF,INDIC,LVECT)
C .....................................................................
C BUT : CALCULER  SUR L'ELEMENT COURANT, AU POINTS D'INTEGRATION
C ---      -  LES VALEURS DES GRADIENTS DES FONCTIONS DE BASE  (VDPELC)
C          -  LES VALEURS DES JACOBIENS                        (DELTA)
C          -  LES COORDONNEES DES POINTS D'INTEGRATION
C .....................................................................
C PROGRAMMEUR : MARINA VIDRASCU  INRIA 1989
C .....................................................................
C PARAMETRES D'ENTREE :
C -------------------
C  NDIM           :  DIMENSION
C  NDIMS          :  3 VOLUME
C                    2 SURFACE
C  NNO            :  NOMBRE DE NOEUDS
C  NPO            :  NOMBRE DE POINTS
C  NPI            :  NOMBRE DE POINTS D'INTEGRATION
C  VP             :  VALEUR DES POLYNOMES DE BASE (FONCTIONS)
C  VP1            :  VALEUR DES POLYNOMES DE BASE (GEOMETRIE - FT)
C  VDPQ2          :  DERIVEES DES POLYNOMES DE BASE (FONCTIONS)
C  VDPQ1          :  DERIVEES DES DES POLYNOMES DE BASE (GEOMETRIE - FT)
C  X,Y,Z          :  COORDONNEES DES POINTS
C  VDPELC         :  DERIVEES DES POLS DE BASE SUR ELEMENT  COURANT
C PARAMETRES DE SORTIE :
C --------------------
C  XINT,YINT,ZINT :  COORDONNEES DES POINTS D'INTEGRATION
C  DELTA          :  JACOBIEN
C  INDIC          :  1 CALCUL DES DERIVEES DES POLYNOMES
C                    2 CALCUL DES COORDONNEES DES POINTS D'INTEGRATION
C                    3 CALCUL DE DELTA
C ---------------------------------------------------------------------
      DIMENSION  VP(NNO,NPI),VP1(NPO,NPI),VDPQ2(NDIM,NNO,NPI),
     +           VDPQ1(NDIMS,NPO,NPI),X(LVECT,NPO),Y(LVECT,NPO),
     +           Z(LVECT,NPO),VDPELC(LVECT,NDIM,NNO,NPI),XINT(LVECT,NPI)
     +           ,YINT(LVECT,NPI),ZINT(LVECT,NPI),DELTA(LVECT,NPI),
     +           DF(LVECT,NDIMS,3),DFINV(LVECT,3,3)
      DOUBLE PRECISION DELTA,DF,DFINV,VP,VP1,VDPQ2,VDPQ1,VDPELC
      DO 25 L=1,NPI
C
         DO 21 I = 1,NDIMS
         DO 21 J = 1,NDIM
         DO 21 LV = 1,LVECT
            DF(LV,I,J) = 0
  21     CONTINUE
C
         DO 1 I=1,NDIMS
         DO 1 N=1,NPO
         DO 1 LV = 1,LVECT
            DF(LV,I,1) = DF(LV,I,1) + VDPQ1(I,N,L) * X(LV,N)
            DF(LV,I,2) = DF(LV,I,2) + VDPQ1(I,N,L) * Y(LV,N)
            DF(LV,I,3) = DF(LV,I,3) + VDPQ1(I,N,L) * Z(LV,N)
   1     CONTINUE
         IF (NDIMS .EQ. 3) THEN
           DO 11 LV = 1,LVECT
            DFINV(LV,1,1) = DF(LV,2,2)*DF(LV,3,3)-DF(LV,2,3)*DF(LV,3,2)
            DFINV(LV,2,2) = DF(LV,1,1)*DF(LV,3,3)-DF(LV,3,1)*DF(LV,1,3)
            DFINV(LV,3,3) = DF(LV,1,1)*DF(LV,2,2)-DF(LV,2,1)*DF(LV,1,2)
            DFINV(LV,1,2) = DF(LV,1,3)*DF(LV,3,2)-DF(LV,1,2)*DF(LV,3,3)
            DFINV(LV,2,1) = DF(LV,2,3)*DF(LV,3,1)-DF(LV,2,1)*DF(LV,3,3)
            DFINV(LV,1,3) = DF(LV,1,2)*DF(LV,2,3)-DF(LV,1,3)*DF(LV,2,2)
            DFINV(LV,3,1) = DF(LV,2,1)*DF(LV,3,2)-DF(LV,2,2)*DF(LV,3,1)
            DFINV(LV,2,3) = DF(LV,2,1)*DF(LV,1,3)-DF(LV,2,3)*DF(LV,1,1)
            DFINV(LV,3,2) = DF(LV,3,1)*DF(LV,1,2)-DF(LV,3,2)*DF(LV,1,1)
C
            DELTA(LV,L) = DF(LV,1,1) * DFINV(LV,1,1) +
     +                    DF(LV,2,1) * DFINV(LV,1,2) +
     +                    DF(LV,3,1) * DFINV(LV,1,3)
 11       CONTINUE
         ELSE
C
          DO 12 LV = 1,LVECT
            DELTA(LV,L) = SQRT(
     +                 (DF(LV,1,1)*DF(LV,2,2)-DF(LV,1,2)*DF(LV,2,1))**2
     +               + (DF(LV,1,2)*DF(LV,2,3)-DF(LV,1,3)*DF(LV,2,2))**2
     +               + (DF(LV,1,3)*DF(LV,2,1)-DF(LV,1,1)*DF(LV,2,3))**2)
 12       CONTINUE
         END IF
         IF (INDIC .GT. 0 .AND. INDIC .LE. 2) THEN
C
CCCC        CALL AB0VD(3,3,NNO,DFINV(1,1,L),VDPQ2(1,1,L),VDPELC))
          DO 2 I = 1,3
           DO 2 J = 1,NNO
           DO 2 LV = 1,LVECT
              VDPELC(LV,I,J,L) =  DFINV(LV,I,1) * VDPQ2(1,J,L)  +
     +                            DFINV(LV,I,2) * VDPQ2(2,J,L)  +
     +                            DFINV(LV,I,3) * VDPQ2(3,J,L)
    2      CONTINUE
        END IF
C
        IF (INDIC .GE. 2) THEN
           DO 13 LV = 1,LVECT
              XINT(LV,L) = 0
              YINT(LV,L) = 0
              ZINT(LV,L) = 0
 13        CONTINUE
           DO 3 I=1,NPO
           DO 3 LV = 1,LVECT
              XINT(LV,L)  = XINT(LV,L) + VP1(I,L) * X(LV,I)
              YINT(LV,L)  = YINT(LV,L) + VP1(I,L) * Y(LV,I)
              ZINT(LV,L)  = ZINT(LV,L) + VP1(I,L) * Z(LV,I)
   3       CONTINUE
       END IF
 25   CONTINUE
      END
