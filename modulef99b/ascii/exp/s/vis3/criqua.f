      REAL FUNCTION CRIQUA(NCGE,COORP)
C ======================================================================
C BUT : RETOURNE LE CRITER DE QUALITE D'UN ELEMENT 3D
C ======================================================================
C ENTREE :
C    NCGE = TYPE DE LA GEOMETRIE DE L'ELEMENT
C    COORP = COORDONNEES DES POINTS
C SORTIE :
C     CRIQUA = NOTE ENTRE 0. ET 1.
C ======================================================================
C PROGRAMMEUR: A.GOLGOLAB
C CRITER FOURNI PAR E.SALTEL
C ======================================================================
C
      PARAMETER ( PARTET = 4.898979 )
      REAL COORP(3,*),V(3,15),U(3)
      INTEGER ITET(2,4)
      DATA ITET/1,3, 4,1, 5,2, 3,6/
C
      IF ( NCGE .EQ. 5 ) THEN
C                                   R INSCRIT
C        === TETRAEDRE : CRITER : ------------------  * 4 * SQR(3/2)
C                                   LONG + GRD COTE
C
C        R INSCRIT = VOLUME / SURFACE   POUR LE TETRAEDRE
C
         DO 1 I = 1 , 3
            V(I,1) = - COORP(I,1) + COORP(I,2)
            V(I,2) = - COORP(I,2) + COORP(I,3)
            V(I,3) = - COORP(I,3) + COORP(I,1)
            V(I,4) = - COORP(I,1) + COORP(I,4)
            V(I,5) = - COORP(I,2) + COORP(I,4)
            V(I,6) = - COORP(I,3) + COORP(I,4)
    1    CONTINUE
C
C        === VOLUME
         VOLUME = ABS(PRDMXT(V(1,1),V(1,3),V(1,4))) / 6.
C        === SURFACE
         SURFAC = 0.
         DO 2 I = 1 , 4
            CALL PRDVCT(V(1,ITET(1,I)),V(1,ITET(2,I)),U)
            SURFAC = SURFAC + 0.5 * SQRT( PRDSCL(U,U))
    2    CONTINUE
C
         RAYON = 3. * VOLUME / SURFAC
C        === LONGUEUR DU PLUS GRAND COTE
         DMAX = PRDSCL(V(1,1),V(1,1))
         DO 3 I = 2 , 6
            DMAX = MAX(DMAX,PRDSCL(V(1,I),V(1,I)))
    3    CONTINUE
C
         CRIQUA = RAYON / SQRT(DMAX) * PARTET
         RETURN
C
      ELSE
         PRINT*,' >> CRIQUA : CRITER NON PROGRAMME'
         CRIQUA = 0.
      ENDIF
      END
