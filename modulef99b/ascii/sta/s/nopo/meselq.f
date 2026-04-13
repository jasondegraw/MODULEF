      SUBROUTINE MESELQ(COOR,SIMP,I,QUAL,SURFAC,IRET)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MESURER LA QUALITE DU QUADRANGLE I
C  ---  
C  OUT :
C  ---   IRET = 0 : OK
C               1 : NON CONVEXE
C               2 : NEGATIF
C               3 : CROISE POSITIF OU NEGATIF  
C               4 : ELEMENT NON EXISTANT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C COOR : COORDONNEES DES POINTS
C SIMP : NUMEROS DES SOMMETS DES ELEMENTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE 1989
C  ...................................................................
      REAL      COOR(2,*),QUALT(4),SUR(4)
      INTEGER   SIMP(4,*),TIMP(3),INDNEG(4)
      REAL      A(2,4),SEUIL
      INTEGER   MB(4),JRET(4)
C     --------------------------------------------------------
C     ------   COEFFICIENT DE NORMALISATION :  ALPHA    ------
C     --------------------------------------------------------
      ALPHA =   SQRT(6.) * ( 2. + SQRT(2.) ) /  6. 
C     ---   SEUIL D'ALIGNEMENT : 
      SEUIL = 1. / 15.
C      
      DO 1 J=1,4
         MB(J) = SIMP(J,I)
    1 CONTINUE
      IF ( MB(1) .LE. 0 ) THEN
         QUAL   = 0. 
         SURFAC = 0.
         IRET   = 4
         RETURN
      END IF
      DO 3 J=1,4
         DO 2 K=1,2
    2    A(K,J) = COOR(K,MB(J))
    3 CONTINUE
C     
      TIMP(1) = 1
      TIMP(2) = 2
      TIMP(3) = 3 
      CALL MESELE(A,TIMP,1,QUALT(1),SUR(1),JRET(1))
      TIMP(1) = 2
      TIMP(2) = 3
      TIMP(3) = 4 
      CALL MESELE(A,TIMP,1,QUALT(2),SUR(2),JRET(2))
      TIMP(1) = 3
      TIMP(2) = 4
      TIMP(3) = 1 
      CALL MESELE(A,TIMP,1,QUALT(3),SUR(3),JRET(3))
      TIMP(1) = 4
      TIMP(2) = 1
      TIMP(3) = 2 
      CALL MESELE(A,TIMP,1,QUALT(4),SUR(4),JRET(4)) 
C
      QUAMIN =  MIN(QUALT(1),QUALT(2),QUALT(3),QUALT(4)) 
      QUASOM =  (QUALT(1)+QUALT(2)+QUALT(3)+QUALT(4))/4. 
      QUAL = ALPHA * ( 9. * QUAMIN + QUASOM ) / 10. 
      INEG = 0
      DO 4 J=1,4  
         INDNEG(J) = 0
         IF ( JRET(J) .EQ. 2 .OR. QUALT(J) .LE. SEUIL ) THEN
            INEG = INEG + 1 
            INDNEG(J) = J
         END IF
    4 CONTINUE
      IF ( INEG .EQ. 0 ) THEN
         IRET = 0 
C        ---  MOYENNE DES 2 COMBINAISONS   ---
         SURFAC = ( SUR(1) + SUR(2) + SUR(3) + SUR(4) ) / 2.
      ELSE IF ( INEG .EQ. 1 ) THEN
         IRET = 1 
         DO 5 J=1,4 
            IF ( INDNEG(J) .NE. 0 ) THEN  
C        ---  LE TRIANGLE NEGATIF   ---
               SURFAC = SUR(J)
               RETURN
            END IF
    5    CONTINUE
      ELSE IF ( INEG .EQ. 2 ) THEN
         IRET = 3 
         SURFAC = 0.
         DO 6 J=1,4 
            IF ( INDNEG(J) .NE. 0 ) THEN  
C        ---  LES 2  TRIANGLES NEGATIFS   ---
               SURFAC = SURFAC + SUR(J)
            END IF
    6    CONTINUE
      ELSE 
         IRET = 2 
         SURFAC = 0.
         DO 7 J=1,4 
            IF ( INDNEG(J) .NE. 0 ) THEN  
C        ---  LES  TRIANGLES NEGATIFS   ---
               SURFAC = SURFAC + SUR(J)
            END IF
    7    CONTINUE
      END IF   
      END
