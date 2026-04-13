      SUBROUTINE ORDTRA(XX,YY,ZZ,SOL,NTRI)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ORDONNER LES TRIANGLES P1 SELON LEUR DISTANCE A L'OBSERVATEUR
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      XX , YY , ZZ  : COORDONNEES DES TRIANGLES
C      SOL           : SOLUTION AUX SOMMETS
C      NTRI          : NOMBRE DE TRIANGLES
C  SORTIE :
C  ------
C      LES MEMES PARAMETRES ORDONNEES DANS LE SENS DECROISSANT DES DIST
C
C  REMARQUE :
C      CETTE PROCEDURE NE PREVOIT QUE LES CAS DE TRIANGLES P2 OU
C      QUADRAGLES P2 ,DANS UN ESPACE TRIDIMENSIONNEL DECOUPE EN
C      TRIANGLE P1 PAR 'RANPQ3'
C      LE TESTE EST APPROXIMATIF !
C =====================================================================
C  PROGRAMMEUR : A.GOLGOLAB  INRIA-SEPTEMBRE 1987
C =====================================================================
C
      DIMENSION XX(*),YY(*),ZZ(*),SOL(*),OBS(3),IDECAL(4),IORDRE(4),
     +          IPLACE(4),DISTCG(4),IELEM(4)
C
      COMMON/ COMOBS / OBS
C
  100 FORMAT( ' %% ERREUR ORDTRA : NTRI = ',I2 )
      IMPRIM = IINFO('IMPRIMANTE')
C
C === INITIALISATION
      DO 10 I = 1 , 4
         IPLACE(I) = I
         IORDRE(I) = I
         IELEM(I)  = I
   10 CONTINUE
C === DECALAGE SUIVANT LE TYPE D'ELEMENT
      IF ( NTRI .EQ. 16 ) THEN
         NPO = 12
         IDECAL(1) = 0
         IDECAL(2) = 12
         IDECAL(3) = 24
         IDECAL(4) = 36
      ELSE IF ( NTRI .EQ. 4 ) THEN
         NPO = 3
         IDECAL(1) = 0
         IDECAL(2) = 3
         IDECAL(3) = 6
         IDECAL(4) = 9
      ELSE
         WRITE ( IMPRIM,100 ) NTRI
         RETURN
      ENDIF
C === DISTANCE DES CG A L'OBSERVATEUR
      IF ( NTRI .EQ. 16 ) THEN
         DO 1 I=1,4
            DISTCG(I) = ( OBS(1) - XX(IDECAL(I)+3) ) ** 2  +
     +                  ( OBS(2) - YY(IDECAL(I)+3) ) ** 2  +
     +                  ( OBS(3) - ZZ(IDECAL(I)+3) ) ** 2
    1    CONTINUE
      ELSE
         DISTCG(1) = ( OBS(1) - XX(IDECAL(1)+1) ) ** 2  +
     +               ( OBS(2) - YY(IDECAL(1)+1) ) ** 2  +
     +               ( OBS(3) - ZZ(IDECAL(1)+1) ) ** 2
         DO 7 I=2,3
            DISTCG(I) = ( OBS(1) - XX(IDECAL(I)+2) ) ** 2  +
     +                  ( OBS(2) - YY(IDECAL(I)+2) ) ** 2  +
     +                  ( OBS(3) - ZZ(IDECAL(I)+2) ) ** 2
    7   CONTINUE
        DISTCG(4) = ( DISTCG(1) + DISTCG(2) + DISTCG(3) ) / 3.
      ENDIF
C === ORDRE DES DISTANCES
      DO 2 I=1,3
         DO 3 J=I+1,4
            IF ( DISTCG(I) .LT. DISTCG(J) ) THEN
               CALL SWAPR( DISTCG(I) , DISTCG(J) )
               CALL SWAPI( IORDRE(I) , IORDRE(J) )
            ENDIF
    3    CONTINUE
    2 CONTINUE
C === IORDRE CONTIENT DANS L'ORDRE LES NUMEROS DES SOUS DOMAINES A
C     TRACER
C === ORDONNER SEQUENTIELLEMENT XX , YY , ZZ , SOL
      DO 4 JX = 1,3
         I = IORDRE(JX)
         IX = IPLACE(I)
         IF ( JX .NE. IX ) THEN
            J = IELEM(JX)
            IDEC = IDECAL(I)
            JDEC = IDECAL(J)
            DO 6 K = 1 , NPO
               CALL SWAPR( XX(IDEC+K) , XX(JDEC+K) )
               CALL SWAPR( YY(IDEC+K) , YY(JDEC+K) )
               CALL SWAPR( ZZ(IDEC+K) , ZZ(JDEC+K) )
               CALL SWAPR( SOL(IDEC+K) , SOL(JDEC+K) )
    6       CONTINUE
            CALL SWAPI( IDECAL(I) , IDECAL(J) )
            CALL SWAPI( IPLACE(I) , IPLACE(J) )
            IELEM(IX) = J
            IELEM(JX) = I
         ENDIF
    4 CONTINUE
      END
