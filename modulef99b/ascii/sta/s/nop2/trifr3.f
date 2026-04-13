      SUBROUTINE TRIFR3(ADAPTE,PT,NSIMP,CORINI,COOR,NE,NP,NPDATA)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : REMISE A L'ECHELLE  (DE TRIHE3)
C   ---
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION COEF(2,2)
      INTEGER   NSIMP(3,*),ADAPTE
      DIMENSION PT(2,*),CORINI(2,*),COOR(2,*)
      COMMON/BOITEV/XMIN,XMAX,YMIN,YMAX,COEF
  100 FORMAT(/' ------  MAILLAGE FINAL                   ------ '/      #F
     +       ' NOMBRE DE POINTS                        (NP) : ',I6/     #F
     +       ' NOMBRE DE TRIANGLES                     (NE) : ',I6)     #F
C 100 FORMAT(/' ------  FINAL MESH                       ------ '/      #GB
C    +       ' NUMBER OF POINTS                        (NP) : ',I6/     #GB
C    +       ' NUMBER OF TRIANGLES                     (NE) : ',I6)     #GB
C     -----------------------------------------------------------
C     ------              REMISE                           ------
C     -----------------------------------------------------------
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
C     ---   DECALAGE DE 4 : LES SOMMETS DE LA BOITE ---
      DO 1 I=1,NE
         DO 1 J=1,3
            NSIMP(J,I) = NSIMP(J,I) - 4
    1 CONTINUE  
      IF ( ADAPTE .EQ. 0 ) THEN 
C        ---  REMISE DES COORDONNEES INITIALES  ---
         DO 2 I=1,NPDATA
            DO 2 J=1,2
               COOR(J,I) = CORINI(J,I)
    2    CONTINUE 
C        ---  RENORMALISATION POUR LES AUTRES   ---
         IF ( NP .GT. NPDATA + 12 ) THEN
            DO 3 I=NPDATA+1,NP 
               DO 3 J=1,2 
               COOR(J,I)  = ( PT(J,I+12) - COEF(2,J) ) / COEF(1,J)
    3       CONTINUE 
C           ---   DECALAGE DE 8 : LE BLINDAGE   ---
            DO 4 I=1,NE
               DO 4 J=1,3
                  IS = NSIMP(J,I)
                  IF ( IS .GT. NPDATA+8 ) THEN
                     NSIMP(J,I) = IS - 8
                  END IF
    4       CONTINUE
         END IF
         NP = NP - 4 - 8  
      ELSE
         DO 5 I=1,NPDATA  
            DO 5 J=1,2 
               COOR(J,I)  = ( PT(J,I+4) - COEF(2,J) ) / COEF(1,J)
    5    CONTINUE
         IF ( NP .GT. NPDATA + 12 ) THEN 
            DO 6 I=NPDATA+1,NP 
               DO 6 J=1,2 
               COOR(J,I)  = ( PT(J,I+12) - COEF(2,J) ) / COEF(1,J)
    6       CONTINUE
         END IF 
         DO 7 I=1,NE
            DO 7 J=1,3 
               IS = NSIMP(J,I)
               IF ( IS .GT. NPDATA + 8 ) THEN
                     NSIMP(J,I) = IS - 8
               END IF
    7    CONTINUE
         NP = NP - 4 - 8  
      END IF
      IF ( IMPRE .GE. 2 ) THEN
         WRITE (IMPRIM,100)  NP,NE
      END IF
      END
