      SUBROUTINE TASPOI(NSIMP,NE,NVOIS,P,LISTE,LONG,LONMAX)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TOUVER TOUT LES TRIANGLES DE SOMMETS P
C     ---   ( LISTE(1) = IDEP SI CONNU OU 0 SINON )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1989
C     ...............................................................
      INTEGER P,NSIMP(3,*),NVOIS(3,*)
      INTEGER LISTE(*),PERMU(3)
      DATA PERMU /2,3,1/
      
  100 FORMAT(' %% TASPOI : ERREUR DE DEPART ',I6,I6)                    #F
  200 FORMAT(' %% TASPOI : OVERFLOW, CAS 1 ')                           #F
  300 FORMAT(' %% TASPOI : OVERFLOW, CAS 2 ')                           #F
C 100 FORMAT(' %% TASPOI : STARTING ERROR ',I6,I6)                      #GB
C 200 FORMAT(' %% TASPOI : OVERFLOW, CASE 1 ')                          #GB
C 300 FORMAT(' %% TASPOI : OVERFLOW, CASE 2 ')                          #GB
C
      IMPRIM = IINFO('IMPRIMANTE')
C      ---   LE PREMIER ELEMENT CONTENANT P :
      IFIN = LISTE(1)
      IF ( IFIN .EQ. 0 ) THEN
C         ---   RECHERCHE LOURDE :
          DO 1 I=1,NE
             DO 1 J=1,3
                IS = NSIMP(J,I)
                IF ( IS .EQ. P ) THEN
                   IFIN = I
                   GO TO 2
                END IF
    1     CONTINUE
    2     CONTINUE
      END IF
C      ---   DANS TOUT LES CAS : VERIFICATION :
      DO 3 IP=1,3
         IF ( P .EQ. NSIMP(IP,IFIN) )  GOTO 4
    3 CONTINUE
         WRITE (IMPRIM,100) IFIN,P
         LONG = 0
         STOP
C                            
4     LONG=1
      LISTE(1)=IFIN

5     IV = NVOIS(PERMU(IP),LISTE(LONG))
      IF (IV.EQ.0) THEN  
         WRITE(IMPRIM,*)' SOMMET DU BORD DANS TASPOI :',P
         LONG=0
         RETURN
      ELSE IF (IV.EQ.LISTE(1)) THEN
         RETURN
      ENDIF
      LONG=LONG+1
      LISTE(LONG)=IV  
      DO 6 IP =1,3
         IF ( P .EQ. NSIMP(IP,IV) ) GOTO 5
6     CONTINUE
      WRITE(IMPRIM,*)' PAS TROUVER ',P,' DANS TRIAN. ',IV
      CALL TILT
      END
      
