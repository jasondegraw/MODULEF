      SUBROUTINE CONTO2(NE,NSIMP,NVOIS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : VERIFIER LA FERMETURE DE NVOIS POUR TOUS LES ELEMENTS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PLG   INRIA 1991
C  ...................................................................
      DIMENSION NVOIS(3,NE),NSIMP(3,NE),NUM1(2),NUM2(2)
      DIMENSION NFACE(2,3),ITRI(3),ISOM1(3),ISOM2(3)
      DATA NFACE/ 3,2, 1,3, 2,1/
C
      IMPRIM = IINFO('IMPRIMANTE')
C
C      KFLAG = 0
      WRITE (IMPRIM,100) NE
      DO 10 I=1,NE
C        ---------------------------------------   PRENDRE L'ELEMENT I
         IF ( NSIMP(1,I) .LE. 0 ) GO TO 10
C        ------   PREMIER CONTROLE : VOISINAGE DOUBLE = CHEVAUCHEMENT
         DO 1 J=1,3
C           ---   LES 4 VOISINS :
            ITRI(J) = ABS( NVOIS(J,I) )
   1  CONTINUE
         DO 2 J=1,3
            DO 3 K=J+1,3
               IF ( ITRI(J) .EQ. 0  .OR. ITRI(K) .EQ. 0 ) GO TO 121
               IF ( ITRI(J) .EQ. ITRI(K) ) THEN
                  IEL =ITRI(J)
                  DO 4 KK=1,3
                     ISOM1(KK) = NSIMP(KK,I)
   4              CONTINUE
                  DO 5 KK=1,3
                     ISOM2(KK) = ABS( NSIMP(KK,IEL))
   5               CONTINUE
                  CALL TRIEN1(ISOM1,3)
                  CALL TRIEN1(ISOM2,3)
                  IF ( ISOM1(1) .EQ. ISOM2(1) ) THEN
                     IF ( ISOM1(2) .EQ. ISOM2(2) ) THEN
                         IF ( ISOM1(3) .EQ. ISOM2(3) ) THEN
                             WRITE (IMPRIM,200) I,ITRI(J),ITRI(K)
                         END IF
                      END IF
                  END IF
                  WRITE (IMPRIM,300)
                  WRITE (IMPRIM,400) I
                  WRITE (IMPRIM,500) I,(NSIMP(KKKK,I),KKKK=1,3)
                  WRITE (IMPRIM,600) I,(NVOIS(KKKK,I),KKKK=1,3)
                  WRITE (IMPRIM,300)
                  IEL = ITRI(J)
                  WRITE (IMPRIM,400) IEL
                  WRITE (IMPRIM,500) IEL,(NSIMP(KKKK,IEL),KKKK=1,3)
                  WRITE (IMPRIM,600) IEL,(NVOIS(KKKK,IEL),KKKK=1,3)
                  IEL = ITRI(K)
                  WRITE (IMPRIM,400) IEL
                  WRITE (IMPRIM,500) IEL,(NSIMP(KKKK,IEL),KKKK=1,3)
                  WRITE (IMPRIM,600) IEL,(NVOIS(KKKK,IEL),KKKK=1,3)
               END IF
    3       CONTINUE
    2    CONTINUE
  121    CONTINUE
C        ------  DEUXIEME CONTROLE
         DO 9 J=1,3
            IEL = ABS( NVOIS(J,I) )
            IF ( IEL .NE. 0 ) THEN
                  DO 90 KK=1,3
                     ISOM1(KK) = NSIMP(KK,I)
  90            CONTINUE
                  DO 91 KK=1,3
                     ISOM2(KK) = ABS( NSIMP(KK,IEL) )
  91            CONTINUE
                  CALL TRIEN1(ISOM1,3)
                  CALL TRIEN1(ISOM2,3)
C                     ---   VOISIN AVEC LUI-MEME ?
                  IF ( ISOM1(1) .EQ. ISOM2(1) ) THEN
                     IF ( ISOM1(2) .EQ. ISOM2(2) ) THEN
                        IF ( ISOM1(3) .EQ. ISOM2(3) ) THEN
                           WRITE (IMPRIM,700) I,IEL
                           WRITE (IMPRIM,800) I
                           WRITE (IMPRIM,500) I,(NSIMP(KKKK,I),KKKK=1,3)
                           WRITE (IMPRIM,600) I,(NVOIS(KKKK,I),KKKK=1,3)
                           WRITE (IMPRIM,300)
                           WRITE (IMPRIM,800) IEL
                       WRITE (IMPRIM,500) IEL,(NSIMP(KKKK,IEL),KKKK=1,3)
                       WRITE (IMPRIM,600) IEL,(NVOIS(KKKK,IEL),KKKK=1,3)
                           CALL TILT
                        END IF
                     END IF
                  END IF
C               ITEST = 0
               DO 8 K=1,3
C                 VOISINAGE DES 4 VOISINS :
                  JEL = ABS( NVOIS(K,IEL) )
                  IF ( JEL .NE. I ) THEN
C                     POURSUITE
                  ELSE
C                     RETROUVE
C                      KFLAG = 0
C                     VERIFIER EFFECTIVEMENT
                      IFA = J
                      IFA1 = K
                      DO 20 KKK=1,2
                         NUM1(KKK) = NSIMP( NFACE(KKK,IFA),I)
                         NUM2(KKK) = ABS( NSIMP( NFACE(KKK,IFA1),IEL) )
   20                 CONTINUE
                      ITEST = 0
                      IF ( NUM1(1) .EQ. NUM2(2) ) THEN
                         IF ( NUM1(2) .EQ. NUM2(1) ) THEN
C                               ITEST = 1
                               GO TO 21
                         END IF
                       END IF
                      IF ( ITEST .EQ. 0  .AND. K .EQ. 3 ) THEN
                          WRITE (IMPRIM,900) I,IEL
                          WRITE (IMPRIM,500) I,(NSIMP(KKKK,I),KKKK=1,3)
                          WRITE (IMPRIM,600) I,(NVOIS(KKKK,I),KKKK=1,3)
                      WRITE (IMPRIM,500) IEL,(NSIMP(KKKK,IEL),KKKK=1,3)
                      WRITE (IMPRIM,600) IEL,(NVOIS(KKKK,IEL),KKKK=1,3)
                          WRITE (IMPRIM,1000) NUM1,NUM2
                          CALL TILT
                      END IF
   21                 CONTINUE
                      GO TO 7
                  END IF
    8          CONTINUE
C               KFLAG = 1
               WRITE (IMPRIM,900) I,IEL
               WRITE (IMPRIM,500) I,(NSIMP(KKKK,I),KKKK=1,3)
               WRITE (IMPRIM,600) I,(NVOIS(KKKK,I),KKKK=1,3)
               WRITE (IMPRIM,500) IEL,(NSIMP(KKKK,IEL),KKKK=1,3)
               WRITE (IMPRIM,600) IEL,(NVOIS(KKKK,IEL),KKKK=1,3)
               CALL TILT
            END IF
    7       CONTINUE
    9    CONTINUE
   10 CONTINUE
      WRITE (IMPRIM,1100) NE
C
  100 FORMAT(' CONTO2 : DEBUT VERIFICATION POUR ',I6,' ELEMENTS')       #F
  200 FORMAT(' %% CONTO2 : ELEMENT ',I6,' VOISIN DE ',I6,' ET ',I6)     #F
  300 FORMAT(' %% CONTO2 : DOUBLE VOISIN' )                             #F
  400 FORMAT(' CONTO2(12) : ELEMENT ',I6)                               #F
  500 FORMAT('     CONTO2 : SOMMETS DE ',I6,' : ',3I6)                  #F
  600 FORMAT('     CONTO2 : VOISINS DE ',I6,' : ',3I6)                  #F
  700 FORMAT(' %% CONTO2 : ELEMENT ',I6,'  = ',I6,' SON VOISIN')        #F
  800 FORMAT(' CONTO2(13) : ELEMENT ',I6)                               #F
  900 FORMAT(' CONTO2(1) : ELEMENTS ',I6,' ET ',I6)                     #F
 1000 FORMAT(' FACE : ',2I6,' ET ',2I6)                                 #F
 1100 FORMAT(' CONTO2 : FERMETURE COMPLETE OK POUR ',I6,' ELEMENTS')    #F
C
C 100 FORMAT(' CONTO2 : START VERIFICATION FOR ',I6,' ELEMENTS')        #GB
C 200 FORMAT(' %% CONTO2 : ELEMENT ',I6,' NEXT TO ',I6,' AND ',I6)      #GB
C 300 FORMAT(' %% CONTO2 : DOUBLE NEIGHBOUR' )                          #GB
C 400 FORMAT(' CONTO2(12) : ELEMENT ',I6)                               #GB
C 500 FORMAT('     CONTO2 : VERTICES OF ',I6,' : ',3I6)                 #GB
C 600 FORMAT('     CONTO2 : NEIGHBOURS OF ',I6,' : ',3I6)               #GB
C 700 FORMAT(' %% CONTO2 : ELEMENT ',I6,'  = ',I6,' ITS NEIGHBOUR')     #GB
C 800 FORMAT(' CONTO2(13) : ELEMENT ',I6)                               #GB
C 900 FORMAT(' CONTO2(1) : ELEMENTS ',I6,' AND ',I6)                    #GB
C1000 FORMAT(' FACE : ',2I6,' AND ',2I6)                                #GB
C1100 FORMAT(' CONTO2 : CLOSING COMPLETE OK FOR ',I6,' ELEMENTS')       #GB
C
      END
