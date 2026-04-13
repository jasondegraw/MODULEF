      SUBROUTINE HPLXNR(CRITER,MM,N)
      INTEGER N,MM
      REAL CRITER(MM,N)
C     TRIE LEXICOGRAPHIQUE SELON LES VALEURS DE CRITER(1,*) , CRITER(2,*
C       ...... CRITER(MM,*) CROISSANTES
C------------------------------------------------------------------
      INTEGER MAXM
      PARAMETER(MAXM=128)
      INTEGER L,R,J,I,K,M
      REAL CRIT(MAXM)
C
      IF(N.LE.1)THEN
        RETURN
      ENDIF
      IF(MM.GT.MAXM)THEN
        CALL WCHARI(MAXM,
     +     ' EST LE NOMBRE DE CHAMPS QUI SERONT TRIES!')                #FR
C    +     ' IS THE NUMBER OF FIELDS WHICH WILL BE SORTED!')            #GB
        CALL WCHARS('HPLXNR: DIMENTION TROP GRANDE')                    #FR
C       CALL WCHARS('HPLXNR: DIMENTION TOO BIG')                        #GB
      ENDIF
      M=MIN(MM,MAXM)
      L=N/2+1
      R=N
2     IF(L.LE.1)GOTO 20
      L=L-1
      DO 87655 K=1,M
        CRIT(K)=CRITER(K,L)
87655 CONTINUE
      GOTO 3
20    CONTINUE
      DO 87656 K=1,M
        CRIT(K)=CRITER(K,R)
87656 CONTINUE
      DO 87657 K=1,M
        CRITER(K,R)=CRITER(K,L)
87657 CONTINUE
      R=R-1
      IF(R.EQ.1)GOTO 999
3     J=L
4     I=J
      J=2*J
      IF(J-R.LT.0)THEN
        GOTO 5
      ELSEIF(J.EQ.R)THEN
        GOTO 6
      ELSE
        GOTO 8
      ENDIF
5     CONTINUE
      DO 87658 K=1,M
        IF(CRITER(K,J).LT.CRITER(K,J+1))THEN
          J=J+1
          GOTO 555
        ELSEIF(CRITER(K,J).GT.CRITER(K,J+1))THEN
          GOTO 555
        ENDIF
87658 CONTINUE
555   CONTINUE
6     CONTINUE
      DO 87659 K=1,M
        IF(CRIT(K).GT.CRITER(K,J))THEN
          GOTO 8
        ELSEIF(CRIT(K).LT.CRITER(K,J))THEN
          GOTO 666
        ENDIF
87659 CONTINUE
666   CONTINUE
      DO 87660 K=1,M
        CRITER(K,I)=CRITER(K,J)
87660 CONTINUE
      GOTO 4
8     CONTINUE
      DO 87661 K=1,M
        CRITER(K,I)=CRIT(K)
87661 CONTINUE
      GOTO 2
999   CONTINUE
      DO 87662 K=1,M
        CRITER(K,1)=CRIT(K)
87662 CONTINUE
      END
