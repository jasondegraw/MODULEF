      SUBROUTINE GDEBUG(TXT)
      SAVE
      CHARACTER*(*) TXT
      CHARACTER*255 BUF
 
      INTEGER COUNT,DEB,FIN
      INTEGER L,I
      DATA COUNT/0/
 
 
       L=LEN(TXT)
       PRINT*,'      CHARACTER*',L,' TXT',COUNT
       WRITE(BUF,'(A,I3,A,A,A)')
     +        '      PARAMETER(TXT',COUNT,'=''',TXT,''')'
       DEB=1
       DO 10 L=255,1,-1
         IF(BUF(L:L).NE.' ')GOTO 1
10     CONTINUE
1      CONTINUE
       FIN=L
       PRINT*,BUF(DEB:MIN(FIN,72))
       L=L-72
       DEB=DEB+72
2      CONTINUE
       IF(L.GT.0)THEN
         PRINT*,'    + ',BUF(DEB:DEB+65)
         L=L-65
         DEB=DEB+65
         GOTO 2
       ENDIF
       COUNT=COUNT+1
       END
