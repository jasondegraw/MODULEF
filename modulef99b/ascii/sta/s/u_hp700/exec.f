      SUBROUTINE EXEC(COM)
      CHARACTER*(*) COM

      CHARACTER*256 BUFFER
      INTEGER L

      DO 87655 L=MIN(LEN(COM),256),1,-1
        IF(COM(L:L).NE.' ')GOTO 1
87655 CONTINUE
1     CONTINUE
      IF (L.GE.255) THEN
         WRITE (*,*) 'EXEC : PLUS DE 255 CARACTERES'
         WRITE (*,*) '"',COM,'"'
         RETURN
      END IF
      BUFFER(1:L) = COM
      BUFFER(L+1:L+1) = CHAR(0)
cc      print*,' EXEC FORTRAN de "',buffer(1:L),'"'
      CALL EXEC_C(BUFFER(1:L+1))
      END
