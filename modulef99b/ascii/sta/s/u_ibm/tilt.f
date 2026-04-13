      SUBROUTINE TILT()
      CHARACTER SINO*1
      WRITE(*,*)
     .'TILT: Errore irrecuperabile - Terminazione forzata del programma'
      DO 100,IU=10,99
100      CLOSE(IU)
      WRITE(*,*)
     .'      Vuoi l''ABEND  per la sequenza delle chiamate ? (Si/No)'
      READ (*,'(A)') SINO
      IF(SINO.NE.'S') STOP 'by TILT subroutine'
**--> Esegue una chiamata a ERRTRA per avere il trace.
      CALL ERRTRA
      STOP 'TRACE by TILT subroutine'
      END
