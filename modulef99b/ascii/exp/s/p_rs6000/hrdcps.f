      SUBROUTINE HRDCPS
C **********************************************************************
C     BUT : HARDCOPY DE L'ECRAN SUR UN DRIVER
C     -----
C **********************************************************************
      CALL WCHARS('TYPE DE L''IMPRIMANTE DESIREE :')
      CALL WCHARS('     0 : TEKTRO COULEUR')
      CALL WCHARS('     1 : LASER NOIR-BLANC')
      CALL WCHARS('     2 : LASER GRISEE')
      CALL RINTG('CHOISISSEZ',it,0,2)
      IF  ( IT.EQ.0 )  THEN
        CALL SYSTEM ( 'snapshoot hardcp.sc.c' )
        CALL SYSTEM ( 'lp -dtek93 -c hardcp.sc.c' )
        CALL SYSTEM ( 'rm hardcp.sc.c' )
      ELSE
        CALL SYSTEM ( 'snapshoot hardcp.sc' )
        CALL wchars(' 0 : FEUILLE HORIZONTALE')
        call wchars(' 1 : FEUILLE VERTICALE')
        CALL rintg('CHOISISEZ',if,0,1)
        IF  ( IF.EQ.0 .AND. IT.EQ.1 )  THEN
           print*,'executer  /usr/people1/scratch/grlib/hard.bh4'
        ELSE IF  ( IF.EQ.0 .AND. IT.EQ.2 )  THEN
           print*,'executer  /usr/people1/scratch/grlib/hard.gh4'
        ELSE IF  ( IF.EQ.1 .AND. IT.EQ.1 )  THEN
           print*,'executer  /usr/people1/scratch/grlib/hard.bv4'
        ELSE
           print*,'executer  /usr/people1/scratch/grlib/hard.gv4'
        ENDIF
        print*,'effacer ensuite les fichiers   hardcp.sc hardcp.ps'
c        CALL SYSTEM ( 'rm hardcp.sc hardcp.ps' )
      ENDIF
      END
