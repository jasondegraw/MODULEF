      SUBROUTINE SOFOPE(ITERM,IPAR,IELEG)
C **********************************************************************
C     UTILITAIRE GRAPHIQUE PREPARATION A LA SOFTCOPIE D'UN DESSIN
C **********************************************************************
      DIMENSION IPAR(*)
C     MEMOIRE DE LA CHAINE 'STRING' POUR DEFDEV
      COMMON/COMTRC/STRING
      CHARACTER*72 STRING


      CALL TRSAUV
      CALL DEBSFT(ITERM,IPAR,IPAR(7),STRING)
      CALL INICOL
      CALL CLIP(.TRUE.)
      CALL TRNOFE(IELEG)
      END
