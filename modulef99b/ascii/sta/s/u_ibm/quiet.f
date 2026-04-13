      SUBROUTINE QUIET(COMAND,CMSRC)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     EXECUTER UN COMMANDE CMS SANS ECHO.
C
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : G. SERIANI - OGS - OCTOBER 87
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      CHARACTER*(*) COMAND
      CALL CMSCMD('SET CMSTYPE HT',CMS,NSTACK)
      CALL CMSCMD(COMAND,CMSRC,NSTACK)
      CALL CMSCMD('SET CMSTYPE RT',CMS,NSTACK)
      RETURN
      END
