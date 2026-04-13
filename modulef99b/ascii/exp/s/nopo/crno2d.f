      SUBROUTINE CRNO2D (N2E,N2S,NES,NEST,NEFS,LPGDNS,LNO5S)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. CRNO2D
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER TABLEAU NOPO2 DE LA SD NOPO DECOUPEE EN TETRAEDRES
C  ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES EN ENTREE :
C   N2E TABLEAU NOPO2 D'ENTRE
C   NES       NB D'ELEMENTS TETRAEDRE                  (SD DECOUPEE)
C   NEST      NB D'ELEMENTS TRIANGLE                   (SD DECOUPEE)
C   NEFS      NB D'ELEMENTS FRONTALIER                 (SD DECOUPEE)
C   LPGDNS    LPGDN DU NOPO DE SORTIE (VOIR SD NOPO )  (SD DECOUPEE)
C   LNO5S     NB DE MOTS DU TABLEAU NOPO5              (SD DECOUPEE)
C  PARAMETRES EN SORTIE
C   N2S       TABLEAU NOPO2 DE SORTIE                  (SD DECOUPEE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT INRIA
C ......................................................................
      INTEGER N2E(27),N2S(27)
      DO 10 I =1,27
       N2S(I)=N2E(I)
   10 CONTINUE
      N2S(5) = NES + NEST
      DO 20 I = 6,13
       N2S(I) = 0
   20 CONTINUE
      N2S(8 ) = NEST
      N2S(10) = NES
      N2S(14) = NEFS
      N2S(24) = LPGDNS
      N2S(26) = LNO5S
      END
