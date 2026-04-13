      SUBROUTINE TRUNIT(UNIT)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     TROUVER UN NUMERO D'UNITE LIBRE, C'EST-A-DIRE CONNECTE A AUCUN
C     FICHIER. CE SOUS-PROGRAMME PRECEDE SOUVENT LE S.P. OUVRIR
C
C PARAMETRES DE SORTIE :
C     UNIT   : NUMERO D'UNITE DU FICHIER
C
C VERSION : IBM-VM/CMS
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - MARS 86
C----------------------------------------------------------------------
C UPDATE BY : G. SERIANI - OGS - TRIESTE (ITALY)   SEPTEMBER 1987
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      CHARACTER BUFF*80,DDNAME*2
      LOGICAL OP
*
*     LOGFL=IINFO('I')
      LOGFL=IINFO('STANDARD OUTPUT')
      STACK=IINFO('STANDARD INPUT')
*
10    DO 300,I=10,99
         INQUIRE(I,OPENED=OP)
         IF (OP) GOTO 300
C
         UNIT=I
         RETURN
 300   CONTINUE
C
C EVITER CALL ARRET(XX), QUI CREERAIT UN CIRCUIT AVEC LA BIBLI. UTIL
      WRITE (IINFO('I'), *)' ERREUR FATALE TRUNIT: IL N''Y A PLUS '
     &   ,'D''ETIQUETTE LIBRE',' ENTRE 10 ET 99'
      CALL TILT
      STOP ' SUBROUTINE TRUNIT '
      END
