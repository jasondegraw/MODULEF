      CHARACTER*32 FUNCTION PROFIC(I)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RETOURNER LE NOM DU FICHIER CREE PAR PROCAT ET LU PAR PROIMP
C ***
C *** FONCTION NON PORTABLE :
C *** RETOURNER UN NOM DE FICHIER ADMISSIBLE PAR LE SYSTEME :
C *** 'PRO.CAT', 'PROCAT', '/UDD/MODULEF/PROCAT.DIR', ...
C ***
C PARAMETRE D'ENTREE
C     I : INUTILISE (MAIS OBLIGATOIRE EN FORTRAN)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PROFIC = '/usr/people1/scratch/modulef/procat'
      END
