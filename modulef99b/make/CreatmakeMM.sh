#!/bin/sh
# CreatmakeMM.sh : Cree le Makefile d'installation pour la machine
# desiree, avec Initialisation des variables utiles a l'installation

pwd=`pwd`

# racine et nom de la version de la bibliotheque MODULEF
cd .. 
racine=`pwd`
version=$2
#if [ `(cd $racine/ascii ; pwd)`  != `(cd $1/ascii ; pwd)` ]
#then echo Erreur la variable MR n\'a pas ete initialisee correctement dans
#     echo le fichier Makefile \(elle doit valoir : $racine\)
#    exit 1
#fi

# nom de la machine sur laquelle se fait l'installation
cd $1/ascii/sta/s
ls -d u_* | sed -e 's/u_//' | awk -f $1/make/machine.awk 
read machine

cd $pwd

if [ ! -d $racine/make/Install$machine ]
then mkdir $racine/make/Install$machine 
fi
makefile=$racine/make/Install$machine/Makefile
config=$racine/make/Install$machine/M_config

if [ -f $makefile ]
then 
  echo " Le Makefile d'installation pour la machine $machine existe deja"
  echo " Voulez vous le detruire et le creer a nouveau (oui non)"
  read reponse
  if [ $reponse = oui ] 
  then \rm -rf $racine/make/Install$machine
       mkdir $racine/make/Install$machine
  else echo " Poursuivez l'installation : "
       echo " 1) cd Install$machine"
       echo " 2) Verifiez eventuellement le contenu du fichier M_config"
       echo "    (Declaration des variables)"
       echo " 3) make"
       exit 0
  fi
fi

mv $racine/make/com_maj_min $racine/make/Install$machine/com_maj_min
$racine/make/configMM.sh $racine $machine $version $config $racine/make/Install$machine/com_maj_min
echo 'include ./M_config' >> $makefile
cat $racine/make/makefile.mm >> $makefile

echo " Poursuivez l'installation :"
echo " 1) cd Install$machine"
echo " 2) Verifiez le contenu du fichier M_config"
echo "    (Declaration des variables)"
echo " 3) make"
exit 0
