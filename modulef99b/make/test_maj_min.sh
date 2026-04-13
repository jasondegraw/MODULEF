#!/bin/sh

# on recherche quelle commande permet de transformer toutes les majuscules 
# contenus dans un fichier en minuscules
dir=$1

# Possibilite 1
tr '[A-Z]' '[a-z]' < $dir/test_maj > /tmp/test_min.$$
if diff /tmp/test_min.$$ $dir/test_min >/dev/null
then echo "tr '[A-Z]' '[a-z]'"
     \rm /tmp/test_min.$$
     exit 0
fi

# Possibilite 2
tr "[:upper:]" "[:lower:]" < $dir/test_maj > /tmp/test_min.$$
if diff /tmp/test_min.$$ $dir/test_min >/dev/null
then echo 'tr "[:upper:]" "[:lower:]"'
     \rm /tmp/test_min.$$
     exit 0
fi

# Possibilite 3
tr '[abcdefghijklmnopqrstuvwxyz]' '[ABCDEFGHIJKLMNOPQRSTUVWXYZ]' < $dir/test_maj > /tmp/test_min.$$
if diff /tmp/test_min.$$ $dir/test_min >/dev/null
then echo "tr '[abcdefghijklmnopqrstuvwxyz]' '[ABCDEFGHIJKLMNOPQRSTUVWXYZ]'"
     \rm /tmp/test_min.$$
     exit 0
fi

# Possibilite 4
tr [abcdefghijklmnopqrstuvwxyz] [ABCDEFGHIJKLMNOPQRSTUVWXYZ] < $dir/test_maj > /tmp/test_min.$$
if diff /tmp/test_min.$$ $dir/test_min >/dev/null
then echo 'tr [abcdefghijklmnopqrstuvwxyz] [ABCDEFGHIJKLMNOPQRSTUVWXYZ]'
     \rm /tmp/test_min.$$
     exit 0
fi

# La commande permettant de transformer toutes les majuscules 
# contenus dans un fichier en minuscules n'a pas ete trouve
echo ""
exit 0
