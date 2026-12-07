#!/bin/bash
#==========================================================================
# Procedura interattiva semplificata per costurire un nuovo progetto di
# estrazione su punti dall'archivio di analsi Icon.
#
#                                                 V1.0.0, Enrico 07/12/2026
#==========================================================================
# set -ex   # per attivare set -e, bisogna scommentare tutte le rige #e 
#set -x

#==========================================================================
# 0) Funzioni

#----------------------------------------------------------------------
# 0.1 Scrive a schermo l'help della procedura

function write_help
{
#       123456789012345678901234567890123456789012345678901234567890123456789012345
  echo "Uso: crea_progetto_light.sh progetto [-q query] [-c coord] [-grid N] [-fast] [-debug]"
  echo "Procedura interattiva semplificata per costurire un nuovo progetto di estrazione su punti dall'archivio di analsi Icon."
  echo ""
  echo "Parametri:"
  echo "  Progetto: stringa identificativa del progetto di estrazione"
  echo "  query    file con la query arkimet; può contenere piu' query, separate da un riga ""#"""
  echo "           default: ${AK_WORK_ROOT}/${progetto}/${progetto}.akq"
  echo "           template in  /usr/share/ma_utils/usr/share/ma_utils/template.akq.iama*/ "
  echo "  coord    file csv con le coordinate dei punti richiesti; tracciato: 'label',lon,lat"
  echo "           default: ${AK_WORK_ROOT}/${progetto}/${progetto}.coo"
  echo "  N        estrae una griglia di N*N punti centrata in ciascuna delle coordinate richieste"
  echo "  -fast    usare per estrazioni di pochi campi superificali; rende l'estrazione molto piu' veloce"
  echo "  -debug   alla fine delle elaborazioni, non cancella la dir dell'estrazione arkimet"
  echo "  -h       visualizza questo help e termina"
  echo ""
  echo "Variabili d'ambiente:"
  echo "  AK_ARC_ROOT:  root dei progetti archiviati; output finali (obbligatoria, no default)"
  echo "  AK_WORK_ROOT: root delle dir di lavoro dei progetti; file intermedi e namelist (obbligatoria, no default)"
  echo "  AK_TEMP:      root dir delle estrazioni arkimet; file temporanei di grandi dimensioni (default: $TEMP)"
  echo "  MA_UTILS_DAT: tabelle ma_utils (es.: ~/git/ma_utils/data); se non assegnata, usa: /usr/share/ma_utils"
  echo "  MA_UTILS_SVN: root della working copy ma_utils (es: ~eminguzzi/git/ma_utils); se non assegnata, usa /usr/libexec/ma_utils"
  echo ""
  echo "File di input necessari"
}

#==========================================================================
# 1) Preliminari

#--------------------------------------------------------------------------
# 1.1) Parametri da riga comando

# default
grid=1
seropt=""
proj=""
query=""
coord=""

# 1.1) Parsing
if [ $# -lt 1 ] ; then
  write_help
  exit
fi
mand_par=0
while [ $# -ge 1 ] ; do
  if [ `echo $1 | awk '{print $1}'` = '-h' ] ; then
    write_help
    exit
  elif [ `echo $1 | awk '{print $1}'` = '-q' ] ; then
    shift
    query=$1
    shift
  elif [ `echo $1 | awk '{print $1}'` = '-c' ] ; then
    shift
    coord=$1
    shift
  elif [ `echo $1 | awk '{print $1}'` = '-grid' ] ; then
    shift
    grid=$1
    shift
  elif [ `echo $1 | awk '{print $1}'` = '-fast' ] ; then
    seropt=$seropt" -split=day"
    shift
  elif [ `echo $1 | awk '{print $1}'` = '-debug' ] ; then
    seropt=$seropt" -debug"
    shift
    
  elif [ $mand_par -eq 0 ] ; then
    proj=$1
    mand_par=1
    shift
  else
    echo "Skip parametro non gestito "$1
    shift
  fi
done

#--------------------------------------------------------------------------
# 1.2) Controlli

if [ $mand_par -ne 1 ] ; then
  write_help
  exit
fi

# Directories
if [ -z $AK_ARC_ROOT ] ; then
  echo "Variabile \$AK_ARC_ROOT non assegnata"
  exit
fi
arc_dir=${AK_ARC_ROOT}/${proj}

if [ -z $AK_WORK_ROOT ] ; then
  echo "Variabile \$AK_WORK_ROOT non assegnata"
  exit
fi
mkdir -p ${AK_WORK_ROOT}/${proj}
if [ $? -ne 0 ] ; then
  echo "Errore creando ${AK_WORK_ROOT}/${proj}"
  exit
fi

if [ -z $AK_TEMP ] ; then
  echo "Warinig: variabile \$AK_TEMP non assegnata, la dir della query sara' in $TEMP"
  AK_TEMP=$TEMP
else
  mkdir -p $AK_TEMP
fi
  
# File query
if [ ! -z $query ] ; then
  if [ ! -s $query ] ; then
    echo "File $query non trovato"
    exit
  elif [ -f ${AK_WORK_ROOT}/${proj}/${proj}.akq ] ; then
    echo "Warning: il file ${AK_WORK_ROOT}/${proj}/${proj}.akq esiste gia': sovrascrivo? (Y/N)"
    read yn
    if [ $yn != "y" -a $yn != "Y" ] ; then
      exit
    fi
  fi 
  cp $query ${AK_WORK_ROOT}/${proj}/${proj}.akq
else
  if [ ! -s ${AK_WORK_ROOT}/${proj}/${proj}.akq ] ; then
    echo "File ${AK_WORK_ROOT}/${proj}/${proj}.akq non trovato"
    exit
  fi 
fi

# File coord
if [ ! -z $coord ] ; then
  if [ ! -s $coord ] ; then
    echo "File $coord non trovato"
    exit
  elif [ -f ${AK_WORK_ROOT}/${proj}/${proj}.coo ] ; then
    echo "Warning: il file ${AK_WORK_ROOT}/${proj}/${proj}.coo esiste gia': sovrascrivo? (Y/N)"
    read yn
    if [ $yn != "y" -a $yn != "Y" ] ; then
      exit
    fi
  fi 
  cp $coord ${AK_WORK_ROOT}/${proj}/${proj}.coo
else
  if [ ! -s ${AK_WORK_ROOT}/${proj}/${proj}.coo ] ; then
    echo "File ${AK_WORK_ROOT}/${proj}/${proj}.coo non trovato"
    exit
  fi 
fi

#--------------------------------------------------------------------------
# 1.3) Utility e files di appoggio (da ma_utils)

if [ -z $MA_UTILS_DAT ] ; then
  arkimet_aree=/usr/share/ma_utils/arkimet_aree.dat
  template_dir=/usr/share/ma_utils/
  fisiog_dir=/usr/share/ma_utils/
else
  echo "(crea_progetto_point.ksh) Path tabelle ma_utils: "$MA_UTILS_DAT
  arkimet_aree=${MA_UTILS_DAT}/arkimet_aree.dat
  template_dir=${MA_UTILS_DAT}
  fisiog_dir=${MA_UTILS_DAT}
fi

if [ -z $MA_UTILS_SVN ] ; then
  echo "Eseguibili ma_utils: versione di sistema in /usr/libexec/ma_utils"
  ak_seriet=/usr/libexec/ma_utils/ak_seriet.ksh
  sel_punti=/usr/libexec/ma_utils/sel_punti.exe
  gacsv2seriet=/usr/libexec/ma_utils/gacsv2seriet.exe
  plot_local_orog=/usr/libexec/ma_utils/plot_local_orog.gs
  stat_orari=/usr/libexec/ma_utils/stat_orari.exe
  windrose=/usr/libexec/ma_utils/windrose.sh
  GASCRP=/usr/libexec/ma_utils/
else 
  echo "Eseguibili ma_utils: copia di lavoro in "$MA_UTILS_SVN
  ak_seriet=${MA_UTILS_SVN}/arkimet/sh/ak_seriet.ksh
  sel_punti=${MA_UTILS_SVN}/arkimet/src/sel_punti.exe
  gacsv2seriet=${MA_UTILS_SVN}/arkimet/src/gacsv2seriet.exe
  plot_local_orog=${MA_UTILS_SVN}/arkimet/sh/plot_local_orog.gs
  stat_orari=${MA_UTILS_SVN}/osservazioni/src/stat_orari.exe
  windrose=${MA_UTILS_SVN}/osservazioni/sh/windrose.sh
  GASCRP=${MA_UTILS_SVN}/util/grads/sh
fi
export GASCRP

cd ${AK_WORK_ROOT}/${proj} 

#--------------------------------------------------------------------------
# 1.4) Elenco dei punti da estrarre

cat <<EOFA > sel_punti.inp
$proj
2
${proj}.coo
0
$grid $grid 1
1
i2ita5km
0
EOFA

$sel_punti

#--------------------------------------------------------------------------
# 1.5) Namelist per opzioni di output

cat <<EOFB > gacsv2seriet.nml 
&param
out_form     = 1,
out_ndec     = -2
qcont        = 2,
libsim       = T,
step_yy_mm   = T,
lab3d        = 2,
lab3ddec     = 1,
xls_dec_sep  = '.',
dir_int      = T,
tem_cel      = F,
mo_rec       = F,
sw_down      = F,
flx_rev      = F,
cc_fract     = F,
sca_ini      = F,
dos          = F
/
EOFB

#--------------------------------------------------------------------------
# 1.6) File fisiografico

rm -f $proj".fisiog."${ext}

ext=grib2
dsarea=IAMA5
dataset=iama5_arc

file_topo=$(ls -r1 ${fisiog_dir}/${dsarea}_orog_*.${ext} | head -n 1)
file_lays=$(ls -r1 ${fisiog_dir}/${dsarea}_layers_*.${ext} | head -n 1)
cat $file_topo $file_lays >>  ${proj}.fisiog.${ext}

ctl_orog=${fisiog_dir}/$(basename $file_topo $ext)"ctl"
seropt=$seropt" -fis="$proj".fisiog."${ext}

#==========================================================================
# 2) Estrazione

#e set +e
echo "Comando di estrazione:"
echo $ak_seriet $proj $dataset -inpdata=arkimet -reqdata=pts $seropt
$ak_seriet $proj $dataset -inpdata=arkimet -reqdata=pts $seropt
errc=$? 
if [ $errc -ne 0 -a $errc -lt 100 ] ; then
  echo "Errore ak_seriet.ksh, termino"
  exit
fi
#e set -e

#==========================================================================
# 3) Post-processing

echo ""
echo "Si vogliono calcolare le statistiche relative ai dati estratti?"
echo "(0: No; 1: solo punto centrale; 2: tutti i punti)"
read yn

if [ -z $yn ] ; then
  plt=1
elif [ $yn != "0" -a $yn != "1" -a $yn != "2" ] ; then
  plt=1
else
  plt=$yn
fi
out_form=1

# 3.2.2 Elaboro solo il punto centrale
if [ $plt -eq 1 ] ; then
  nlines=$(wc -l ${proj}.pts.csv | awk '{print $1}')
  nlinerq=$(( $nlines / 2 + 1))    # n.ro riga corrispondente al punto centrale
  nprq=$(( $nlinerq - 1))          # n.ro progressivo del punto centrale
  strrq=$(head -n $nlinerq ${proj}.pts.csv | tail -n 1)
  labprq=$(echo $strrq | cut -d , -f 3)  
  idxprq=$(echo $strrq | cut -d , -f 6)

  echo "Elaboro il punto "$nprq": "$labprq
  nprq3=$(printf "%03d" $nprq)
  rm -f wrose.log grads.log ${proj}_punti_*_stats.sta ${proj}_orog_*.png ${proj}_wrose_*.png
  
# Stat e Windrose
  $stat_orari -s -liv -prod=stats ${proj}_punti_${nprq3}.txt

#e  set +e
  for lev in 10 9 8 7 ; do
    $windrose -s -lev $lev ${proj}_punti_${nprq3}.txt >> wrose.log 2>&1
    wrret=$?
    if [ $wrret -eq 1 ] ; then
      echo "Windrose impossibile, in genere per dati insufficienti (vedi file wrose.log)"
      break
    elif [ $wrret -gt 1 ] ; then
      echo "Windrose a ${lev} m fallita"
    else
      echo "Windrose a ${lev} m ok"
      break
    fi
  done
#e  set -e

  if [ $wrret -eq 0 ] ; then
    wrfile=$(ls -1rt wrose_*.png | tail -n 1)
    mv $wrfile ${proj}_wrose_${nprq3}.png
  fi

  if [ $dsarea = "NIL" ] ; then
    echo "Plot orografia impossibile (area sconosciuta per il dataset "$dataset")"
  elif [ $ctl_orog = "nil" ] ; then
    echo "Plot orografia impossibile (nessun file di ororgrafia per l'area "$dsarea")"
  elif [ ! -s $ctl_orog ] ; then
    echo "Plot orografia impossibile (file "$ctl_orog" non trovato)"
  else
    echo "Plot orografia, punto "$idxprq
    echo "Comando: grads -clb 'run '$plot_local_orog' '$ctl_orog' GEO '$idxprq >> grads.log 2>&1"
    grads -clb 'run '$plot_local_orog' '$ctl_orog' '$dsproj' '$idxprq >> grads.log 2>&1
    mv orog.png ${proj}_orog_${nprq3}.png
  fi

# 3.2.3 Elaboro tutti i punti
elif [ $plt -eq 2 ] ; then
  tmp_file=$(mktemp XXX.pts.csv)
  tail -n +2 ${proj}.pts.csv > $tmp_file
  rm -f wrose.log grads.log ${proj}_punti_*_stats.sta ${proj}_orog_*.png ${proj}_wrose_*.png
  nprq=0
  while read line ; do
    nprq=`expr $nprq + 1`
    labprq=`echo $line | cut -d , -f 3`  
    idxprq=`echo $line | cut -d , -f 6`
    echo "Elaboro il punto "$nprq": "$labprq
    nprq3=$(printf "%03d" $nprq)
    idp3=$str_out

#   Stat e Windrose
    $stat_orari -s -liv -prod=stats ${proj}_punti_${idp3}.txt

#e  set +e
    for lev in 10 9 8 7 ; do
      $windrose -s -lev $lev ${proj}_punti_${idp3}.txt >> wrose.log 2>&1
      wrret=$?
      if [ $wrret -eq 1 ] ; then
        echo "Windrose impossibile, in genere per dati insufficienti (vedi file wrose.log)"
        break
      elif [ $wrret -gt 1 ] ; then
        echo "Windrose a ${lev} m fallita"
      else
        echo "Windrose a ${lev} m ok"
        break
      fi
    done

    if [ $wrret -eq 0 ] ; then
      wrfile=`ls -1rt wrose_*.png | tail -n 1`
      mv $wrfile ${proj}_wrose_${idp3}.png
    fi
      
#   Orografia locale
    if [ $dsarea = "NIL" ] ; then
      echo "Plot orografia impossibile (area sconosciuta per il dataset "$dataset")"
    elif [ -z $ctl_orog ] ; then
      echo "Plot orografia impossibile (nessun file di ororgrafia per l'area "$dsarea")"
    elif [ ! -s $ctl_orog ] ; then
      echo "Plot orografia impossibile (file "$ctl_orog" non trovato)"
    else
      echo "Plot orografia, punto "$idxprq
      echo " Comando: grads -clb 'run '$plot_local_orog' '$ctl_orog' '$dsproj' '$idxprq  >> grads.log 2>&1"
      grads -clb 'run '$plot_local_orog' '$ctl_orog' '$dsproj' '$idxprq  >> grads.log 2>&1
      mv orog.png ${proj}_orog_${str_out}.png
    fi

#   File con le medie sui punti di tutti i parametri
    if [ $nprq -eq 1 ] ; then  
      echo "" > tmp.1.dat
      echo "id-pts" >> tmp.1.dat
      head -n 2 ${proj}_punti_${idp3}_stats.sta | cut -c 7- > tmp.2.dat
    fi
    idp6=$(printf "%06d" $nprq)
    echo $idp6 >> tmp.1.dat
    head -n 6 ${proj}_punti_${idp3}_stats.sta | tail -n 1 | cut -c 7- >> tmp.2.dat

  done < $tmp_file

  paste tmp.1.dat tmp.2.dat > ${proj}_allave.dat
fi

#==========================================================================
# 4) Archiviazione: se richiesto, salvo i files utili nella directory di 
#    archiviazione e aggiorno il log file dei progetti

echo "Si vuole archiviare l'estrazione? (Y/N)"
read yn

if [ -z $yn ] ; then
  exit

elif [ $yn = "y" -o $yn = "Y" ] ; then

  if [ -d $arc_dir ] ; then
    echo "Il progetto "$proj" e' gia stato archviato: "
    echo "(C)ancello files esistenti e sovrascrivo, (S)ovrascrivo, (T)ermino"
    read yn
    if [ -z $yn ] ; then
      exit
    elif [ $yn = "C" -o $yn = "c" ] ; then
      rm -f $arc_dir/*
    elif [ $yn != "S" -a $yn != "s" ] ; then
      exit
    fi

  else
    mkdir -p $arc_dir
    if [ $? -ne 0 ] ; then
      echo "Errore creando la dir "$arc_dir
      exit
    fi
 
  fi
  
# Piano di estrazione
#e set +e
  cp ${proj}.akq $arc_dir
  cp ${proj}.varliv.csv $arc_dir
  cp ${proj}.pts.csv $arc_dir
  cp ${proj}.datasca.csv $arc_dir
  cp ${proj}_fisiog.csv $arc_dir
  cp ${proj}_qcnt.log $arc_dir

# Serie temporali modello
  cp ${proj}_punti_???.txt $arc_dir
  for file in $(ls ${arc_dir}/${proj}_punti_???.txt) ; do
    gzip -f $file
  done

# Statistiche, orografia, windrose
  if [ $plt -eq 1 -o $plt -eq 2 ] ; then
    cp ${proj}_punti_*_stats.sta $arc_dir
    cp ${proj}_orog_*.png $arc_dir
    cp ${proj}_wrose_*.png $arc_dir
  fi
  if [ $plt -eq 2 ] ; then
    cp ${proj}_allave.dat $arc_dir
  fi

  echo "Progetto salvato in "$arc_dir
fi

exit
