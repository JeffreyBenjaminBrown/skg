for i in deciduous personal-deprecated personal-ish personal-most personal-proc public; do
  cd $i
  echo ""
  echo "* $i"
  git remote -v
  git log | head -n 2
  cd ..
done
