cat input.txt |
sed -e "s/.\{20\}/&\n/g" |
sed -r 's/r/1, /g' |
sed -r 's/o/2, /g' |
sed -r 's/y/3, /g' |
sed -r 's/g/4, /g' |
sed -r 's/b/5, /g' |
sed -r 's/v/6, /g' > input-preprocessed.txt