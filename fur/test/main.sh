# The main.ml of a suite: one program with every test_*.ml of its folder. To link a program takes long, and macOS looks at each new one.
for file in test_*.ml; do
  name=${file%%.*}
  [ "$file" = "$name.ml" ] && echo "module _ = T${name#t}"
done
echo "let () = exit (Hunt_unit.run ())"
