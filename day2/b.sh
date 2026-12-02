#!/bin/bash
len=6
input=$(echo "r$1"| tr 'roygbv' '012345' | ggrep -o . | sort -r | tr -d "\n" )
echo $input
sum=0
for i in {0..5}; do
    for j in {0..5}; do
	dist=$(( (j - i + len) % len ))
	(( dist == 0 )) && dist=$len
	pair=$i$j
	count=$(ggrep -Po "(?=\Q$pair\E)." <<< "$input" | wc -l)
	sum=$((sum + count * dist))
    done
done
echo $sum
