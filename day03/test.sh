sh -c 'cd .. && for i in day03/inputs/*; do export INPUT_FILE=${i#*/}; echo $INPUT_FILE && ./run.sh day03; done'
