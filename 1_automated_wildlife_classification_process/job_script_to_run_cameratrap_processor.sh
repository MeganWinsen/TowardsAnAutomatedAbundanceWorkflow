#!/bin/bash -l
#PBS -N yolo2
#PBS -l walltime=18:00:00
#PBS -l mem=40G
#PBS -l ncpus=8
#PBS -l ngpus=1
#PBS -l gpu_id=H100

cd <path_to_auto_detection_venv>
source environment_pytorch.sh  #to load the environment

cd <sub_directory_containing_cameratrap_processor.py>

mkdir /<path_to_new_directory_for_output>  #to make a new directory to store the output

python cameratrap_processor.py --rootdir /<path_to_directory_wtih_images_or_sub_directories_of_images> --extension ".JPG" --detectorconfig /<path_to_detector_config_files/detconfig_yolo2.xml --outpath /<path_to_new_directory_for_output> --merge --classes /<path_to_dataset_used_to_train_models>/classes.txt --savelogsoften
