import argparse
import cv2
import PIL
import xml.etree.ElementTree as ET
import os
import natsort
import time
import glob
import concurrent.futures
import numpy
from datetime import datetime

from detection.ensemble import load_detectors, iou, merge_detections, detect

markup_colours = [[255, 0, 0], \
								  [0, 255, 0], \
								  [0, 0, 255], \
								  [255, 255, 0], \
								  [0, 255, 255], \
								  [255, 0, 255], \
								  [255, 255, 255],\
								  [255, 128, 0], \
								  [255, 0, 128], \
								  [255, 128, 128], \
								  [128, 255, 0], \
								  [0, 255, 128], \
								  [128, 255, 128], \
								  [128, 0, 255], \
								  [0, 128, 255], \
								  [128, 128, 255], \
								  [255, 255, 128], \
								  [128, 255, 255], \
								  [255, 128, 255], \
								  [192, 64, 128], \
								  [192, 128, 64], \
								  [192, 64, 64], \
								  [64, 192, 128], \
								  [128, 192, 64], \
								  [64, 192, 64], \
								  [64, 128, 192], \
								  [128, 64, 192], \
								  [64, 64, 192], \
								  [192, 192, 64], \
								  [64, 192, 192], \
								  [192, 64, 192]]


def process_frame(frame, detectors, classes, merge = False, iou_threshold = 0.75, \
	use_threading = True, max_workers = 16):

	results = detect(frame, detectors, use_threading, max_workers)
	markup = frame.copy()

	if (merge is True):
		merged_detections = merge_detections(results, iou_threshold)

		for count, m in enumerate(merged_detections):
			colour_idx = int(m['class']) % len(markup_colours); print(m)
			cv2.rectangle(markup, (int(m['left']), int(m['top'])), (int(m['right']), int(m['bottom'])), (int(markup_colours[colour_idx][0]*m['confidence']), int(markup_colours[colour_idx][1]*m['confidence']), int(markup_colours[colour_idx][2]*m['confidence'])), 3)
			cv2.putText(markup, str(m['confidence']), (int(m['left'] + 2), int(m['top'] + 25)), cv2.FONT_HERSHEY_SIMPLEX, 1, \
				(markup_colours[colour_idx][0], markup_colours[colour_idx][1], markup_colours[colour_idx][2]), 1, cv2.LINE_AA)
			cv2.putText(markup, classes[int(m['class'])], (int(m['left'] + 2), int(m['top'] + 55)), cv2.FONT_HERSHEY_SIMPLEX, 1, \
				(markup_colours[colour_idx][0], markup_colours[colour_idx][1], markup_colours[colour_idx][2]), 1, cv2.LINE_AA)

		return merged_detections, markup

	else:		
		for count, result in enumerate(results):
			colour_idx = count % len(markup_colours)

			for r in result:
				colour_idx = int(r['class']) % len(markup_colours)
				cv2.rectangle(markup, (int(r['left']), int(r['top'])), (int(r['right']), int(r['bottom'])), \
					(int(markup_colours[colour_idx][0]*r['confidence']), int(markup_colours[colour_idx][1]*r['confidence']), \
						int(markup_colours[colour_idx][2]*r['confidence'])), 1)		
				cv2.putText(markup, str(r['confidence']), (int(r['left'] + 2), int(r['top'] + 25)), cv2.FONT_HERSHEY_SIMPLEX, 1, \
					(markup_colours[colour_idx][0], markup_colours[colour_idx][1], markup_colours[colour_idx][2]), 1, cv2.LINE_AA)
				cv2.putText(markup, classes[int(r['class'])], (int(r['left'] + 2), int(r['top'] + 55)), cv2.FONT_HERSHEY_SIMPLEX, 1, \
					(markup_colours[colour_idx][0], markup_colours[colour_idx][1], markup_colours[colour_idx][2]), 1, cv2.LINE_AA)

		return results, markup


def save_log(output_file):
	output_file_path = output_file.name
	output_file.close()
	return open_log(output_file_path.rsplit(os.sep, 1)[0], append=True)


def open_log(output_dir, append=True):
	output_file = open(os.path.join(output_dir, 'detetions.log'), 'a' if append else 'w')
	return output_file


def parse(root_dir, extension, detectors, classes, merge, iou_threshold, output_dir, save_often):

	detections = {}
	count = 0
	output_file = open_log(output_dir, append=False)

	for root, directories, files in os.walk(root_dir):

		for file in files:
			count = count + 1

			print('Processing ' + os.path.join(root, file))
			new_dir = root.replace(root_dir, output_dir)
			os.makedirs(new_dir, exist_ok = True)

			filepath = os.path.join(root, file);
			f, ext = os.path.splitext(file);

			if (ext == extension):

				frame = cv2.imread(filepath)
				exif = {PIL.ExifTags.TAGS[k]: v for k, v in PIL.Image.open(filepath)._getexif().items() if k in PIL.ExifTags.TAGS }
				dt = datetime.strptime(exif['DateTime'], '%Y:%m:%d %H:%M:%S')
				results, markup = process_frame(frame, detectors, classes, merge, iou_threshold)
				output_filepath = filepath.replace(root_dir, output_dir)
				cv2.imwrite(output_filepath, markup)

				subdirname = root.replace(root_dir, '')
				if (subdirname not in detections):
					detections[subdirname] = []					

				if (merge):					
					for r in results:
						print(r)
						detections[subdirname].append(r)
						detections[subdirname][-1]['filepath'] = filepath
						detections[subdirname][-1]['datetime'] = dt
						output_file.write('%s,%s,%d,%f,%f,%f,%f,%f\n' % (filepath, str(dt), int(r['class']), r['confidence'], \
							r['left'], r['right'], r['top'], r['bottom']))
						if save_often:
							output_file = save_log(output_file)
				else:
					results_merged = [r for result in results for r in result]
					for r in results_merged:
						print(r)
						detections[subdirname].append(r)
						detections[subdirname][-1]['filepath'] = filepath
						detections[subdirname][-1]['datetime'] = dt						
						output_file.write('%s,%s,%d,%f,%f,%f,%f,%f\n' % (filepath, str(dt), int(r['class']), r['confidence'], \
							r['left'], r['right'], r['top'], r['bottom']))
						if save_often:
							output_file = save_log(output_file)
		# Save at the end of a folder
		if save_often:
			create_folder_log(detections, output_dir)
			detections = {}
	# Save at the end of all folders
	if not save_often:
		create_folder_log(detections, output_dir)

	output_file.close()


def create_folder_log(detections, output_dir):
	for key in detections:
		_log_file = open(os.path.join(output_dir, key.lstrip(os.sep), 'detections.log'), 'w')
		_sorted_detections = sorted(detections[key], key=lambda k: k['datetime'])
		for d in _sorted_detections:
			_log_file.write('%s,%s,%d,%f,%f,%f,%f,%f\n' % (d['filepath'], str(d['datetime']), int(d['class']), d['confidence'], \
							d['left'], d['right'], d['top'], d['bottom']))
		_log_file.close()


def main():

	# setup command line arguments
	parser = argparse.ArgumentParser(description='Camera Trap Processor')

	parser.add_argument("--rootdir", action="store", dest="root_dir", default=None)
	parser.add_argument("--extension", action="store", dest="extension", default="jpg")	
	parser.add_argument("--classes", action="store", dest="class_list_file", default=None)

	parser.add_argument("--detectorconfig", action="store", dest="detector_config", default=None)
	parser.add_argument("--threshold", type=float, dest="threshold", default=0.0)
	parser.add_argument("--merge", action='store_true', dest='merge_tracks')	
	parser.add_argument("--iouthreshold", type=float, dest="iou_threshold", default=0.75)

	parser.add_argument("--minwidth", type=int, dest="min_width", default=3)
	parser.add_argument("--maxwidth", type=int, dest="max_width", default=600)
	parser.add_argument("--minheight", type=int, dest="min_height", default=3)
	parser.add_argument("--maxheight", type=int, dest="max_height", default=600)

	parser.add_argument("--track", action='store_true', dest='track')
	parser.add_argument("--addthreshold", type=float, dest="add_track_threshold", default=0.8)	

	parser.add_argument("--threading", action='store_true', dest='threading')
	parser.add_argument("--numworkers", type=int, dest="num_workers", default=16)

	parser.add_argument("--outpath", action="store", dest="output_path", default=".")

	parser.add_argument("--savelogsoften", action="store_true", dest="save_logs_often", default=False)

	parser.add_argument("--yolov5ver", type=int, dest="yolov5_ver", default=None)

	args = parser.parse_args()	

	detectors = load_detectors(
		args.detector_config,
		args.min_height, args.max_height, args.min_width, args.max_width, (640, 512),
		args.threshold, yolov5_ver=args.yolov5_ver
	)

	with open(args.class_list_file) as file:
		classes = file.readlines()
		classes = [c.rstrip() for c in classes]

	parse(args.root_dir, args.extension, detectors, classes, args.merge_tracks, args.iou_threshold, args.output_path, args.save_logs_often)

if __name__ == "__main__":
  main()
