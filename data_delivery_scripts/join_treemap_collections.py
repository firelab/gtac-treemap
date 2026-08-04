# The objective of this script is to join the TreeMap 2016, 2020, 2022, and 2023 image collections into a single image collection in Earth Engine, with each image representing a different year. This is in keeping with the structure of data in the GEE data catalog and makes it easier to view and access time series data. 

# This script also sets the image properties and collection-level properties for the joined collection, including categorical properties that are defined in JSON files in the supp_files directory. 

# The script includes options for overwriting existing assets in GEE and exporting the joined collection to GEE.

#%%
# Setup - load libraries
import os, ee, json
ee_project = 'treemap-386222'  # Set to your GEE project name
ee.Authenticate()
ee.Initialize(project = ee_project)
import geeViz
from geeViz import assetManagerLib as aml
import csv

#%% Settings

overwrite = True # Set to True to allow overwriting existing files in GEE and GCS
export = True
quiet = False # Set to True to suppress print statements

# Set up the image collection and image names for each year
source_folder = f'projects/treemap-386222/assets/2026_UPDATE'

# destination folder and image collection name in GEE
destination_folder = f'projects/gtac-data-publish/assets/TreeMap/Product_Version/'
destination_version_name = '2026-1'
destination_asset_name = f'{destination_folder}{destination_version_name}'

# years of data: 
years_list = ['2016', '2020', '2022', '2023']

#%% Run
#####################################################################

# get metadata for each year from the CSV file
metadata_version_csv_path = os.path.join(os.path.dirname(__file__), 'supp_files', 'treemap_versions.csv')

# Create metadata dictionary for each year from the CSV file
metadata_dict = {}
# Define fields to extract and their target data types
metadata_fields = {
    'year': int, 
    'year_released': int, 
    'tm_methods_ver': str, # could also use float
    'methods_publication': str, 
    'tm_dataset_release': str, # could also use float
    'tm_data_ver': str,  
    'landfire_ver_name': str, 
    'landfire_ver_num': str, 
    'fiadb_ver': str, 
    'study_area': str, 
    'doi': str
}

# Build data dictionary from csv
with open(metadata_version_csv_path, 'r', encoding='utf-8-sig') as f:
    reader = csv.DictReader(f)
    reader.fieldnames = [field.strip() for field in reader.fieldnames]
    for row in reader:
        year = str(row['year']).strip() if row['year'] is not None else ""
        
        # Build the dictionary for this year, using only the fields we care about
        year_metadata = {}
        for field, type_func in metadata_fields.items():
            if field in row:
                val = str(row[field]).strip() if row[field] is not None else ""
                # Apply type casting if value is present and not 'NA'
                if val and val.upper() != 'NA':
                    try:
                        year_metadata[field] = type_func(val)
                    except ValueError:
                        year_metadata[field] = val # fallback to string if casting fails
                else:
                    year_metadata[field] = val
        
        metadata_dict[year] = year_metadata

# Inspect metadata_dict
if not quiet:
    print("Metadata dictionary for each year:")
    for year, metadata in metadata_dict.items():
        print(f"Year: {year}")
        for key, value in metadata.items():
            print(f"  {key}: {value}")

#%%
# Load data
# Define categorical properties dynamically using JSON class definitions
class_defs_dir = os.path.join(os.path.dirname(__file__), 'supp_files', 'class_definitions')

def load_class_def(prop_base_name):
    with open(os.path.join(class_defs_dir, prop_base_name + '.json'), 'r') as f:
        data = json.load(f)
    return {
        prop_base_name + '_class_names': data['class_names'],
        prop_base_name + '_class_palette': data['class_palette'],
        prop_base_name + '_class_values': data['class_values']
    }

properties_to_set = {}
properties_to_set.update(load_class_def('FLDSZCD'))
properties_to_set.update(load_class_def('FLDTYPCD'))
properties_to_set.update(load_class_def('STDSZCD'))

properties_to_set['FORTYPCD_class_names'] = None
properties_to_set['FORTYPCD_class_palette'] = None
properties_to_set['FORTYPCD_class_values'] = None

if properties_to_set.get('FORTYPCD_class_names') is None:
    properties_to_set['FORTYPCD_class_names'] = properties_to_set.get('FLDTYPCD_class_names')
if properties_to_set.get('FORTYPCD_class_palette') is None:
    properties_to_set['FORTYPCD_class_palette'] = properties_to_set.get('FLDTYPCD_class_palette')
if properties_to_set.get('FORTYPCD_class_values') is None:
    properties_to_set['FORTYPCD_class_values'] = properties_to_set.get('FLDTYPCD_class_values')

# Flatten properties to comma-separated strings for GEE constraints
props_to_upload = {}
for k, v in properties_to_set.items():
    if v is None: continue
    if isinstance(v, (list, tuple)):
        props_to_upload[k] = ','.join([str(x).replace(',', '') for x in v])
    elif isinstance(v, dict):
        props_to_upload[k] = ','.join([str(kk).replace(',', '') + ':' + str(vv).replace(',', '') for kk, vv in v.items()])
    else:
        props_to_upload[k] = str(v).replace(',', '')

# join into a single image collection with an image for each year
collections_to_merge = []
for year in years_list:
    # Use a default argument in the lambda so it captures the current value of year
    col = ee.ImageCollection(f"{source_folder}/{year}/TreeMap{year}").map(
        lambda img, y=year: img.set(metadata_dict[y]).set(props_to_upload)
    )
    collections_to_merge.append(col)

if not collections_to_merge:
    raise ValueError("No valid years found to merge.")

joined_collection = collections_to_merge[0]
for col in collections_to_merge[1:]:
    joined_collection = joined_collection.merge(col)

joined_collection = ee.ImageCollection(joined_collection)

#%% # Set data types for each band to minimize storage space and ensure consistency across images
def set_band_data_types(image):
    band_info = {
        'FLDTYPCD': ee.Image(image).select('FLDTYPCD').uint8(),
        'FLDSZCD': ee.Image(image).select('FLDSZCD').uint8(),
        'STDSZCD': ee.Image(image).select('STDSZCD').uint8(),
        'FORTYPCD': ee.Image(image).select('FORTYPCD').uint8()
    }
    return image.addBands(list(band_info.values()), list(band_info.keys()), True)

# Apply the data type settings to the joined collection
joined_collection = joined_collection.map(set_band_data_types)


if not quiet: 
    #inspect and create properties for joined collection
    print(joined_collection.size().getInfo()) # should be 4
    print(joined_collection.getInfo().get('properties')) # should show the collection-level properties
    #inspect properties of the first image 
    print(joined_collection.first().getInfo().get('properties'))

#%%

# Save the joined collection to GEE
if export:
    if overwrite:
        print(f'Asset {destination_asset_name} overwrite is set to True. Images will be overwritten.')
    else:
        print(f'Proceeding to export to {destination_asset_name}.')

    # Create the empty ImageCollection container if it doesn't exist
    if not aml.ee_asset_exists(destination_asset_name):
        aml.create_image_collection(destination_asset_name)

    temp_folder = f"{destination_folder}temp_staging_folder"
    if not aml.ee_asset_exists(temp_folder):
        ee.data.createAsset({'type': 'FOLDER'}, temp_folder)

    # Copy the images directly and apply their new properties using GEE Data API
    print(f"Copying images into {destination_asset_name}...")
    features = joined_collection.getInfo()['features']
    for img in features:
        original_id = img['id']
        img_name = original_id.split('/')[-1]
        
        temp_id = f"{temp_folder}/{img_name}"
        target_id = f"{destination_asset_name}/{img_name}"
        
        print(f"  Staging {original_id} -> {temp_id}")
        # Overwrite if necessary in temp folder
        if aml.ee_asset_exists(temp_id):
            ee.data.deleteAsset(temp_id)
        ee.data.copyAsset(original_id, temp_id)
        
        print(f"  Normalizing properties on {temp_id}")
        # Replace all non-system properties in one operation (no merge) to drop legacy keys.

        excluded_props = {'landfire_version_number', 'landfire_version_name'}
        clean_props = {
            k: v
            for k, v in img['properties'].items()
            if not str(k).startswith('system:') and k not in excluded_props
        }
        ee.data.updateAsset(temp_id, {'properties': clean_props}, ['properties'])

        print(f"  Committing {temp_id} -> {target_id}")
        if aml.ee_asset_exists(target_id):
            ee.data.deleteAsset(target_id)
        ee.data.copyAsset(temp_id, target_id)
        
        # Clean up temp image
        ee.data.deleteAsset(temp_id)
        
    # Clean up temp folder
    try:
        ee.data.deleteAsset(temp_folder)
    except:
        pass
        
    print("Export complete!")