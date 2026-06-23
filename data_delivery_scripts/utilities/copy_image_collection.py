import ee
import argparse

def create_parent_folders(target_id):
    """
    Recursively creates parent folders if they don't exist.
    Assumes standard asset ID structure: projects/[project]/assets/[folders...]/[asset]
    """
    parts = target_id.split('/')
    
    # Ensure it starts with `projects/{project}/assets`
    if len(parts) > 3 and parts[0] == 'projects' and parts[2] == 'assets':
        current_path = '/'.join(parts[:3])
        folders_to_check = parts[3:-1]
        
        for folder in folders_to_check:
            current_path = f"{current_path}/{folder}"
            try:
                # Check if asset/folder exists
                ee.data.getAsset(current_path)
            except ee.EEException:
                print(f"Folder not found. Creating resource: {current_path}")
                try:
                    ee.data.createAsset({'type': 'FOLDER'}, current_path)
                except Exception as e:
                    print(f"Error creating folder {current_path}: {e}")
    else:
        print("Warning: Asset ID doesn't match standard pattern 'projects/X/assets/Y'. Skipping folder creation check.")

def main():
    parser = argparse.ArgumentParser(description="Move an Earth Engine ImageCollection (or any asset) from one path to another.")
    parser.add_argument('--source', type=str, default='projects/treemap-386222/assets/Final_Outputs/TreeMap2016', 
                        help="Source asset ID (default: projects/treemap-386222/assets/Final_Outputs/TreeMap2016)")
    parser.add_argument('--target', type=str, default='projects/treemap-386222/assets/2026_UPDATE/2016/TreeMap2016', 
                        help="Target asset ID (default: projects/treemap-386222/assets/2026_UPDATE/2016/TreeMap2016)")
    parser.add_argument('--project', type=str, default='treemap-386222', help="EE Project to initialize with")

    args = parser.parse_args()

    print("Initializing Earth Engine...")
    try:
        ee.Initialize(project=args.project)
    except Exception as e:
        print(f"Failed to initialize Earth Engine with project {args.project}. Falling back to default auth...")
        ee.Initialize()

    # Create parent folders if necessary
    create_parent_folders(args.target)

    # Perform the copy
    print(f"Copying asset:\n  From: {args.source}\n  To:   {args.target}")
    try:
        source_info = ee.data.getAsset(args.source)
        asset_type = source_info['type']
        
        # If it's an ImageCollection or Folder, we need to copy its children
        if asset_type in ['IMAGE_COLLECTION', 'FOLDER']:
            # Create target container
            try:
                ee.data.getAsset(args.target)
                print(f"Target {asset_type} already exists: {args.target}")
            except ee.EEException:
                print(f"Creating target {asset_type}: {args.target}")
                ee.data.createAsset({'type': asset_type}, args.target)
                
            # List children
            children = ee.data.listAssets({'parent': args.source})['assets']
            for child in children:
                child_source_id = child['name']
                child_name = child_source_id.split('/')[-1]
                child_target_id = f"{args.target}/{child_name}"
                
                print(f"Copying child: {child_source_id} -> {child_target_id}")
                try:
                    ee.data.copyAsset(child_source_id, child_target_id)
                except Exception as e:
                    print(f"  Error copying {child_name}: {e}")
            
        else:
            # It's just a single image or table, copy it directly
            ee.data.copyAsset(args.source, args.target)
            
        print("Copy completed successfully.")
    except Exception as e:
        print(f"Error copying asset: {e}")

if __name__ == "__main__":
    main()
