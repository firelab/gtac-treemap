import argparse
import ee


def delete_asset_recursive(asset_id):
    """Delete an EE asset. If it's a folder/collection, delete children first."""
    info = ee.data.getAsset(asset_id)
    asset_type = info.get("type")

    if asset_type in ["IMAGE_COLLECTION", "FOLDER"]:
        children = ee.data.listAssets({"parent": asset_id}).get("assets", [])
        for child in children:
            child_id = child["name"]
            delete_asset_recursive(child_id)

    print(f"Deleting {asset_type}: {asset_id}")
    ee.data.deleteAsset(asset_id)


def main():
    parser = argparse.ArgumentParser(description="Recursively delete an Earth Engine asset.")
    parser.add_argument(
        "--asset",
        type=str,
        default="projects/gtac-data-publish/assets/TreeMap/Product_Version/2026",
        help="Asset ID to delete (default: projects/gtac-data-publish/assets/TreeMap/Product_Version/2026)",
    )
    parser.add_argument(
        "--project",
        type=str,
        default="treemap-386222",
        help="EE project for initialization (default: treemap-386222)",
    )
    args = parser.parse_args()

    print(f"Initializing Earth Engine with project: {args.project}")
    ee.Initialize(project=args.project)

    delete_asset_recursive(args.asset)
    print("Delete complete.")


if __name__ == "__main__":
    main()
