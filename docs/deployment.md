# Putting the app online

**The app is not online.** This page describes a package that is ready and was tried on one Windows computer. Nothing was uploaded and no account was made.

## Build the package

```
Rscript --vanilla scripts/build_deployment.R
```

This writes the new folder `build/app`, which Git ignores. It has 97 files and 10 MB. Nothing is uploaded.

| Part | Content |
|---|---|
| Code | `app.R`, the app modules, the project functions the app calls, style files |
| Saved results | `dashboard/data/app_bundle.rds`, the charts and the ten reports the app shows |
| Packages | `renv.lock` with 43 of the 133 recorded packages, same versions, R 4.5.1 |
| Data licence | `data/LICENSE-DATA.md` |
| File list | `package_files.csv` with size and hash of every file |

**Data in it.** The raw file, student numbers, education levels, separate test files and fitted model files are not in the package. The app data file holds 40,248 synthetic student records without a number, because the page Explore filters them. Its licence, CC BY-NC-SA 4.0, allows sharing with credit and only for non-commercial use. The owner agreed to this on 26 December 2026. Visitors cannot download the file from the app. In a public Git repository, everybody could.

## Try it on this computer

In an R session with the project packages:

```r
shiny::runApp("build/app", port = 4174, launch.browser = TRUE)
```

Or start the app from the project folder with `Rscript --vanilla scripts/run_app.R`.

## What the host must offer

| Need | Measured or known |
|---|---|
| R | 4.5.1 with the packages in `renv.lock`, 80 MB installed on Windows |
| Memory | 190 to 240 MB after the start, up to 570 MB with ten visitors at once. 1 GB is a sensible minimum |
| Processor | One is enough. R answers one visitor after the other |
| Disk | 10 MB plus the packages; the app writes no files |
| Start | 4 to 10 seconds, the longest while other programs were busy |
| Settings, passwords, database | None |
| Internet access of the app | None needed |

## Which host

Prices and limits were read on 25 December 2026 and can change.

| Host | Result |
|---|---|
| **Posit Connect Cloud, free plan** | **Recommended.** Made for Shiny. 4 GB memory, 1 processor, 20 usage credits a month, 5 apps, upload limit 1 GiB. Apps are public and carry a "Powered by Connect Cloud" badge ([plans](https://connect.posit.cloud/plans), [limits](https://docs.posit.co/connect-cloud/user/publish/)) |
| shinyapps.io | Not for a new app. Free accounts are moved to Connect Cloud from 28 January 2027 ([notice](https://docs.posit.co/shinyapps.io/guide/migration/)) |
| Hugging Face Spaces | Needs a container. The pages found do not agree on whether that is still free ([overview](https://huggingface.co/docs/hub/en/spaces-overview)) |
| shinylive, runs in the browser | Not tried. All files, also the records, would be public, and every visitor would download R and the packages |

The free plan does not say what happens when the credits are used up. Look at this before sharing the link widely.

## Steps for the owner

These steps follow the [guide of the host](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html). **They were not tried**, because that would publish the app.

1. Run `Rscript --vanilla scripts/check_release.R`. Stop if it lists an open question.
2. Delete `build/app` if it exists, build the package again and try it on this computer.
3. Make a free account on Connect Cloud. Choose no paid plan.
4. In your own R session, not in the project library, install `rsconnect`. Then sign in and upload:

```r
install.packages("rsconnect")
rsconnect::connectCloudUser()
rsconnect::deployApp("build/app")
```

5. Open the link and go through the list below.
6. Only then add the link to the README and the case study.

The other way, from GitHub, needs a public repository that has `app.R` and this short `renv.lock` in the same folder. That also makes the app data file public.

## Check after the upload

- The strip "Synthetic data" is on every page.
- All nine pages open on a computer and on a phone, and every chart appears.
- Predict: "Estimate" gives a result; an empty previous mark gives a message.
- Costs: a new cost changes the result.
- `<link>/dashboard/data/app_bundle.rds` says "Not Found".

To take the app offline, delete it in the account of the host.

## Personal data

- The app has no field for names, free text or files. Its inputs are numbers and lists.
- It asks for made-up values and says that it does not save them. A test looks for commands that write files in the app code, and no file changed while the app was used.
- The host may keep its own log of visits, such as addresses. That is outside this project; read its privacy page first.
- Nobody can stop a visitor from typing a real person's values. They would be used for the answer and then be gone.
