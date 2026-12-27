suppressPackageStartupMessages(require(optparse))
require(readr)
require(dplyr)
require(tidyr)
require(stringr)

option_list = list(
  make_option(c("-i", "--infile"), action="store", default=NA, type='character',
              help="input file (all.rec.csv)"),
  make_option(c("-o", "--outfile"), action="store", default=NA, type='character',
              help="output file (editions.csv)"),
  make_option(c("-a", "--authors"), action="store", default=NA, type='character',
              help="authors disamb file (authors_disamb.csv)"),
  make_option(c("-l", "--langs"), action="store", default=NA, type='character',
              help="languages disamb file (lang_disamb.csv)"),
  make_option(c("-s", "--author_langs"), action="store", default=NA, type='character',
              help="languages of the authors logic file (author_langs.csv)"),
  make_option(c("-g", "--genres"), action="store", default=NA, type='character',
              help="genres info file (genres.csv)"),
  make_option(c("-n", "--normalized"), action="store", default=NA, type='character',
              help="normalized fields file (normalized_fields.csv)"),
  make_option(c("-r", "--refs"), action="store", default=NA, type='character',
              help="references that supplement main records (refs.csv)")
)
opt = parse_args(OptionParser(option_list=option_list))

d <- read_csv(opt$infile, na=c("NA", "NOPRICE", "NOPRINTRUN", "NOPAGES", "NOSERIES")) 
a <- read_csv(opt$authors)
g <- read_csv(opt$genres)
nf <- read_csv(opt$normalized)
l <- read_csv(opt$langs) |> mutate(orig_lang = str_replace(orig_lang, "[,.]$", "")) |> group_by(orig_lang) |> slice_head(n = 1)
al <- read_csv(opt$author_langs)
refs <- read_csv(opt$refs, col_types = cols(.default = "c"))

## Отсылки из refs.csv дополняют основную запись (main_num): автор отсылки
## добавляется к авторам сборника или комплекта, содержание — в contents.
## Одна отсылка может вести к нескольким записям. Содержание, в котором только
## номера («Содерж.: См. № 3642, 3643»), не переносим.
## Сами отсылки в editions.csv не попадают (см. ниже).
cat("References without a source or main record\n")
bind_rows(anti_join(refs, d, by = c("vol", "num")),
          anti_join(refs, d, by = c("vol", "main_num" = "num")))

refs.add <- refs %>%
    inner_join(select(d, vol, num, author, title, contents), by = c("vol", "num")) %>%
    group_by(vol, num = main_num) %>%
    summarise(ref_author = paste(unique(author[author != "NOAUTHOR"]), collapse = "; "),
              ref_contents = paste0(title, ": ", contents)[!is.na(contents) & contents != "" & !str_detect(contents, "^См[.;]")] %>%
                  paste(collapse = "; "),
              .groups = "drop")

d <- d %>%
    left_join(refs.add, by = c("vol", "num"), relationship = "one-to-one") %>%
    mutate(author = case_when(is.na(ref_author) | ref_author == "" ~ author,
                              author == "NOAUTHOR" ~ ref_author,
                              TRUE ~ paste(author, ref_author, sep = "; ")),
           contents = case_when(is.na(ref_contents) | ref_contents == "" ~ contents,
                                is.na(contents) | contents == "" ~ ref_contents,
                                TRUE ~ paste(contents, ref_contents, sep = "; "))) %>%
    select(-ref_author, -ref_contents)

## тест на дубликаты в авторах
cat("Duplicate authors in disamb\n")
a |> group_by(author) |> filter(n()>1) |> pull(author) |> unique()

d.a <- d %>% select(vol, num, author, orig_lang) %>%
    separate_rows(author, sep="; ") %>%
    left_join(select(a, author, author_std=match), relationship = "many-to-one") %>%
    mutate(author_std = ifelse(author == "OTHERS", "OTHERS", author_std)) %>%
    left_join(select(al, author_std, deflang=default, enforce)) |>
    separate_rows(orig_lang, sep="; ") %>%
    mutate(orig_lang = str_replace(orig_lang, "[,.]$", "")) %>%
    left_join(select(l, orig_lang, orig_lang_std=fullname)) |>
    rename(xlang=orig_lang) |>
    mutate(orig_lang = ifelse( (!is.na(deflang)) & orig_lang_std=='NOLANG' | (is.na(orig_lang_std) & enforce=='yes'), deflang, orig_lang_std))

cat("FIXME test")
d.a |> filter(vol == '1974-1975' & num=='2104') 

d.l <- d.a |> ungroup() |> arrange(author_std) |> group_by(author_std) |>
    filter(all(unique(orig_lang) == "NOLANG") ) |>
    mutate(n = n(), nolang = sum(orig_lang=='NOLANG'), nas = sum(is.na(orig_lang))) |>
    left_join(select(d, vol, num, title, subtitle, editorial))

## |>
##     filter(!is.na(orig_lang) & !orig_lang=="NOLANG") |>
##     group_by(author_std, n, nolang, nas) |>
##     summarise(langs=paste(unique(orig_lang), collapse=";")) |>
    ## mutate(default=langs)

## тест на несматченных авторов
cat("Nonmatched authors\n")
d.a %>% filter(author!="NOAUTHOR" & is.na(author_std))

a.std <- d.a %>% group_by(vol, num) %>%
    ## NOAUTHOR в списке с другими авторами (сборники) в author_std не переносим
    summarise(author_std = paste(author_std[!(author == "NOAUTHOR" & n() > 1)], collapse="; "),
              orig_lang = paste(unique(orig_lang[!is.na(orig_lang)]), collapse = "; "))


d.out <- d %>% select(-one_of('orig_lang')) %>%
    left_join(a.std) %>%
    filter(!str_detect(tail, "MISSING")) %>%
    left_join(select(g, vol, num, genre), relationship = "one-to-one") %>%
    relocate(genre, .after = subtitle) %>%
    select(-one_of(c('publisher', 'series', 'bibaddon', 'addressee'))) %>%
    left_join(select(nf, -one_of(c('author', 'title', 'subtitle'))), by=c('vol', 'num'), relationship="one-to-one") %>%
    select(vol, num, author, author_std, title, subtitle, genre, editorial, orig_lang, transformed, volume, city, publisher, year, series, pages, printrun, price, addressee, contents, tail, bibaddon, section, thesame, start, end)


## Записи, не являющиеся описаниями изданий, в editions.csv не включаем:
## - отсылки к другим записям («Заглавие. См. 2120.»): парсер ставит в city
##   REF<номер>, а если не разобрал отсылку, оставляет ее в tail (NOTITLE);
## - все отсылки, перечисленные в refs.csv;
## - описания статей из газет и журналов: NOTITLE, в tail — источник с годом
##   («— Лит. газ., 1972, 17 мая, с. 2.»). Если такая ссылка стоит после
##   «Рец.», это издание, у которого приведена рецензия.
## Остальные NOTITLE — издания, которые не удалось разобрать, их сохраняем.
d.out <- d.out %>%
    left_join(distinct(refs, vol, num, in_refs = TRUE), by = c("vol", "num"), relationship = "one-to-one") %>%
    mutate(nonedition = case_when(
               in_refs ~ "reference",
               str_detect(city, "^REF[0-9]") ~ "reference",
               title == "NOTITLE" & str_detect(tail, "См\\. *№? *[0-9]") ~ "reference",
               title == "NOTITLE" & str_detect(tail, ", 19[0-9]{2}, ") &
                   !str_detect(tail, "Р *е *ц *[.]") ~ "article"))

cat("Omitted non-edition records\n")
d.out %>% filter(!is.na(nonedition)) %>% count(vol, nonedition) %>% print(n = Inf)

d.out <- d.out %>% filter(is.na(nonedition)) %>% select(-nonedition, -in_refs)

cat("Unparsed records (NOTITLE)\n")
d.out %>% filter(title == "NOTITLE") %>% select(vol, num, tail)

## тест на несматченных авторов
cat("Nonmatched author lists\n")
d.out %>% filter(author != "NOAUTHOR" & is.na(author_std))

## Отсутствие значения во всех колонках обозначаем NA. Замену делаем в самом
## конце: проверки выше (str_detect по tail и city) рассчитаны на пустые строки.
d.out <- d.out %>% mutate(across(where(is.character), ~ na_if(.x, "")))

## записываем результат
write_csv(d.out, opt$outfile, eol="\n")




